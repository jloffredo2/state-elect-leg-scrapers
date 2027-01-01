##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape ME bills (metadata, history, sponsors, votes), 2001-2025
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Sources: LawMaker, the Legislature's bill tracker, by LD number (our ME bill numbers are LD numbers, not House or
# Senate paper numbers), and the daily Legislative Record (PDF), which prints the counted divisions on emergency and
# mandate bills that LawMaker leaves out. Needs pdftotext. Pages are cached in ME/intermediate/html, so a rerun only fetches what is missing.
# Usage (from the repo root): Rscript --no-init-file ME/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

LAWMAKER <- "https://www.mainelegislature.org/LawMakerWeb"
RECORD <- "https://lldc.mainelegislature.org"
CACHE_PATH <- "ME/intermediate/html"
RECORD_PATH <- "ME/intermediate/record"
# BILL_FOLDER=ME/output_missing runs the bill list in that folder and writes there
OUTPUT_PATH <- Sys.getenv("BILL_FOLDER", "ME/output")
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(c(CACHE_PATH, RECORD_PATH))

# LawMaker's session ids run one per legislature: 4 is the 120th (2001-2002), 16 the 132nd (2025-2026)
session_id <- function(term) (as.integer(str_sub(term, 1, 4)) - 2001) / 2 + 4
initiated_bills <- c(ME2016I2 = 1557, ME2025I1 = 1149)

# Functions ---------------------------------------------------------------
fetch_page <- function(url, name) {
  file <- path(CACHE_PATH, name, ext = "html")
  if (!file_exists(file)) {
    page <- request(url) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 1) |>
      req_retry(max_tries = 4) |>
      req_perform() |>
      resp_body_raw()
    page <- iconv(rawToChar(page), "windows-1252", "UTF-8")
    if (!str_detect(page, "Bill Info|Bill not found|Rollcall Details")) stop("unexpected page: ", url)
    write_file(page, file)
  }
  read_html(file, encoding = "UTF-8")
}

page_text <- function(page) page |> html_element("body") |> html_text2() |> str_replace_all("\u00a0", " ")

# "Representative John MARTIN of Eagle Lake" -> "MARTIN, JOHN"
sponsor_name <- function(x) {
  x <- x |> str_squish() |> str_remove("^(Representative|Senator|Speaker|President)( Pro Tem)?\\s+") |> str_remove("\\s+of\\s+.*$")
  last <- str_extract(x, "(?<=\\s)(Mc|Mac|Di|De|La|Le|St\\. |Van |O')?\\p{Lu}[\\p{Lu}' .-]+(, (Jr|Sr|II|III)\\.?)?$")
  first <- str_squish(str_sub(x, 1, -str_length(last) - 1))
  if_else(is.na(last), str_to_upper(x), str_to_upper(str_c(str_squish(last), ", ", first)))
}

parse_sponsors <- function(page) {
  text <- page |> html_elements(xpath = "//*[contains(text(), 'Sponsored By:') or contains(text(), 'Introducer:')]/ancestor::table[1]") |> html_text2() |> first()
  if (is.na(text)) return(tibble(sponsor_name = character(), sponsor_type = character()))
  lines <- str_squish(str_split_1(text, "\\n|\\t"))
  tibble(line = lines[lines != ""]) |>
    mutate(part = case_when(str_detect(line, "^(Sponsored By|Introducer)") ~ "sponsor", str_detect(line, "^Cosponsored By") ~ "cosponsor")) |>
    fill(part) |>
    filter(str_detect(line, "^(Representative|Senator|Speaker|President)\\b"), !is.na(part)) |>
    transmute(sponsor_name = sponsor_name(line), sponsor_type = part) |>
    distinct(sponsor_name, .keep_all = TRUE)
}

parse_actions <- function(page) {
  rows <- page |> html_elements("tr")
  cells <- map(rows, \(x) str_squish(html_text2(html_elements(x, xpath = "./td"))))
  cells <- keep(cells, \(x) length(x) == 3 && str_detect(x[1], "^\\d{1,2}/\\d{1,2}/\\d{4}$"))
  map(cells, \(x) tibble(date = as.character(mdy(x[1])), chamber = x[2], action = x[3])) |> list_rbind()
}

parse_votes <- function(page, uuid) {
  links <- page |> html_elements("a") |> html_attr("href") |> str_subset("rollcall\\.asp\\?") |> unique()
  map(links, \(link) {
    chamber <- str_extract(link, "(?<=chamber=)\\w+")
    number <- str_extract(link, "(?<=serialnumber=)\\d+")
    id <- str_extract(link, "(?<=ID=)\\d+")
    vote <- fetch_page(glue("{LAWMAKER}/rollcall.asp?ID={id}&chamber={chamber}&serialnumber={number}"), glue("rollcall_{id}_{chamber}_{number}"))
    cells <- html_elements(vote, "td") |> html_text2() |> str_squish()
    field <- \(label) cells[which(str_detect(cells, glue("^{label}")))[1] + 1]
    rows <- map(html_elements(vote, "tr"), \(x) str_squish(html_text2(html_elements(x, xpath = "./td"))))
    rows <- keep(rows, \(x) length(x) >= 3 && any(str_detect(x, " of ")) && last(x) %in% c("Y", "N", "X", "E", "V"))
    members <- map(rows, \(x) {
      member <- str_subset(x, " of ")[1]
      tibble(name = str_to_upper(str_remove(member, "\\s+of\\s+.*$")), district = str_remove(member, "^.*?\\s+of\\s+"), response = last(x))
    }) |> list_rbind()
    yeas <- as.integer(field("Yeas \\(Y\\)"))
    nays <- as.integer(field("Nays \\(N\\)"))
    if (NROW(members) > 0) members <- members |> filter(response != "V")
    kept <- NROW(members) > 0 && sum(members$response == "Y") == yeas && sum(members$response == "N") == nays
    tibble(
      chamber = str_sub(chamber, 1, 1),
      date = mdy(field("Date:")),
      number = as.integer(number),
      description = str_c("Roll call ", number, ": ", field("Motion:"), " (", str_to_lower(field("Outcome:")), ")"),
      yeas, nays,
      other = sum(as.integer(field("Absent")), as.integer(field("Excused")), na.rm = TRUE),
      roll_call = list(if (kept) members |> mutate(response = recode_values(response, "Y" ~ "Yea", "N" ~ "Nay", "X" ~ "Absent", "E" ~ "Excused")) else tibble())
    )
  }) |>
    list_rbind()
}

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

# A Record page has two columns whose gap shifts with the scan: find the gap, then read left and right in turn
read_columns <- function(file) {
  cached <- path_ext_set(file, "txt")
  if (file_exists(cached)) return(read_file(cached))
  pages <- read_html(str_c(system2("pdftotext", c("-bbox", file, "-"), stdout = TRUE), collapse = "\n")) |> html_elements("page")
  text <- imap_chr(pages, \(page, i) {
    words <- html_elements(page, "word")
    left <- as.numeric(html_attr(words, "xmin"))
    right <- as.numeric(html_attr(words, "xmax"))
    at <- 260:350
    crossing <- map_int(at, \(x) sum(left < x & right > x))
    gap <- round(median(at[crossing == min(crossing)]))
    size <- ceiling(as.numeric(html_attr(page, "width")))
    column <- \(x, w) system2("pdftotext", c("-r 72 -y 0 -H 2000 -f", i, "-l", i, "-x", x, "-W", w, file, "-"), stdout = TRUE)
    str_c(c(column(0, gap), column(gap, size - gap)), collapse = "\n")
  }) |>
    str_c(collapse = "\n")
  write_file(text, cached)
  text
}

# The Record's text for one chamber's day, or NA if none is posted. `layout` keeps the columns (needed for the roster).
fetch_record <- function(legislature, chamber, date, layout = FALSE) {
  listing <- path(RECORD_PATH, glue("index_{legislature}_{chamber}"), ext = "html")
  get <- \(url, file, good) {
    if (file_exists(file)) return(invisible())
    body <- request(url) |> req_user_agent("Mozilla/5.0") |> req_throttle(rate = 1) |> req_retry(max_tries = 4) |> req_perform() |> resp_body_raw()
    if (length(grepRaw(good, body)) == 0) stop("unexpected file: ", url)
    writeBin(body, file)
  }
  get(glue("{RECORD}/Open/LegRec/{legislature}/{chamber}/"), listing, "LegRec")
  links <- read_html(listing) |> html_elements("a") |> html_attr("href") |> str_subset(glue("LegRec_{date}.*pdf$")) |> unique()
  if (length(links) == 0) return(NA_character_)
  map_chr(links, \(link) {
    file <- path(RECORD_PATH, str_c(legislature, "_", path_file(link)))
    get(str_c(RECORD, link), file, "%PDF")
    if (layout) return(str_c(system2("pdftotext", c("-layout", file, "-"), stdout = TRUE), collapse = "\n"))
    read_columns(file)
  }) |>
    str_c(collapse = "\n")
}

# What the Record prints between this bill's citation and the next bill's: a counted division and roll-call numbers
record_passages <- function(legislature, chamber, date, ld) {
  text <- fetch_record(legislature, chamber, date)
  if (is.na(text)) return(list(missing = TRUE))
  text <- str_squish(text)
  cites <- str_locate_all(text, "L\\. ?D\\. ?\\d+")[[1]]
  numbers <- parse_number(str_remove(str_sub(text, cites[, 1], cites[, 2]), "L\\. ?D\\. ?"))
  passages <- map_chr(which(numbers == ld), \(i) {
    following <- which(seq_along(numbers) > i & numbers != ld)
    str_sub(text, cites[i, 2] + 1, if (length(following) > 0) cites[following[1], 1] - 1 else -1)
  })
  # the scans read a zero as the letter o
  number <- \(x) as.integer(str_replace_all(str_to_lower(x), c("^no$" = "0", "o" = "0", "[li]" = "1")))
  counts <- str_match_all(str_c(passages, collapse = " "), regex("(?:([0-9oli]+) voted in favor of the same and ([0-9oli]+) against,? and accordingly,? (.{5,60}?) (?:was|were)|affirmative vote of ([0-9oli]+) Members of the Senate, with (no|[0-9oli]+) Senators? having voted in the negative)", ignore_case = TRUE))[[1]]
  list(
    missing = FALSE,
    counts = tibble(yeas = number(coalesce(counts[, 2], counts[, 5])), nays = number(coalesce(counts[, 3], counts[, 6])), question = coalesce(counts[, 4], "the Bill")) |> drop_na() |> distinct(),
    roll_calls = str_match_all(passages, "ROLL CALL (?:NO\\. ?|\\(#)(\\d+)") |> map(\(x) x[, 2]) |> list_c(ptype = character()) |> as.integer() |> unique()
  )
}

# First names for House members who share a surname, from the roster in the opening day's Record
opening_days <- c(`120` = "2000-12-06", `122` = "2004-12-01", `123` = "2006-12-06", `121` = "2002-12-04", `127` = "2014-12-03")
add_first_names <- function(roll_call, legislature) {
  shared <- unique(roll_call$name[duplicated(roll_call$name)])
  if (length(shared) == 0) return(roll_call)
  text <- fetch_record(legislature, "House", opening_days[[as.character(legislature)]], layout = TRUE)
  seats <- str_match_all(text, "(?i)district +\\d+ +([^\\n]+?), +([A-Z][a-z][A-Za-z. ]*?)(?= {2,}|\\s*\\n)")[[1]]
  roster <- tibble(person = str_remove(str_to_upper(seats[, 2]), ",? *(JR|SR)\\.?$"), town = str_squish(seats[, 3])) |>
    mutate(
      last = if_else(str_detect(person, ","), str_extract(person, "^[^,]+"), str_extract(person, "\\S+$")),
      first = if_else(str_detect(person, ","), str_extract(person, "(?<=, ).*"), str_remove(person, "\\s+\\S+$")) |> str_remove("^[A-Z]\\. ?") |> word(1)
    )
  for (surname in shared) {
    rows <- which(roll_call$name == surname)
    people <- filter(roster, last == surname)
    i <- map_int(roll_call$district[rows], \(town) match(TRUE, str_starts(people$town, fixed(town))))
    # LawMaker shows a later Senate county for two members; one left over on each side is the same person
    if (sum(is.na(i)) == 1 && nrow(people) == length(rows)) i[is.na(i)] <- setdiff(seq_along(rows), i)
    if (anyNA(i) || anyDuplicated(i)) stop("roster does not settle ", surname)
    roll_call$name[rows] <- str_c(surname, ", ", people$first[i])
  }
  roll_call
}

scrape_bill <- function(uuid, term, bill_num, text_file, ...) {
  message(uuid)
  ld <- coalesce(unname(initiated_bills[uuid]), parse_number(bill_num))
  url <- glue("{LAWMAKER}/summary.asp?LD={ld}&SessionID={session_id(term)}")
  page <- fetch_page(url, glue("summary_{session_id(term)}_{ld}"))
  text <- page_text(page)
  if (str_detect(text, "Bill not found")) return(tibble(uuid, found = FALSE))
  paper <- str_match(text, "LD \\d+\\s*\\((\\w+) (\\d+)\\)")
  title <- str_squish(str_match(text, "\"([^\"]+(?:\"[^\"\\n]+)*)\"")[, 2])

  # our text file is named for the LD, or from 2007 for the paper number; either must be this bill's
  file <- path_file(text_file)
  # with no text held, the title was read by hand
  same_bill <- if (is.na(text_file)) TRUE else case_when(
    str_detect(file, "^LD") ~ str_starts(file, str_c("LD", str_pad(ld, 4, pad = "0"))),
    str_detect(file, "^[HS]P") ~ str_starts(file, str_c(paper[2], str_pad(paper[3], 4, pad = "0"))),
    .default = str_detect(read_file(text_file), glue("LD {ld}\\b|No\\. {ld}\\b"))
  )
  if (!same_bill) return(tibble(uuid, found = TRUE, same_bill, page_title = title, note = "text file is another bill"))

  id <- page |> html_elements("a") |> html_attr("href") |> str_extract("(?<=dockets\\.asp\\?ID=)\\d+") |> discard(is.na) |> first()
  actions <- parse_actions(fetch_page(glue("{LAWMAKER}/dockets.asp?ID={id}"), glue("dockets_{id}")))
  sponsors <- parse_sponsors(fetch_page(glue("{LAWMAKER}/sponsors.asp?ID={id}"), glue("sponsors_{id}")))
  votes <- parse_votes(fetch_page(glue("{LAWMAKER}/rollcalls.asp?ID={id}"), glue("rollcalls_{id}")), uuid)

  passed <- "(?<!FAILED (OF|TO) )(PASSED TO BE ENACTED|FINALLY PASSED)"
  # the Record for every day the bill was on a floor
  legislature <- (as.integer(str_sub(term, 1, 4)) - 2001) / 2 + 120
  days <- actions |> filter(chamber %in% c("House", "Senate")) |> distinct(chamber, date)
  passages <- pmap(days, \(chamber, date) record_passages(legislature, chamber, date, ld))
  days$missing <- map_lgl(passages, "missing")
  counted <- map(seq_len(nrow(days)), \(i) if (!days$missing[i]) mutate(passages[[i]]$counts, chamber = str_sub(days$chamber[i], 1, 1), date = ymd(days$date[i]))) |> list_rbind()
  if (NROW(counted) > 0) {
    # a count is kept only for a step in the bill's own history that day: final passage, or an amendment named there
    counted <- counted |>
      mutate(
        that_day = map2_chr(chamber, date, \(c, d) str_c(actions$action[str_sub(actions$chamber, 1, 1) == c & actions$date == as.character(d)], collapse = " ")),
        label = str_extract(question, "[HS]-\\d+"),
        kept = if_else(is.na(label), str_detect(that_day, passed), str_detect(that_day, fixed(coalesce(label, "-"))))
      ) |>
      filter(kept)
    votes <- bind_rows(votes, counted |> transmute(
      chamber, date, number = 0L, yeas, nays, other = 0L, roll_call = list(tibble()),
      description = if_else(is.na(label), "Final passage, two-thirds required", str_c("Adopt amendment ", label)) |> str_c(" (counted division, Legislative Record)")
    ))
  }
  if (nrow(votes) > 0) votes$roll_call <- map(votes$roll_call, \(x) if (nrow(x) > 0) add_first_names(x, legislature) else x)
  record_calls <- map(passages, "roll_calls") |> list_c(ptype = integer())

  # LawMaker gives the chapter only for later sessions; before that, final passage in both chambers is the last step
  chapter <- str_match(text, "Chapter\\s+(\\d+)")[, 2]
  last_by_chamber <- actions |> filter(chamber %in% c("House", "Senate")) |> slice_tail(n = 1, by = chamber)
  status <- case_when(
    !is.na(chapter) ~ str_squish(str_c("Enacted: ", coalesce(str_extract(text, "Signed by the Governor|[^\\n]*[Ww]ithout[^\\n]*[Ss]ignature"), "became law"), ", chapter ", chapter)),
    nrow(last_by_chamber) == 2 & all(str_detect(last_by_chamber$action, passed)) ~ "Enacted: passed to be enacted in both chambers",
    any(str_detect(actions$action, regex("\\bveto", ignore_case = TRUE))) ~ "Vetoed",
    .default = last(actions$action)
  )

  # roll calls quoted in the actions or printed in the Record should all be among the votes
  quoted <- actions$action |> str_extract_all("(?i)(?<=roll call no\\. ?)\\d+") |> list_c(ptype = character()) |> as.integer() |> unique()
  unlisted <- setdiff(c(quoted, record_calls), votes$number)

  ids <- list(
    uuid = uuid, state = "ME", session = str_c((as.integer(str_sub(term, 1, 4)) - 2001) / 2 + 120, "th Legislature") |> str_replace("2th", "2nd") |> str_replace("3th", "3rd") |> str_replace("1th", "1st"),
    state_bill_id = glue("LD {ld} ({paper[2]} {paper[3]})")
  )
  write_output(c(ids, list(title = title, description = title, status = status, state_url = url, votes_covered = if (length(unlisted) > 0) "none" else "member")), "bill_metadata", uuid)
  write_output(c(ids, list(history = actions |> transmute(date, action = str_c(chamber, ": ", action)))), "bill_history", uuid)
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)
  if (nrow(votes) > 0) {
    votes |> arrange(date, chamber, number) |> mutate(n = row_number()) |> pwalk(\(chamber, date, number, description, yeas, nays, other, roll_call, n) {
      vote <- list(chamber = chamber, date = as.character(date), description = description, yeas = yeas, nays = nays, other = other, roll_call = roll_call)
      write_output(c(ids, vote), "votes", str_c(uuid, "_", format(date, "%Y%m%d"), "_", n))
    })
  }
  member_votes <- if (nrow(votes) > 0) sum(map_int(votes$roll_call, nrow) > 0) else 0
  tibble(
    uuid, found = TRUE, same_bill, page_title = title, status, sponsors = nrow(sponsors), actions = nrow(actions), votes = nrow(votes), member_votes,
    note = str_c(c(
      if (uuid == "ME2005H456") "our text and topic are LD 456; the SLES title, sponsor and enacted flag on this row are HP 456 (LD 623)",
      if (length(unlisted) > 0) str_c("roll calls not listed by LawMaker: ", str_c(unlisted, collapse = ", ")),
      if (any(days$missing)) str_c("no Record posted for ", str_c(days$chamber, " ", days$date)[days$missing] |> str_c(collapse = ", "))
    ), collapse = "; ") |> na_if("")
  )
}

# Bills to scrape ---------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "ME_bills_to_process.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
results <- pmap(bills, \(...) {
  tryCatch(scrape_bill(...), error = \(e) {
    message("  failed: ", conditionMessage(e))
    tibble(uuid = list(...)$uuid, found = NA, note = conditionMessage(e))
  })
}) |>
  list_rbind()

twins <- bills |>
  mutate(others = map_chr(row_number(), \(i) str_c(setdiff(uuid[term == term[i] & bill_num == bill_num[i]], uuid[i]), collapse = ", ")), .keep = "used") |>
  filter(others != "")
results <- results |>
  left_join(twins |> select(uuid, others), by = "uuid") |>
  mutate(note = if_else(!is.na(others), str_c(if_else(is.na(note), "", str_c(note, "; ")), "twin: ", others), note)) |>
  select(-others)
write_csv(results, path(OUTPUT_PATH, "ME_scrape_log.csv"), na = "")
message(sum(results$found %in% TRUE), " of ", nrow(results), " bills scraped")
