##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape MS bills (metadata, history, sponsors, votes), 2001-2009 regular sessions
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Bill pages are HTML to 2007 and XML from 2008. Roll calls are PDFs linked from the history, from 2007 on.
# Pages are cached in MS/intermediate, so a rerun only fetches what is missing. Needs pdftotext (poppler).
# Usage (from the repo root): Rscript --no-init-file MS/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(xml2)
library(jsonlite)
library(glue)
library(fs)

SITE <- "https://billstatus.ls.state.ms.us"
CACHE_PATH <- "MS/intermediate"
# BILL_FOLDER=MS/output_missing runs the bill list in that folder and writes there
OUTPUT_PATH <- Sys.getenv("BILL_FOLDER", "MS/output")
FIRST_VOTE_YEAR <- 2007
# "Mr. Speaker" in the 2007-2009 House votes
SPEAKER <- "McCoy, Billy"
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(path(CACHE_PATH, c("html", "votes")))

# Functions ---------------------------------------------------------------
# A refusal or a redirect ends the whole run
fetch_file <- function(address, file) {
  missing <- str_c(file, ".missing")
  if (file_exists(missing)) return(NULL)
  if (!file_exists(file)) {
    response <- request(str_c(SITE, "/", address)) |>
      req_user_agent("Mozilla/5.0") |>
      req_options(followlocation = FALSE) |>
      req_throttle(rate = 0.9) |>
      req_timeout(60) |>
      req_retry(max_tries = 4, is_transient = \(r) resp_status(r) %in% c(500, 502, 503, 504)) |>
      req_error(is_error = \(r) FALSE) |>
      req_perform()
    code <- resp_status(response)
    if (code %in% c(403, 429) || code %/% 100 == 3) {
      message("stopped: the site answered ", code, " for ", address)
      quit(save = "no", status = 1)
    }
    if (code == 404) {
      file_create(missing)
      return(NULL)
    }
    if (code != 200) stop("status ", code, " for ", address)
    temp <- str_c(file, ".part")
    writeBin(resp_body_raw(response), temp)
    file_move(temp, file)
  }
  file
}

squish_text <- function(x) str_squish(str_replace_all(html_text2(x), "\u00a0", " "))

read_htm <- function(file) {
  page <- read_html(file, encoding = "latin1")
  section <- \(label) html_elements(page, xpath = glue("//p[strong/em[starts-with(normalize-space(), '{label}')]]"))
  after_label <- \(label) section(label)[1] |> squish_text() |> str_remove("^[^:]*:\\s*")
  background <- html_elements(page, xpath = "//tr[td/u/em]")
  names <- background |> html_element("em") |> squish_text()
  rows <- html_elements(page, xpath = "//tr[count(td) = 3 and not(.//em) and not(.//strong)]")
  rows <- rows[str_detect(squish_text(html_element(rows, xpath = "td[3]")), "^\\d\\d/\\d\\d ")]
  list(
    heading = squish_text(html_element(page, "title")) |> str_extract("^[A-Z]+ *\\d+"),
    short = after_label("Description"),
    title = after_label("Title"),
    disposition = (background |> html_element(xpath = "td[3]") |> squish_text())[names == "Disposition"],
    lead = section("Principal Author") |> html_elements("a") |> squish_text(),
    others = section("Additional Author") |> html_elements("a") |> squish_text(),
    actions = tibble(
      text = squish_text(html_element(rows, xpath = "td[3]")),
      vote = map_chr(rows, \(r) html_elements(r, "a") |> html_attr("href") |> str_subset("/votes/") |> first(default = NA))
    )
  )
}

read_xml_page <- function(file) {
  page <- read_xml(file)
  value <- \(x, tag) str_squish(xml_text(xml_find_first(x, tag)))
  actions <- xml_find_all(page, "//ACTION")
  list(
    heading = value(page, "//SHORT_MSRID"),
    short = value(page, "//SHORTTITLE"),
    title = value(page, "//LONGTITLE"),
    disposition = value(page, "//DISPOSITION"),
    lead = str_squish(xml_text(xml_find_all(page, "//P_NAME"))),
    others = str_squish(xml_text(xml_find_all(page, "//CO_NAME"))),
    actions = tibble(text = value(actions, "ACT_DESC"), vote = value(actions, "ACT_VOTE"))
  )
}

# "Davis D. (1st)" becomes name "Davis, D" and district "1"
parse_names <- function(x) {
  x <- str_squish(str_remove_all(x, "\\*"))
  tibble(
    name = str_squish(str_remove(x, "\\(.*")) |> str_replace("^(.*\\S) ([A-Z]{1,2})\\.?$", "\\1, \\2"),
    district = str_match(x, "\\((\\d+)\\w*\\)")[, 2]
  )
}

# One roll-call PDF: the bill it names, the lead text and each side's printed total and names
parse_vote <- function(file) {
  text <- system2("pdftotext", c("-layout", shQuote(file), "-"), stdout = TRUE) |>
    str_c(collapse = "\n") |>
    str_remove("(?s)DISCLAIMER.*")
  lead <- str_squish(str_extract(text, "(?s)Regular Session(.*?)Yeas--", group = 1))
  # A name broken after its hyphen is joined again
  flat <- str_squish(str_replace_all(text, "(?<=[a-z])-\\s*\\n\\s*(?=[A-Z])", "-")) |>
    str_replace_all("Total- ?- ?", "Total--") |>
    str_replace_all("-{3,}", "--") |>
    str_replace_all("--None\\. Senator", "--None. Total--0. Senator")
  parts <- str_match_all(flat, "((?:Yeas|Nays|Absent|Present|Voting|Not [Vv]oting|Pair)[^-.]{0,60})--(.*?)\\.? ?(?:Total--(\\d+)\\.|(?=\\s(?:Yeas|Nays|Absent|Present|Voting|Pair)[^-.]{0,60}--)|$)")[[1]]
  sides <- map(seq_len(nrow(parts)), \(i) {
    members <- str_split_1(parts[i, 3], ",") |> str_squish() |> discard(\(x) x %in% c("", "None", "None."))
    total <- if (is.na(parts[i, 4]) && length(members) == 0) 0L else as.integer(parts[i, 4])
    tibble(side = parts[i, 2], total, members = list(members))
  }) |>
    list_rbind()
  list(lead = lead, sides = sides, pair = str_detect(flat, "announced a pair"))
}

# The vote must name the bill; the names are kept only when every printed total is met
read_vote <- function(link, type, number) {
  address <- str_remove(link, "^(\\.\\./)+")
  file <- fetch_file(address, path(CACHE_PATH, "votes", str_replace_all(str_remove(address, "/pdf/votes"), "/", "_")))
  if (is.null(file)) return(list(problem = "vote file not found"))
  vote <- parse_vote(file)
  letters <- c(HB = "H. ?B. ", SB = "S. ?B. ", HC = "H. ?C. ?R. ", SC = "S. ?C. ?R. ")[[type]] |> str_replace_all("\\.", "\\\\.")
  if (!str_detect(coalesce(vote$lead, ""), str_c(letters, "Nos?\\. (\\d+, )*", number, "\\b"))) return(list(problem = "vote file does not name the bill"))
  sides <- vote$sides
  yeas <- sides$total[str_detect(sides$side, "^Yeas")]
  nays <- sides$total[str_detect(sides$side, "^Nays")]
  if (length(yeas) != 1 || length(nays) != 1 || is.na(yeas) || is.na(nays)) return(list(problem = "no clear tally"))
  roll <- sides |>
    mutate(response = case_when(
      str_detect(side, "^Yeas") ~ "Yea",
      str_detect(side, "^Nays") ~ "Nay",
      # the House and Senate head this list "absent and/or not voting"
      .default = "NV"
    )) |>
    select(response, members) |>
    unnest_longer(members) |>
    mutate(parse_names(members)) |>
    mutate(name = if_else(name == "Mr. Speaker", SPEAKER, name)) |>
    select(name, response, district)
  complete <- all(!is.na(sides$total)) && all(sides$total == lengths(sides$members))
  list(problem = if (complete) NA else "names do not match the totals", lead = vote$lead, yeas = yeas, nays = nays, pair = vote$pair,
    other = sum(sides$total[!str_detect(sides$side, "^(Yeas|Nays)")]), roll = if (complete) roll else NULL)
}

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

content_words <- function(x) {
  str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{4,}")[[1]] |> str_sub(1, 5) |> unique()
}

scrape_bill <- function(uuid, year, type, number, title, sponsor, text_start) {
  message(uuid)
  bill <- str_c(type, str_pad(number, 4, pad = "0"))
  extension <- if (year >= 2008) "xml" else "htm"
  address <- glue("{year}/pdf/history/{type}/{bill}.{extension}")
  file <- fetch_file(address, path(CACHE_PATH, "html", glue("{year}_{bill}.{extension}")))
  if (is.null(file)) return(tibble(uuid, found = FALSE))
  page <- if (extension == "xml") read_xml_page(file) else read_htm(file)
  if (str_remove_all(page$heading, " ") != str_c(type, number)) stop("page is for another bill: ", page$heading)

  # Same bill: our title or text has the page title's words, or the author is ours
  ours <- str_c(coalesce(title, ""), " ", coalesce(text_start, ""))
  page_words <- content_words(page$title)
  our_words <- content_words(ours)
  share <- length(intersect(page_words, our_words)) / min(length(page_words), length(our_words))
  surname <- str_to_lower(parse_names(page$lead[1])$name) |> str_remove(",.*")
  author_same <- str_detect(str_to_lower(str_c(coalesce(sponsor, ""), " ", ours)), fixed(surname))
  same_bill <- if (share >= .6 || author_same) TRUE else NA
  checked <- tibble(uuid, found = TRUE, same_bill, page_title = page$short, title_share = round(share, 2), author_same)
  if (is.na(same_bill)) return(checked |> mutate(note = "title and author do not confirm the bill"))

  actions <- page$actions |>
    mutate(
      # Dates have no year. Vetoes are taken up when the next session opens, so a jump back means the next year
      date = mdy(str_c(str_sub(text, 1, 5), "/", year)),
      date = date %m+% years(cumsum(date < lag(date, default = first(date)) - 60)),
      chamber = str_match(text, "^\\d\\d/\\d\\d \\(([HS])\\)")[, 2],
      action = text |> str_remove("^\\d\\d/\\d\\d (\\([HS]\\) )?") |> str_remove("\\s*\\{Vote\\}") |> str_squish()
    )
  status <- case_when(
    page$disposition == "Law" ~ "Enacted",
    any(str_detect(actions$action, "^Vetoed")) ~ "Vetoed",
    .default = last(actions$action)
  )

  votes <- actions |> filter(!is.na(vote)) |> distinct(vote, .keep_all = TRUE)
  read <- map(votes$vote, \(link) read_vote(link, type, number))
  usable <- map_lgl(read, \(v) !is.null(v$yeas))
  problems <- map_chr(read, \(v) v$problem)
  decided <- actions |> filter(str_detect(action, "^(Passed|Adopted|Failed|Conference Report Adopted|Concurred in Amend)"))
  unlinked <- sum(is.na(decided$vote))
  has_members <- map_lgl(read, \(v) !is.null(v$roll))
  covered <- case_when(
    year < FIRST_VOTE_YEAR ~ "none",
    !any(usable) && (nrow(decided) > 0 || nrow(votes) > 0) ~ "none",
    any(usable) && !any(has_members) ~ "tally",
    .default = "member"
  )

  ids <- list(uuid = uuid, state = "MS", session = str_c(year, " Regular Session"), state_bill_id = str_c(type, number))
  write_output(
    c(ids, list(title = page$short, description = page$title, status = status, state_url = str_c(SITE, "/", address), votes_covered = covered)),
    "bill_metadata", uuid
  )
  write_output(
    c(ids, list(history = actions |> transmute(
      date = as.character(date),
      action = str_c(case_when(chamber == "H" ~ "House: ", chamber == "S" ~ "Senate: ", .default = ""), action)
    ))),
    "bill_history", uuid
  )
  people <- bind_rows(
    parse_names(page$lead) |> mutate(sponsor_type = "sponsor"),
    parse_names(page$others) |> mutate(sponsor_type = "cosponsor")
  ) |>
    transmute(sponsor_name = name, sponsor_type, district) |>
    distinct(sponsor_name, district, .keep_all = TRUE)
  write_output(c(ids, list(sponsors = people)), "sponsors", uuid)

  # Vote files from an earlier run with other numbering are moved aside
  old <- dir_ls(path(OUTPUT_PATH, "votes"), regexp = str_c("/", uuid, "_"))
  if (length(old) > 0) file_move(old, path(dir_create(path(CACHE_PATH, "replaced_votes")), path_file(old)))
  kept <- which(usable)
  iwalk(kept, \(i, n) {
    write_output(
      c(ids, list(
        chamber = if_else(str_detect(votes$vote[i], "/house/"), "H", "S"), date = as.character(votes$date[i]),
        description = str_c(votes$action[i], ": ", read[[i]]$lead), yeas = read[[i]]$yeas, nays = read[[i]]$nays, other = read[[i]]$other,
        roll_call = read[[i]]$roll %||% list()
      )),
      "votes", str_c(uuid, "_", format(votes$date[i], "%Y%m%d"), "_", n)
    )
  })
  note <- c(
    if (year >= FIRST_VOTE_YEAR && unlinked > 0) str_c(unlinked, " floor decision(s) without a linked roll call"),
    problems[!is.na(problems)],
    if (some(read, \(v) isTRUE(v$pair))) "a pair was announced; the two members are not in the list"
  )
  checked |> mutate(status, sponsors = nrow(people), actions = nrow(actions), votes = length(kept), member_votes = sum(has_members),
    note = if (is.null(note)) NA_character_ else str_c(note, collapse = "; "))
}

# Bills to scrape ---------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "MS_bills_to_process.csv"), show_col_types = FALSE, col_types = cols(.default = "c")) |>
  mutate(
    year = as.integer(year),
    type = str_extract(bill_num, "^[A-Z]+") |> str_replace("^([HS])$", "\\1B"),
    number = as.integer(str_extract(bill_num, "\\d+"))
  )

NOTES <- c(
  MS2006S501 = "the site has this as SC 501; the tracker wrote S 501",
  MS2008H2691 = "the site has this as SB 2691; the tracker wrote H 2691"
)
results <- pmap(bills |> select(uuid, year, type, number, title, sponsor, text_start), \(...) {
  tryCatch(scrape_bill(...), error = \(e) {
    message("  failed: ", conditionMessage(e))
    tibble(uuid = list(...)$uuid, found = NA, note = conditionMessage(e))
  })
}) |>
  list_rbind() |>
  mutate(note = coalesce(unname(NOTES[uuid]), note))
write_csv(results, path(OUTPUT_PATH, "MS_scrape_log.csv"), na = "")
message(sum(results$found %in% TRUE), " of ", nrow(results), " bills scraped")
