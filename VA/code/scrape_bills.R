##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape VA bills (metadata, history, patrons, votes), 2001-2009 and one 2022 bill
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Source: the legacy LIS pages at legacylis.virginia.gov. VA carries even-year bills into the next odd year, under
# the same number, so both sessions of the real biennium are read for every bill.
# Pages are cached in VA/intermediate/html, so a rerun only fetches what is missing. The server often answers "could
# not be completed"; such answers are never cached, so run the script again until no bill or vote page is missing.
# Usage (from the repo root): Rscript --no-init-file VA/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

BASE <- "https://legacylis.virginia.gov/cgi-bin/legp604.exe?"
CACHE_PATH <- "VA/intermediate/html"
OUTPUT_PATH <- "VA/output"
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(CACHE_PATH)

TALLY <- "\\(\\s*(\\d+)-Y\\s+(\\d+)-N(?:\\s+(\\d+)-A)?\\s*\\)"
LABELS <- c("YEAS", "NAYS", "ABSTENTIONS", "RULE 36", "NOT VOTING")

# Functions ---------------------------------------------------------------
# Only real pages and the site's own "no such bill" message are cached; anything else is an error
fetch_page <- function(query) {
  file <- path(CACHE_PATH, str_replace_all(query, "[^A-Za-z0-9]+", "_"), ext = "html")
  if (!file_exists(file)) {
    page <- request(str_c(BASE, query)) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 0.6) |>
      req_timeout(60) |>
      req_retry(max_tries = 2, backoff = \(i) 8, retry_on_failure = TRUE, is_transient = \(r) {
        resp_status(r) %in% c(500, 502, 503, 504) || str_detect(resp_body_string(r, "windows-1252"), "could not be completed")
      }) |>
      req_perform() |>
      resp_body_string(encoding = "windows-1252")
    if (!str_detect(page, 'id="mainC"|does not exist or is not available')) stop("unexpected page for ", query)
    if (str_detect(page, 'id="mainC"') && !str_detect(page, "</html>")) stop("cut-off page for ", query)
    temp <- str_c(file, ".tmp")
    write_file(page, temp)
    file_move(temp, file)
  }
  text <- read_file(file)
  if (str_detect(text, 'id="mainC"')) read_html(text) else NULL
}

clean <- function(x) x |> str_replace_all("[\u00a0\\s]+", " ") |> str_squish()

parse_history <- function(page) {
  rows <- page |> html_elements(xpath = "//h4[starts-with(normalize-space(),'HISTORY')]/following-sibling::ul[1]/li")
  text <- clean(html_text(rows))
  link <- map_chr(rows, \(row) {
    href <- row |> html_elements("a") |> html_attr("href") |> str_subset("\\+vot\\+")
    if (length(href) == 0) NA_character_ else str_remove(href[1], "^.*\\?")
  })
  parts <- str_match(text, "^(\\d{2}/\\d{2}/\\d{2})\\s*(.*)$")
  tally <- str_match(text, TALLY)
  tibble(
    date = mdy(parts[, 2], quiet = TRUE), action = parts[, 3], link = link,
    yeas = as.integer(tally[, 2]), nays = as.integer(tally[, 3])
  ) |>
    filter(!is.na(action))
}

# "Jones, S.C." holds a comma, so initials stay with the name before them
split_names <- function(x) {
  x <- clean(x)
  if (x == "") return(character())
  str_split_1(x, ",(?!\\s*(?:(?:[A-Z]\\.\\s?)+|(?:Jr|Sr)\\.?|I{2,3})(?:,|$))") |> str_squish() |> discard(\(n) n == "")
}

# Surname first. Two-word surnames in these sessions start with Van
surname_first <- function(x) {
  x <- clean(x) |> str_remove("\\s*[;-]\\s*[Rr]esigned.*$") |> str_remove_all("\\s*\\([^)]*\\)") |> str_squish()
  suffix <- str_match(x, ",?\\s+(Jr\\.|Sr\\.|II|III|IV)$")[, 2]
  name <- str_remove(x, ",?\\s+(Jr\\.|Sr\\.|II|III|IV)$")
  last <- str_extract(name, "((Van|Von|De|Del|La|St\\.)\\s+)?\\S+$")
  first <- str_squish(str_sub(name, 1, nchar(name) - nchar(last)))
  str_c(last, ", ", first, if_else(is.na(suffix), "", str_c(" ", suffix)))
}

parse_patrons <- function(page) {
  lists <- page |> html_elements(xpath = "//h4[contains(., 'PATRONS')]")
  map(lists, \(h) {
    text <- h |> html_elements(xpath = "following-sibling::ul[1]//li") |> html_text() |> clean()
    tibble(
      sponsor_name = surname_first(str_remove(text, "\\s*\\((chief|incorporated)[^)]*\\).*$")),
      sponsor_type = if_else(str_detect(text, "\\(chief patron"), "sponsor", "cosponsor"),
      chamber = str_sub(clean(html_text(h)), 1, 1)
    )
  }) |>
    list_rbind() |>
    distinct()
}

parse_vote <- function(page, year) {
  blocks <- page |> html_elements(xpath = "//div[@id='mainC']//p") |> html_text() |> clean() |> str_replace_all("\\s*[\u2013\u2014]\\s*", "--") |> discard(\(b) b == "")
  # "Senator X stated that he intended to vote yea" does not change the recorded vote
  blocks <- blocks[!str_detect(blocks, "^(Senator|Delegate|Del\\.|Sen\\.) .* stated that")]
  parts <- str_match(blocks, "^([A-Z][A-Z0-9 ]+?)\\s*--\\s*(.*?)[,\\s]*(?:--)?\\s*(\\d+)\\s*\\.?$")
  all_read <- !anyNA(parts[, 1])
  parts <- parts[!is.na(parts[, 1]), , drop = FALSE]
  unknown <- setdiff(parts[, 2], LABELS)
  if (length(unknown) > 0) stop("new vote label: ", unknown[1])
  members <- map2(parts[, 2], parts[, 3], \(label, names) {
    names <- split_names(names)
    tibble(name = names, response = rep(c(YEAS = "Yea", NAYS = "Nay")[label] |> unname() |> replace_na("NV"), length(names)))
  })
  count <- set_names(as.integer(parts[, 4]), parts[, 2])
  # Subcommittee pages show the assignment first and the vote last
  header <- page |> html_elements(xpath = "//div[@id='mainC']//font") |> html_text() |> clean() |> last()
  header_tally <- str_match(header, TALLY)
  list(
    bill = page |> html_element("h3.topLine") |> html_text() |> clean() |> str_extract("^[A-Z]+\\s*\\d+") |> str_remove_all("\\s"),
    date = mdy(str_extract(header, "\\d{2}/\\d{2}/\\d{2}"), quiet = TRUE),
    yeas = unname(count["YEAS"]), nays = unname(count["NAYS"]),
    other = sum(count[!names(count) %in% c("YEAS", "NAYS")]),
    header_yeas = as.integer(header_tally[, 2]), header_nays = as.integer(header_tally[, 3]),
    counts_match = all_read && all(c("YEAS", "NAYS") %in% names(count)) && all(map_int(members, nrow) == count),
    members = list_rbind(members)
  )
}

# The floor votes appear twice: the action with its tally, then a linked "VOTE:" line. Each linked line takes the
# nearest unlinked action of the same day, chamber and tally as its description
pair_actions <- function(history) {
  history <- history |> mutate(row = row_number(), chamber = str_sub(action, 1, 1), text = str_squish(str_remove(action, "^\\w+:\\s*")))
  linked <- history |> filter(!is.na(link))
  spare <- history |> filter(is.na(link), !is.na(yeas))
  linked$description <- linked$text
  for (i in which(str_detect(linked$text, "^VOTE:"))) {
    near <- spare |>
      filter(date == linked$date[i], chamber == linked$chamber[i], yeas == linked$yeas[i], nays == linked$nays[i]) |>
      slice_min(abs(row - linked$row[i]), n = 1, with_ties = FALSE)
    if (nrow(near) == 0) next
    linked$description[i] <- str_c(str_squish(str_remove(near$text, TALLY)), "; ", linked$text[i])
    spare <- spare |> filter(row != near$row)
  }
  bind_rows(linked, spare |> mutate(description = text)) |>
    arrange(row) |>
    mutate(
      description = str_squish(str_remove(description, TALLY)) |> str_remove(" R$"),
      vote_id = str_match(link, "vot\\+([A-Z]+\\d*[VC]\\d{4})")[, 2]
    ) |>
    # The same motion can be voted on twice in a day; the site's vote number keeps the two apart
    add_count(date, chamber, description, name = "same") |>
    mutate(description = if_else(same > 1, str_c(description, coalesce(str_c(" [", vote_id, "]"), "")), description))
}

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

words <- function(x) unique(str_sub(str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{4,}")[[1]], 1, 6))
letters_only <- function(x) str_remove_all(str_to_lower(x), "[^a-z]")

scrape_bill <- function(uuid, year, sponsor, text_start) {
  message(uuid)
  id <- str_match(uuid, "^VA\\d{4}([A-Z]+?)0*(\\d+)$")
  lis_type <- c(H = "HB", S = "SB", HJ = "HJ", SJR = "SJ", HR = "HR", SR = "SR")[[id[, 2]]]
  bill <- str_c(lis_type, id[, 3])
  year <- if (uuid == "VA2023H972") 2022L else as.integer(year)
  first_year <- year - year %% 2
  sessions <- str_c(str_sub(c(first_year, first_year + 1), 3, 4), "1")
  # A page can keep returning the site's error message. The second-year page repeats the whole history, so a failed
  # first-year page matters only without it; a failed second-year page matters only if the bill was carried over
  pages <- map(set_names(sessions), \(s) tryCatch(fetch_page(glue("{s}+sum+{bill}")), error = \(e) "failed"))
  failed <- map_lgl(pages, \(p) identical(p, "failed"))
  if (failed[2]) {
    if (failed[1] || is.null(pages[[1]])) stop("no page for the second year")
    if (any(str_detect(parse_history(pages[[1]])$action, "Continued to|Carried over"))) stop("carried over, but no page for the second year")
  }
  if (failed[1] && is.null(pages[[2]])) stop("no page for the first year")
  pages[failed] <- list(NULL)
  pages <- compact(pages)
  if (length(pages) == 0) return(tibble(uuid, found = FALSE))

  # The later session's page repeats the earlier history with new vote ids, so it is used whenever it exists
  session <- last(names(pages))
  page <- last(pages)
  heading <- page |> html_element("h3.topLine") |> html_text() |> clean()
  if (str_remove_all(str_extract(heading, "^[A-Z]+\\s*\\d+"), "\\s") != bill) stop("page shows ", heading)
  title <- str_remove(heading, "^[A-Z]+\\s*\\d+\\s*")
  summary <- page |>
    html_elements(xpath = "//h4[starts-with(normalize-space(),'SUMMARY')]/following-sibling::p[count(preceding-sibling::h4)=1]") |>
    html_text() |> clean() |> str_c(collapse = " ") |> str_replace_all("\ufffd", "") |> str_squish()
  history <- parse_history(page)
  if (length(pages) == 2) {
    earlier <- parse_history(pages[[1]]) |> anti_join(history, by = c("date", "action"))
    history <- bind_rows(history, earlier) |> arrange(date)
  }
  patrons <- fetch_page(glue("{session}+mbr+{bill}"))
  sponsors <- if (is.null(patrons)) tibble(sponsor_name = character(), sponsor_type = character(), chamber = character()) else parse_patrons(patrons)

  # Same-bill check: the printed document number, the chapter, or the wording plus the sponsor
  page_text <- str_c(heading, " ", summary)
  numbers <- str_extract_all(text_start, "\\b\\d{8,9}D?\\b")[[1]]
  number_match <- length(numbers) > 0 && any(str_detect(str_c(history$action, collapse = " "), fixed(numbers)))
  ours <- words(str_remove_all(str_sub(text_start, 1, 400), "<[^>]+>"))
  overlap <- length(intersect(ours, words(page_text))) / max(1, min(length(ours), length(words(page_text))))
  chief <- sponsors |> filter(sponsor_type == "sponsor") |> pull(sponsor_name)
  sponsor_match <- !is.na(sponsor) && any(str_starts(letters_only(str_extract(sponsor, "^[^,]+")), letters_only(str_extract(chief, "^[^,]+"))))
  evidence <- c(if (number_match) "document number", if (sponsor_match) "sponsor", if (overlap >= .5) "wording")
  chapter <- str_match(text_start, "CHAPTER (\\d+)")[, 2]
  chapter_match <- !is.na(chapter) && any(str_detect(history$action, glue("Chapter {chapter}(?!\\d)")))
  offered <- mdy(str_match(text_start, "Offered (\\w+ \\d+, \\d{4})")[, 2], quiet = TRUE)
  offered_match <- str_detect(text_start, glue("BILL NO\\. {id[, 3]}(?!\\d)")) && !is.na(offered) &&
    any(str_detect(history$action, fixed(str_c("offered ", format(offered, "%m/%d/%y")))) | history$date == offered)
  evidence <- c(evidence, if (chapter_match) "chapter", if (offered_match) "number and date offered")
  same_bill <- number_match || chapter_match || offered_match || overlap >= .5 || (sponsor_match && overlap >= .25)
  checked <- tibble(uuid, found = TRUE, same_bill = if (same_bill) TRUE else NA, page_title = title, overlap = round(overlap, 2))
  if (!same_bill) return(checked |> mutate(note = "page could not be confirmed as our bill"))

  ids <- list(uuid = uuid, state = "VA", session = str_c("20", str_sub(session, 1, 2), " Session"), state_bill_id = bill)
  all_text <- str_c(history$action, collapse = " | ")
  joint <- str_detect(bill, "^[HS]J")
  adopted <- str_detect(all_text, "Bill text as passed (House and Senate|Senate and House)")
  status <- case_when(
    str_detect(all_text, "Acts of Assembly Chapter|Approved by Governor-\\s?Chapter|Enacted, Chapter") ~ "Enacted",
    joint & adopted & str_detect(title, regex("first re", ignore_case = TRUE)) ~ "Passed both chambers; constitutional amendment needs a second passage",
    joint & adopted ~ "Enacted (resolution adopted by both chambers)",
    str_detect(all_text, regex("vetoed by governor", ignore_case = TRUE)) ~ "Vetoed",
    .default = last(history$action)
  )
  write_output(
    c(ids, list(title = title, description = summary, status = status, state_url = str_c(BASE, glue("{session}+sum+{bill}")), votes_covered = "member")),
    "bill_metadata", uuid
  )
  write_output(c(ids, list(history = history |> transmute(date = as.character(date), action))), "bill_history", uuid)
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)

  # Votes. Names are kept only if they match the counts printed beside them and the tally in the history
  # A "block voice vote" is printed with a tally of the whole House but is not a recorded vote
  votes <- pair_actions(history |> filter(!is.na(yeas) | !is.na(link), !str_detect(action, "VOICE VOTE")))
  notes <- character()
  written <- character()
  members_kept <- 0
  for (i in seq_len(nrow(votes))) {
    v <- votes[i, ]
    detail <- if (is.na(v$link)) NULL else {
      vote_page <- tryCatch(fetch_page(v$link), error = \(e) "failed")
      if (identical(vote_page, "failed")) {
        notes <- c(notes, str_c("vote page not loaded: ", v$link))
        vote_page <- NULL
      }
      if (is.null(vote_page)) NULL else parse_vote(vote_page, year(v$date))
    }
    if (is.null(detail) && is.na(v$yeas)) next
    good <- !is.null(detail) && detail$counts_match && detail$bill == bill && detail$date == v$date &&
      (is.na(v$yeas) || (detail$yeas == v$yeas && detail$nays == v$nays)) && !anyDuplicated(detail$members$name)
    if (!good) notes <- c(notes, str_c("tally only: ", v$date, " ", v$description))
    if (!good && is.na(v$yeas)) next
    name <- str_c(uuid, "_", format(v$date, "%Y%m%d"), "_", i)
    write_output(
      c(ids, list(
        chamber = v$chamber, date = as.character(v$date), description = v$description,
        yeas = if (good) detail$yeas else v$yeas, nays = if (good) detail$nays else v$nays,
        other = if (good) detail$other else NA,
        roll_call = if (good) detail$members |> mutate(name = speaker_name(name, v$date)) else list()
      )),
      "votes", name
    )
    written <- c(written, name)
    members_kept <- members_kept + good
  }
  stale <- setdiff(path_ext_remove(path_file(dir_ls(path(OUTPUT_PATH, "votes"), regexp = glue("{uuid}_")))), written)
  if (length(stale) > 0) message("  vote files no longer produced: ", str_c(stale, collapse = ", "))
  checked |> mutate(
    status, sponsors = nrow(sponsors), actions = nrow(history), votes = length(written), member_votes = members_kept,
    note = str_c(c(str_c("matched on ", str_c(evidence, collapse = ", ")), notes), collapse = "; ")
  )
}

# The House lists its presiding member as Mr. Speaker: Wilkins to June 2002, Howell from January 2003
speaker_name <- function(name, date) {
  speaker <- if (date < ymd("2002-06-14")) "Wilkins, S. Vance" else if (date >= ymd("2003-01-08") && date < ymd("2018-01-10")) "Howell, William J." else NA
  if (is.na(speaker)) name else if_else(str_detect(name, "^(Mr\\.|Madam) Speaker$"), speaker, name)
}

# Bills to scrape ---------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "VA_bills_to_process.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
if (!is.na(only <- commandArgs(trailingOnly = TRUE)[1])) bills <- bills |> filter(str_detect(uuid, only))

results <- pmap(bills |> select(uuid, year, sponsor, text_start), \(uuid, year, sponsor, text_start) {
  tryCatch(scrape_bill(uuid, year, sponsor, text_start), error = \(e) {
    message("  failed: ", uuid, " ", conditionMessage(e))
    tibble(uuid, found = NA, note = str_c("failed: ", conditionMessage(e)))
  })
}) |>
  list_rbind()

# A bill carried over is listed once per year in our records
twins <- bills |>
  transmute(uuid, year = as.integer(year), bill_num, biennium = year - year %% 2) |>
  mutate(twin = map_chr(seq_along(uuid), \(i) str_c(setdiff(uuid[bill_num == bill_num[i] & biennium == biennium[i]], uuid[i]), collapse = ", ")), .by = c(biennium, bill_num)) |>
  filter(twin != "")
results <- results |>
  left_join(twins |> select(uuid, twin), by = "uuid") |>
  mutate(note = if_else(is.na(twin), note, str_c("same bill as ", twin, "; ", note))) |>
  select(any_of(c("uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "overlap", "note")))
if (is.na(only)) write_csv(results, path(OUTPUT_PATH, "VA_scrape_log.csv"))
message(sum(results$found %in% TRUE), " of ", nrow(results), " bills found; ", sum(results$votes, na.rm = TRUE), " votes")
