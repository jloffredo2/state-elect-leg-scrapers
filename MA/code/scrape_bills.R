##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape MA bills (metadata, history, sponsors, votes), 186th General Court (2009-2010)
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Sources: the Legislature's public API (bill, history, session laws) and the House and Senate journals (PDF), which
# are read for every floor day to see whether the bill had a roll call; the API's roll calls for these years are
# incomplete. Needs pdftotext. Downloads are cached in MA/intermediate.
# Usage (from the repo root): Rscript --no-init-file MA/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

SITE <- "https://malegislature.gov"
COURT <- 186
CACHE_PATH <- "MA/intermediate"
OUTPUT_PATH <- "MA/output"
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(CACHE_PATH)

# Functions ---------------------------------------------------------------
fetch <- function(url, name, good) {
  file <- path(CACHE_PATH, name)
  if (!file_exists(file)) {
    body <- request(url) |> req_user_agent("Mozilla/5.0") |> req_throttle(rate = 1) |> req_retry(max_tries = 4) |> req_perform() |> resp_body_raw()
    if (length(grepRaw(good, body)) == 0) stop("unexpected page: ", url)
    writeBin(body, file)
  }
  file
}

# "Viriato Manuel deMacedo" -> "DEMACEDO, VIRIATO"
surname_first <- function(x) {
  x <- str_squish(str_remove(x, ",? (Jr|Sr|II|III)\\.?$"))
  str_to_upper(str_c(word(x, -1), ", ", word(x, 1)))
}

# The journal's text from this bill's citation to the next bill's, on one day
journal_passages <- function(chamber, date, number) {
  month <- format(floor_date(date, "month"), "%m-%d-%Y")
  listing <- fetch(glue("{SITE}/Journal/{chamber}/{COURT}/{month}"), glue("journals_{chamber}_{month}.html"), "Journal")
  links <- read_html(listing) |> html_elements("a") |> html_attr("href") |> str_subset(glue("/[hs]j{format(date, '%m%d%Y')}[^/]*pdf$")) |> str_subset("RollCalls", negate = TRUE) |> unique()
  if (length(links) == 0) stop("no journal for ", chamber, " ", date)
  map(links, \(link) {
    text <- system2("pdftotext", c(fetch(str_c(SITE, link), path_file(link), "%PDF"), "-"), stdout = TRUE) |> str_c(collapse = " ") |> str_squish()
    str_extract_all(text, glue("No\\. {number}\\b.*?(?=\\b(House|Senate), No\\.|$)"))[[1]]
  }) |>
    list_c()
}

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

scrape_bill <- function(uuid, bill_num, text_file, ...) {
  message(uuid)
  number <- str_c(str_sub(bill_num, 1, 1), parse_number(bill_num))
  api <- glue("{SITE}/api/GeneralCourts/{COURT}/Documents/{number}")
  bill <- fromJSON(fetch(api, glue("{number}.json"), "BillNumber"))
  title <- str_squish(bill$Title)

  runs <- \(x) {
    words <- str_extract_all(str_to_lower(x), "[a-z]{3,}")[[1]]
    unique(str_c(words, lead(words), lead(words, 2), lead(words, 3), sep = " "))
  }
  ours <- runs(read_file(text_file))
  page <- runs(coalesce(bill$DocumentText, ""))
  shared <- length(intersect(ours, page)) / min(length(ours), length(page))
  if (shared < .6) return(tibble(uuid, found = TRUE, same_bill = NA, page_title = title, note = "text does not match our copy"))

  actions <- fromJSON(fetch(glue("{api}/DocumentHistoryActions"), glue("{number}_history.json"), "Action")) |>
    as_tibble() |>
    transmute(time = ymd_hms(Date), date = as_date(time), chamber = Branch, action = str_squish(Action)) |>
    arrange(time)

  # a law is listed in the session laws of its year under the bill it came from
  laws <- fromJSON(fetch(glue("{SITE}/api/SessionLaws/{year(max(actions$date))}"), glue("laws_{year(max(actions$date))}.json"), "ChapterNumber"))
  law <- laws |> filter(map_lgl(OriginBill$BillNumber, \(x) identical(x, number)))
  status <- if (nrow(law) == 1) str_c("Enacted: chapter ", law$ChapterNumber, " of ", law$Year, ", ", law$Status) else last(actions$action)
  history <- actions |> transmute(date = as.character(date), action = str_c(chamber, ": ", action))
  if (nrow(law) == 1) history <- add_row(history, date = as.character(mdy(law$ApprovedDate)), action = str_c("Chapter ", law$ChapterNumber, ". ", law$Status))

  # any roll call at a floor step stops the script: none of these bills had one, so no parser was needed
  floor_days <- actions |> filter(str_detect(action, regex("read (second|third)|engrossed|^enacted", ignore_case = TRUE))) |> distinct(chamber, date)
  passages <- pmap(floor_days, \(chamber, date) journal_passages(chamber, date, parse_number(bill_num)))
  if (any(lengths(passages) == 0)) stop("bill not found in the journal of a floor day")
  if (any(str_detect(list_c(passages, ptype = character()), regex("yeas and nays|roll call", ignore_case = TRUE)))) stop("roll call in the journal: read it")

  sponsors <- tibble(
    sponsor_name = surname_first(c(bill$PrimarySponsor$Name, if (length(bill$Cosponsors) > 0) bill$Cosponsors$Name)),
  ) |>
    distinct() |>
    mutate(sponsor_type = if_else(row_number() == 1, "sponsor", "cosponsor"))
  ids <- list(uuid = uuid, state = "MA", session = str_c(COURT, "th General Court"), state_bill_id = number)
  write_output(c(ids, list(title = title, description = title, status = status, state_url = glue("{SITE}/Bills/{COURT}/{number}"), votes_covered = "member")), "bill_metadata", uuid)
  write_output(c(ids, list(history = history)), "bill_history", uuid)
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)
  tibble(
    uuid, found = TRUE, same_bill = TRUE, page_title = title, status, sponsors = nrow(sponsors), actions = nrow(history), votes = 0, member_votes = 0,
    note = if (nrow(floor_days) > 0) str_c("no roll call in the journals of its ", nrow(floor_days), " floor days") else "never reached a floor"
  )
}

# Bills to scrape ---------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "MA_bills_to_process.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
results <- pmap(bills, \(...) {
  tryCatch(scrape_bill(...), error = \(e) {
    message("  failed: ", conditionMessage(e))
    tibble(uuid = list(...)$uuid, found = NA, note = conditionMessage(e))
  })
}) |>
  list_rbind()
write_csv(results, path(OUTPUT_PATH, "MA_scrape_log.csv"), na = "")
message(sum(results$found %in% TRUE), " of ", nrow(results), " bills scraped")
