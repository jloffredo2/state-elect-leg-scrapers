##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape VT bills (metadata, history, sponsors), 2009-2016, and House roll calls, 2001-2008
## Date: December 2026
## Author: Joe Loffredo
##################################################

# legislature.vermont.gov has bill pages from the 2009-2010 session. For 2001-2008 the only source is the House Clerk's
# roll-call books (scanned PDFs), read here with pdftoppm and tesseract.
# Pages are cached in VT/intermediate, so a rerun only fetches what is missing.
# Usage (from the repo root): Rscript --no-init-file VT/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

SITE <- "https://legislature.vermont.gov"
CACHE_PATH <- "VT/intermediate"
# BILL_FOLDER=VT/output_missing runs the bill list in that folder and writes there
OUTPUT_PATH <- Sys.getenv("BILL_FOLDER", "VT/output")
FIRST_SESSION <- 2010
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(CACHE_PATH)

# Functions ---------------------------------------------------------------
# The site's robots.txt asks for 30 seconds between requests
fetch <- function(url, name, marker) {
  file <- path(CACHE_PATH, name)
  if (!file_exists(file)) {
    page <- tryCatch(
      request(url) |>
        req_user_agent("Mozilla/5.0") |>
        req_throttle(capacity = 1, fill_time_s = 30) |>
        req_retry(max_tries = 3, retry_on_failure = TRUE) |>
        req_perform() |>
        resp_body_string(),
      error = \(e) {
        message("  failed: ", url, " ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(page) || !str_detect(page, marker)) return(NULL)
    write_file(page, file)
  }
  read_file(file)
}

surname_first <- function(x) {
  x <- str_remove(str_squish(x), "^(Rep|Sen)\\.\\s*") |> str_remove(",?\\s+(Jr|Sr|II|III)\\.?$")
  str_replace(x, "^(.*)\\s+(\\S+)$", "\\2, \\1")
}

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, str_c(name, ".json")), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

words <- \(x) setdiff(unique(str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{4,}")[[1]]), c("relating", "joint", "resolution", "vermont"))

# Roll-call books ---------------------------------------------------------
# Every vote on our bills in the 2001-2008 books' indexes, with the PDF page that has the members
BOOK_URL <- "https://legislature.vermont.gov/assets/Clerk-of-the-House-Documents/Roll-Call-Books/{year}_House-Roll-Call-Votes.pdf"
BOOK_VOTES <- tribble(
  ~uuid, ~year, ~page,
  "VT2003H26", 2003, 78,
  "VT2003H460", 2003, 51,
  "VT2003H460", 2003, 81,
  "VT2005S164", 2006, 55,
  "VT2005S164", 2006, 56,
  "VT2005S164", 2006, 57,
  "VT2005S164", 2006, 60,
  "VT2005S164", 2006, 61,
  "VT2005S164", 2006, 62,
  "VT2005S164", 2006, 64,
  "VT2007S167", 2007, 58,
  "VT2007S167", 2007, 59,
  "VT2008S270", 2008, 59
)
# The act text we hold gives the approval; the House vote of 2003-05-22 failed to override the veto of H.26
BOOK_STATUS <- c(
  VT2003H26 = "Vetoed: House failed to override, 2003-05-22",
  VT2003H460 = "Enacted: Act 59, approved 2003-06-07",
  VT2007S167 = "Enacted: Act 72, approved 2007-06-06"
)

# Words of one scanned page with their positions; the page's OCR is cached, the PDF can be deleted
page_words <- function(year, page) {
  file <- path(CACHE_PATH, "ocr", glue("{year}_{str_pad(page, 3, pad = '0')}.tsv"))
  if (!file_exists(file)) {
    pdf <- path(CACHE_PATH, "books", glue("{year}.pdf"))
    dir_create(c(path_dir(file), path_dir(pdf)))
    if (!file_exists(pdf)) {
      request(glue(BOOK_URL)) |> req_user_agent("Mozilla/5.0") |> req_throttle(capacity = 1, fill_time_s = 30) |> req_perform(path = pdf)
    }
    image <- file_temp()
    system2("pdftoppm", c("-r 300 -gray -png -singlefile -f", page, "-l", page, pdf, image))
    system2("tesseract", c(str_c(image, ".png"), path_ext_remove(file), "--psm 6 tsv"), stderr = FALSE)
  }
  read_tsv(file, quote = "", show_col_types = FALSE) |>
    filter(level == 5, str_detect(text, "[A-Za-z0-9]")) |>
    mutate(line = consecutive_id(block_num, par_num, line_num), gap = left - lag(left + width), .by = c()) |>
    mutate(start = row_number() == 1 | gap > 35, .by = line)
}

# Members are printed in four columns as "Surname of Town"; a long town wraps to the next line of its column
parse_members <- function(words) {
  if (nrow(words) == 0) return(tibble(name = character(), district = character()))
  columns <- words |> filter(start) |> arrange(left) |> mutate(column = cumsum(left - lag(left, default = -1e4) > 150)) |>
    summarise(from = min(left), .by = column)
  words |>
    mutate(column = findInterval(left, columns$from - 10)) |>
    summarise(entry = str_c(text, collapse = " "), .by = c(column, line)) |>
    arrange(column, line) |>
    mutate(entry = str_replace(entry, "^(\\p{Lu}\\p{L}+?) ?of(?=\\p{Lu})", "\\1 of "), member = cumsum(str_detect(entry, "^.+ of\\b"))) |>
    summarise(entry = str_c(entry, collapse = " "), .by = member) |>
    mutate(
      entry = str_remove(entry, "\\s*(See Appendix|Vote Expl).*$"),
      name = str_remove(str_extract(entry, "^.+?(?= of\\b)"), "\\.$") |> str_replace_all("\u2019|\u2018", "'") |> str_remove("^[^\\p{L}]+"),
      # surnames tesseract misreads on some pages and reads correctly on others
      name = name |> str_replace("^Krawezyk", "Krawczyk") |> str_replace("^Tumer$", "Turner") |> str_replace("^O\\W?Donnell$", "O'Donnell"),
      district = str_remove(entry, "^.+? of\\s*") |> str_remove("[^\\p{L}]+$") |> str_replace("(?<=\\p{Ll})(?=\\p{Lu})", " ") |> str_replace("^\\W*[S8]\\W*Burlington$", "South Burlington")
    ) |>
    select(name, district)
}

parse_book_vote <- function(uuid, year, page) {
  words <- page_words(year, page)
  lines <- words |> summarise(text = str_c(text, collapse = " "), .by = line)
  at <- \(pattern) lines$line[str_detect(lines$text, regex(pattern, ignore_case = TRUE))][1]
  tally_line <- at("^(Yeas|Ayes|Yes),? *\\d")
  head <- lines |> filter(line < tally_line) |> pull(text)
  tally <- lines$text[lines$line == tally_line]
  from <- c(Yea = at("voted in the affirmative"), Nay = at("voted in the negative"), Absent = at("^Those members absent"))
  end <- c(from[["Nay"]], from[["Absent"]], lines$line[str_detect(lines$text, "^\\d{1,3}$")] |> last() |> coalesce(Inf))
  members <- pmap(list(names(from), from, end), \(response, a, b) parse_members(filter(words, line > a, line < b)) |> mutate(response = response)) |> list_rbind()
  numbers <- as.integer(str_match(tally, "(\\d+)\\D+(\\d+)\\D+(\\d+)")[1, 2:4])
  tibble(
    uuid, page, year,
    bill = str_match(head[1], "^(\\w)\\. ?(\\d+)") |> (\(m) str_c(m[, 2], m[, 3]))(),
    title = str_extract(str_c(head, collapse = " "), "An [Aa]ct.*?(?= Shall )") |> str_remove("\\.$"),
    description = str_extract(str_c(head, collapse = " "), "Shall .*"),
    date = mdy(str_extract(tally, "\\d+/\\d+/\\d+")),
    yeas = numbers[1], nays = numbers[2], absent = numbers[3], members = list(members)
  )
}

write_book_bill <- function(votes) {
  uuid <- votes$uuid[1]
  session <- votes$year[1] + votes$year[1] %% 2
  ids <- list(uuid = uuid, state = "VT", session = str_c(session - 1, "-", session, " Session"), state_bill_id = str_replace(votes$bill[1], "^(.)", "\\1."))
  votes <- arrange(votes, date, page)
  matched <- 0
  for (i in seq_len(nrow(votes))) {
    v <- votes[i, ]
    members <- v$members[[1]]
    ok <- sum(members$response == "Yea") == v$yeas && sum(members$response == "Nay") == v$nays && sum(members$response == "Absent") == v$absent && !anyDuplicated(members[c("name", "district")])
    matched <- matched + ok
    write_output(
      c(ids, list(
        chamber = "H", date = as.character(v$date), description = v$description, yeas = v$yeas, nays = v$nays, other = v$absent,
        roll_call = if (ok) select(members, name, response, district) else list()
      )),
      "votes", str_c(uuid, "_", format(v$date, "%Y%m%d"), "_", i)
    )
  }
  url <- as.character(glue(BOOK_URL, year = votes$year[1]))
  status <- unname(BOOK_STATUS[uuid])
  write_output(c(ids, list(title = votes$title[1], description = votes$title[1], status = status, state_url = url, votes_covered = "none")), "bill_metadata", uuid)
  write_output(c(ids, list(history = votes |> transmute(date = as.character(date), action = str_c("House: ", description, " Yeas ", yeas, ", Nays ", nays)))), "bill_history", uuid)
  tibble(
    uuid, found = TRUE, same_bill = TRUE, page_title = votes$title[1], status, actions = nrow(votes), votes = nrow(votes), member_votes = matched,
    note = "House roll-call book only: no sponsors, no Senate votes, and the history holds only these votes"
  )
}

# Before 2009 the site has no bill pages; an act text we hold still gives the title, act number and approval date.
# The full index of the House roll-call books lists no vote on these bills
read_act <- function(uuid, session, bill_num, text_file) {
  if (is.na(text_file)) return(NULL)
  act <- str_squish(str_remove_all(read_file(text_file), "<[^>]+>"))
  parts <- str_match(act, "NO\\. (\\d+)\\.[\\W\u00c2]*(AN ACT .+?)\\. \\((\\w\\.)(\\d+)\\)")
  id <- str_c(parts[4], parts[5])
  if (is.na(id) || id != str_c(str_sub(bill_num, 1, 1), ".", parse_number(bill_num))) return(NULL)
  approved <- mdy(str_match(act, "Approved:[\\W\u00c2]*([A-Z][a-z]+ \\d+, \\d{4})")[, 2])
  outcome <- if (is.na(approved)) "Became law without governor's signature" else str_c("Approved by the Governor ", approved)
  status <- str_c("Enacted: Act ", parts[2], ". ", outcome)
  ids <- list(uuid = uuid, state = "VT", session = str_c(session - 1, "-", session, " Session"), state_bill_id = id)
  history <- tibble(date = as.character(approved), action = str_c("Approved by the Governor (Act ", parts[2], ")")) |> drop_na(date)
  write_output(c(ids, list(title = parts[3], description = parts[3], status = status, state_url = NA_character_, votes_covered = "none")), "bill_metadata", uuid)
  write_output(c(ids, list(history = history)), "bill_history", uuid)
  tibble(
    uuid, found = TRUE, same_bill = TRUE, page_title = parts[3], status, sponsors = NA_integer_, actions = nrow(history), votes = 0, member_votes = 0,
    note = "from the act text we hold: no sponsors, no other actions. No House roll call in the Clerk's book; Senate votes unknown"
  )
}

scrape_bill <- function(uuid, term, bill_num, title, text_file, twin, ...) {
  message(uuid)
  session <- as.integer(str_sub(term, 6))
  if (session < FIRST_SESSION) {
    act <- if (OUTPUT_PATH != "VT/output") read_act(uuid, session, bill_num, text_file)
    if (!is.null(act)) return(act)
    return(tibble(uuid, found = NA, note = str_squish(str_c("no roll call in the House Clerk's books for the session; no other source before 2009. ", twin))))
  }
  number <- as.integer(str_extract(bill_num, "\\d+"))
  prefix <- recode(str_extract(bill_num, "^[A-Z]+"), H = "H.", S = "S.", P = "PR.", HJR = "J.R.H.", SJR = "J.R.S.")
  id <- str_c(prefix, number)
  url <- glue("{SITE}/bill/status/{session}/{id}")
  html <- fetch(url, glue("{session}_{id}.html"), "bill-sponsors|Page not found")
  if (is.null(html)) return(tibble(uuid, found = NA, note = "fetch failed"))
  if (str_detect(html, "<title>\\s*Page not found")) return(tibble(uuid, found = FALSE, note = "no such bill"))
  page <- read_html(html)
  page_title <- page |> html_element("h2.charge, h2") |> html_text2() |> str_squish()
  heading <- page |> html_elements("h1") |> html_text2() |> str_squish() |> keep(\(x) str_starts(x, fixed(id))) |> first()

  our_words <- if (is.na(title)) words(str_sub(read_file(text_file), 1, 6000)) else words(title)
  overlap <- length(intersect(words(page_title), our_words)) / min(length(words(page_title)), length(our_words))
  if (is.na(heading) || overlap < .5) return(tibble(uuid, found = TRUE, same_bill = NA, page_title, note = "page not confirmed as our bill"))

  key <- str_match(html, "loadBillDetailedStatus/(\\d+/\\d+)")[, 2]
  feed <- fetch(glue("{SITE}/bill/loadBillDetailedStatus/{key}"), glue("{session}_{id}_status.json"), "\"data\"")
  if (is.null(feed)) return(tibble(uuid, found = NA, page_title, note = "history fetch failed"))
  history <- as_tibble(fromJSON(feed)$data) |>
    mutate(order = as.numeric(StatusOrder), date = mdy(StatusDate)) |>
    arrange(date, order) |>
    transmute(date = as.character(date), action = str_c(Chamber, ": ", str_squish(str_remove_all(FullStatus, "<[^>]+>"))))

  items <- page |> html_elements("#bill-sponsors-list > li") |> html_text2() |> str_squish()
  additional <- match("Additional Sponsors", items, nomatch = length(items) + 1)
  sponsors <- tibble(raw = items, sponsor_type = if_else(seq_along(items) < additional, "sponsor", "cosponsor")) |>
    filter(raw != "", raw != "Additional Sponsors", !str_detect(raw, "^(Less|More)\\W*$")) |>
    mutate(
      member = str_detect(raw, "^(Rep|Sen)\\."),
      sponsor_name = if_else(member, surname_first(raw), raw),
      sponsor_type = if_else(member, sponsor_type, "committee"),
      chamber = case_when(str_detect(raw, "^Sen\\.") ~ "S", str_detect(raw, "^Rep\\.") ~ "H")
    ) |>
    select(sponsor_name, sponsor_type, chamber)

  act <- str_match(heading, "\\(Act\\s+([^)]+)\\)")[, 2]
  status <- if (!is.na(act)) str_c("Enacted: Act ", act) else last(history$action)
  # None of these bills had a roll call when scraped; the page prints the number of them
  roll_calls <- as.integer(str_match(html, "Roll Call Votes \\((\\d+)\\)")[, 2])
  covered <- if (roll_calls %in% 0) "member" else "none"

  ids <- list(uuid = uuid, state = "VT", session = str_c(session - 1, "-", session, " Session"), state_bill_id = id)
  write_output(c(ids, list(title = page_title, description = page_title, status = status, state_url = as.character(url), votes_covered = covered)), "bill_metadata", uuid)
  write_output(c(ids, list(history = history)), "bill_history", uuid)
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)
  tibble(
    uuid, found = TRUE, same_bill = TRUE, page_title, status, sponsors = nrow(sponsors), actions = nrow(history), votes = 0, member_votes = 0,
    note = str_squish(str_c(twin, if (covered == "none") str_c(" ", roll_calls, " roll calls on the page were not parsed") else ""))
  )
}

# Scrape ------------------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "VT_bills_to_process.csv"), col_types = cols(.default = "c")) |>
  mutate(number = str_replace(bill_num, "(?<=[A-Z])0+", "")) |>
  mutate(twin = map_chr(uuid, \(u) str_c(setdiff(pick(uuid)$uuid, u), collapse = ", ")), .by = c(term, number)) |>
  mutate(twin = if_else(twin == "", "", str_c("same bill as ", twin)))
book <- filter(BOOK_VOTES, uuid %in% bills$uuid)
book_votes <- pmap(book, parse_book_vote) |> list_rbind()
stopifnot(all(str_detect(book_votes$uuid, str_c(book_votes$bill, "$"))))
log <- bind_rows(
  if (nrow(book) > 0) book_votes |> group_split(uuid) |> map(write_book_bill) |> list_rbind(),
  bills |> filter(!uuid %in% BOOK_VOTES$uuid) |> pmap(scrape_bill) |> list_rbind()
) |>
  arrange(match(uuid, bills$uuid))
log |>
  select(uuid, found, same_bill, page_title, status, sponsors, actions, votes, member_votes, note) |>
  write_csv(path(OUTPUT_PATH, "VT_scrape_log.csv"), na = "")
message(sum(log$found %in% TRUE), " found, ", sum(log$same_bill %in% TRUE), " confirmed, ", sum(is.na(log$found)), " not fetched")
