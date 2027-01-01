##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape the FL bills our tables lack, 2001-2002, and bills with broken member lists
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Source: flsenate.gov bill pages and the roll-call page linked from each floor vote. Pages are cached in
# FL/intermediate/html, so a rerun only fetches what is missing. The site answered 429 after about 180 pages at one every 10 seconds.
# Usage (from the repo root): Rscript --no-init-file FL/code/scrape_bills_2026.R  (CACHED_ONLY=1 in front: no requests)

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

CACHE_PATH <- "FL/intermediate/html"
OUTPUT_PATH <- "FL/output_2026"
SITE <- "https://www.flsenate.gov"
PAUSE <- 10
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(CACHE_PATH)

# Functions ---------------------------------------------------------------
refused <- Sys.getenv("CACHED_ONLY") != ""

# Once the site answers 429, the rest of the run uses cached pages only
ask_site <- function(url) {
  if (refused) stop("not fetched, flsenate.gov had refused further requests")
  reply <- request(url) |>
    req_user_agent("Mozilla/5.0") |>
    req_throttle(rate = 1 / PAUSE) |>
    req_retry(max_tries = 3, is_transient = \(r) resp_status(r) %in% c(500, 502, 503, 504)) |>
    req_error(is_error = \(r) FALSE) |>
    req_perform()
  if (resp_status(reply) == 429) refused <<- TRUE
  if (resp_status(reply) != 200) stop("HTTP ", resp_status(reply), ": ", url)
  reply
}

fetch_page <- function(url, name, expect) {
  file <- path(CACHE_PATH, name, ext = "html")
  if (!file_exists(file)) {
    page <- resp_body_string(ask_site(url))
    if (!str_detect(page, expect)) stop("unexpected page: ", url)
    write_file(page, file)
  }
  read_html(file)
}

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

parse_history <- function(page) {
  page |>
    html_elements("#tabBodyBillHistory table tbody tr") |>
    map(\(row) {
      cells <- html_elements(row, "td")
      if (length(cells) < 3) return(NULL)
      tibble(
        date = mdy(str_squish(html_text2(cells[[1]])), quiet = TRUE),
        body = str_squish(html_text2(cells[[2]])),
        action = str_split_1(html_text2(cells[[3]]), "\u2022") |> str_squish() |> discard(\(x) x == "")
      )
    }) |>
    list_rbind()
}

# Roll-call page: fixed-width text, three members a line, each after a vote code. Senate pages carry a second code for
# votes recorded after the roll call ("VA"), which are not in the tally. The chair votes as "The Chair".
parse_roll_call <- function(page) {
  text <- page |> html_elements("pre") |> html_text() |> str_c(collapse = "\n") |> str_replace_all("\u00a0", " ")
  tally <- str_match(text, "Yeas\\s*-\\s*(\\d+)\\s+Nays\\s*-\\s*(\\d+)\\s+Not Voting\\s*-\\s*(\\d+)")
  chair <- str_match(text, "(?i:In the Chair|Presiding):\\s*([^\\n]+?)\\s*(\\n|$)")[, 2]
  senate <- str_detect(text, "VA\\s+VO")
  lines <- str_split_1(text, "\\n")
  body <- lines[seq_along(lines) > max(which(str_detect(lines, "^\\s*(VA\\s+VO\\s+)?MEMBER")), 0)]
  body <- body[cumsum(str_detect(body, "(?i)In the Chair:|Presiding:|Y=Yea|President:|Speaker:")) == 0]
  code <- if (senate) "(?<=^|\\s)(?:(?:_|-|Y|N|EX|AB)\\s+)?(Y|N|-|EX|CH|AB|_)\\s+" else "(?<=^|\\s)(Y|N|-|EX|CH|AB|_)\\s{2,}"
  entry <- str_c(code, "([A-Z](?:\\S| (?=\\S))*)")
  found <- str_match_all(body, entry) |> map(as_tibble, .name_repair = "minimal") |> map(\(x) set_names(x, c("all", "code", "name"))) |> list_rbind()
  found <- found |> mutate(name = str_remove(str_squish(name), "^(Speaker|President) (?=[A-Z])"))
  if (any(found$name == "The Chair")) {
    found <- found |> filter(code != "CH") |> mutate(name = if_else(name == "The Chair", coalesce(chair, name), name))
  }
  if (str_detect(text, "RCALL")) {  # 1998-2000 Senate layout: tally in one row under the headings
    row <- str_match(text, "(?:(R\\d)\\s+)?(A\\d+\\S*)?\\s+\\d+/\\d+/\\d+.*?(\\d{3})\\s+(\\d{3})\\s+(\\d{3})")
    reading <- str_remove(row[, 2], "R")
    amendment <- row[, 3]
    tally <- row[, c(1, 4, 5, 6), drop = FALSE]
  } else {
    reading <- str_match(text, "Reading Number \\.:\\s*([1-9])")[, 2]
    amendment <- str_match(text, "Amendment Number:[ \\t]*(?!Time)([A-Z0-9]+)")[, 2]
  }
  list(
    motion = str_c(if (!is.na(reading)) str_c(", reading ", reading), if (!is.na(amendment)) str_c(", amendment ", amendment)),
    tally = as.integer(tally[, 2:4]),
    roll_call = found |> transmute(name, response = case_when(code == "Y" ~ "Yea", code == "N" ~ "Nay", code == "EX" ~ "Excused", code == "AB" ~ "Absent", .default = "NV"))
  )
}

# Votes from 2010 on are PDFs: "Y  Roberson, K-111", with no code for a member who did not vote
parse_pdf_roll_call <- function(url, name) {
  file <- path(CACHE_PATH, name, ext = "pdf")
  if (!file_exists(file)) {
    page <- resp_body_raw(ask_site(url))
    if (rawToChar(page[1:4]) != "%PDF") stop("not a PDF: ", url)
    writeBin(page, file)
  }
  text <- system2("pdftotext", c("-layout", shQuote(file), "-"), stdout = TRUE)
  body <- text[seq_along(text) > max(which(str_detect(text, "Presiding")), 0)]
  found <- str_match_all(body, "(?:(?<=\\s)(Y|N|EX|AB)\\s+)?([A-Z][^\\d]*?)-(\\d{1,3})(?=\\s|$)") |> map(\(m) tibble(code = m[, 2], name = m[, 3], district = as.integer(m[, 4]))) |> list_rbind()
  tally <- str_match(str_c(text, collapse = " "), "Yeas\\s*-\\s*(\\d+)\\s+Nays\\s*-\\s*(\\d+)\\s+Not Voting\\s*-\\s*(\\d+)")
  list(
    tally = as.integer(tally[, 2:4]),
    roll_call = found |> transmute(name = str_remove(str_squish(name), "^(Speaker|President) (?=[A-Z])"), district,
                                   response = case_when(code == "Y" ~ "Yea", code == "N" ~ "Nay", code == "EX" ~ "Excused", code == "AB" ~ "Absent", .default = "NV"))
  )
}

parse_floor_votes <- function(page, uuid) {
  page |>
    html_elements("#tabBodyVoteHistory table tbody tr") |>
    map(\(row) {
      link <- html_element(row, "a") |> html_attr("href")
      cells <- html_elements(row, "td") |> html_text2() |> str_squish()
      if (length(cells) < 4 || is.na(link) || !str_detect(link, "/Vote/")) return(NULL)
      listed <- str_match(cells[4], "(\\d+) Yeas - (\\d+) Nays")
      date <- as_date(mdy_hm(cells[2], quiet = TRUE))
      name <- str_c(uuid, "_", path_ext_remove(path_file(link)))
      roll <- if (str_detect(link, regex("\\.pdf$", ignore_case = TRUE))) parse_pdf_roll_call(str_c(SITE, link), name) else parse_roll_call(fetch_page(str_c(SITE, link), name, "MEMBER"))
      yeas <- as.integer(listed[, 2])
      nays <- as.integer(listed[, 3])
      matches <- sum(roll$roll_call$response == "Yea") == yeas && sum(roll$roll_call$response == "Nay") == nays
      if (!matches) message("  members do not match ", yeas, "-", nays, ": ", link)
      tibble(chamber = str_sub(cells[3], 1, 1), date, description = str_c("Floor vote: ", cells[1], str_flatten(roll$motion)), yeas, nays, other = roll$tally[3],
             roll_call = list(if (matches) roll$roll_call else roll$roll_call[0, ]))
    }) |>
    list_rbind()
}

# Tallies printed in the history: committee votes, and floor votes that have no roll-call page
parse_history_votes <- function(history, floor) {
  empty <- tibble(name = character(), response = character())
  tallies <- history |>
    mutate(action = str_replace_all(action, "(\\d+) Yeas,? (\\d+) Nays", "YEAS \\1 NAYS \\2")) |>
    mutate(hits = str_match_all(action, regex("([^;]*);?\\s*YEAS\\s+(\\d+)\\s+NAYS\\s+(\\d+)", ignore_case = TRUE))) |>
    filter(map_int(hits, nrow) > 0)
  if (nrow(tallies) == 0) return(NULL)
  tallies <- tallies |>
    mutate(hits = map(hits, \(h) tibble(description = str_squish(h[, 2]), yeas = as.integer(h[, 3]), nays = as.integer(h[, 4])))) |>
    unnest(hits) |>
    transmute(chamber = str_sub(body, 1, 1), date, description, yeas, nays, other = NA_integer_)
  if (nrow(tallies) == 0) return(NULL)
  if (NROW(floor) > 0) tallies <- tallies |> anti_join(floor, by = c("chamber", "date", "yeas", "nays"))
  if (nrow(tallies) == 0) return(NULL)
  tallies |> mutate(roll_call = rep(list(empty), n()))
}

final_status <- function(history) {
  text <- str_c(history$action, collapse = " | ")
  case_when(
    str_detect(text, regex("vetoed by governor", ignore_case = TRUE)) & !str_detect(text, regex("veto overridden|became law", ignore_case = TRUE)) ~ "Vetoed",
    str_detect(text, regex("approved by governor|became law without|chapter no\\.? ?\\d|filed with secretary of state", ignore_case = TRUE)) ~ "Enacted",
    .default = last(history$action)
  )
}

COMMITTEE <- regex("committee|council|elections|appropriations|policy|judiciary|government|affairs|reapportionment|redistricting|education|commerce|agriculture|rules| & | and ", ignore_case = TRUE)

# "GENERAL BILL by Rules, Ethics & Elections ; Goodlette ; (CO-INTRODUCERS) Murman"
parse_sponsors <- function(page) {
  text <- page |> html_element(xpath = "//div[@id='snapshot']/preceding-sibling::h2[1]/following-sibling::p[1]") |> html_text2() |> str_squish()
  halves <- str_split_1(coalesce(str_match(text, "\\bby\\s+(.*)$")[, 2], ""), "\\(CO-INTRODUCERS\\)")
  split_names <- \(x) str_split_1(x, "\\s*;\\s*") |> str_squish() |> discard(\(n) n == "")
  lead <- split_names(halves[1])
  more <- if (length(halves) > 1) split_names(halves[2]) else character()
  tibble(sponsor_name = c(lead, more), sponsor_type = rep(c("sponsor", "cosponsor"), c(length(lead), length(more)))) |>
    mutate(sponsor_type = if_else(str_detect(sponsor_name, COMMITTEE), "committee", sponsor_type))
}

surname <- \(x) str_to_lower(str_remove_all(str_remove(coalesce(x, ""), ",.*"), "[^A-Za-z]"))
words <- \(x) unique(str_sub(str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{5,}")[[1]], 1, 6))

scrape_bill <- function(uuid, year, bill_num, sponsor, text_start, ...) {
  message(uuid)
  number <- as.integer(str_extract(bill_num, "\\d+"))
  # special sessions carry a letter: FL2003H29-B is HB 29 of session 2003B
  session <- str_c(year, coalesce(str_match(uuid, "-([A-Z])$")[, 2], ""))
  url <- glue("{SITE}/Session/Bill/{session}/{number}")
  page <- fetch_page(url, uuid, "The Florida Senate")
  title <- page |> html_elements("h2") |> html_text2() |> str_squish() |> str_subset("^(CS/)*[HS][BCJRM]\\w* \\d+") |> first()
  if (is.na(title) || as.integer(str_extract(title, "\\d+")) != number || str_sub(str_remove(title, "^(CS/)+"), 1, 1) != str_sub(bill_num, 1, 1)) {
    return(tibble(uuid, found = FALSE, note = "no bill page"))
  }
  state_bill_id <- str_remove_all(str_remove(str_extract(title, "^[^:]+"), "^(CS/)+"), " ")
  history <- parse_history(page)
  sponsors <- parse_sponsors(page)
  long_title <- page |> html_element(xpath = "//div[@id='snapshot']/preceding-sibling::p[1]") |> html_text2() |> str_squish()
  ours <- surname(sponsor)
  by_sponsor <- ours != "" && any(map_lgl(surname(sponsors$sponsor_name), \(x) x != "" && (str_detect(ours, fixed(x)) || str_detect(x, fixed(ours)))))
  overlap <- mean(words(str_remove(long_title, ".*?;")) %in% words(text_start))
  # a committee bill names its members in the opening lines of our text
  opening <- str_to_lower(str_remove_all(str_sub(coalesce(text_start, ""), 1, 400), "[^A-Za-z]"))
  named <- surname(sponsors$sponsor_name[sponsors$sponsor_type != "committee"])
  by_sponsor <- by_sponsor || (length(named) > 1 && all(str_detect(opening, fixed(head(named, 3)))))
  same <- by_sponsor || (is.finite(overlap) && overlap >= .3)

  log <- tibble(uuid, found = TRUE, same_bill = if (same) TRUE else NA, page_title = title, overlap = round(overlap, 2), sponsor_match = by_sponsor)
  if (!same) return(log |> mutate(note = str_c("not confirmed: ", str_trunc(long_title, 150))))

  ids <- list(uuid = uuid, state = "FL", session = session, state_bill_id = state_bill_id)
  status <- final_status(history)
  floor <- parse_floor_votes(page, uuid)
  votes <- bind_rows(floor, parse_history_votes(history, floor))
  if (nrow(votes) > 0) votes <- arrange(votes, date)
  write_output(c(ids, list(title = str_remove(title, "^[^:]+:\\s*"), description = long_title, status = status, state_url = as.character(url), votes_covered = "member")), "bill_metadata", uuid)
  write_output(c(ids, list(history = history |> transmute(date = as.character(date), action = if_else(body == "", action, str_c(body, ": ", action))))), "bill_history", uuid)
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)
  file_delete(dir_ls(path(OUTPUT_PATH, "votes"), regexp = str_c("/", uuid, "_")))
  if (nrow(votes) > 0) {
    votes |>
      mutate(vote_name = str_c(uuid, "_", format(date, "%Y%m%d"), "_", row_number())) |>
      pwalk(\(chamber, date, description, yeas, nays, other, roll_call, vote_name) {
        write_output(c(ids, list(chamber = chamber, date = as.character(date), description = description, yeas = yeas, nays = nays, other = other, roll_call = roll_call)), "votes", vote_name)
      })
  }
  with_members <- if (nrow(votes) > 0) sum(map_int(votes$roll_call, nrow) > 0) else 0
  bind_cols(log, tibble(status = status, sponsors = nrow(sponsors), actions = nrow(history), votes = nrow(votes), member_votes = with_members))
}

# Bills to scrape ---------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "FL_bills_to_process.csv"), show_col_types = FALSE)
results <- pmap(bills, \(...) {
  tryCatch(scrape_bill(...), error = \(e) {
    message("  failed: ", conditionMessage(e))
    tibble(uuid = list(...)$uuid, found = NA, note = str_trunc(conditionMessage(e), 200))
  })
}) |>
  list_rbind()
write_csv(results, path(OUTPUT_PATH, "FL_scrape_log.csv"))
message(sum(results$found %in% TRUE), " of ", nrow(results), " bills scraped")
