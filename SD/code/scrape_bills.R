##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape SD bills (metadata, history, sponsors, votes), 2001-2009
## Date: December 2026
## Author: Joe Loffredo
##################################################

# The legislature's own JSON API has every bill, action, sponsor and roll call (floor and committee) for these years.
# South Dakota sessions are annual and bills do not carry over, so a bill is looked up in the session of its year.
# Responses are cached in SD/intermediate/json.
# Usage (from the repo root): Rscript --no-init-file SD/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(jsonlite)
library(fs)

API <- "https://sdlegislature.gov/api"
CACHE_PATH <- "SD/intermediate/json"
# BILL_FOLDER=SD/output_missing runs the bill list in that folder and writes there
OUTPUT_PATH <- Sys.getenv("BILL_FOLDER", "SD/output")
SESSIONS <- c("2001" = 51, "2002" = 53, "2003" = 54, "2004" = 56, "2005" = 57, "2006" = 59, "2007" = 61, "2008" = 4, "2009" = 7)
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(CACHE_PATH)

# Functions ---------------------------------------------------------------
fetch <- function(endpoint, name) {
  file <- path(CACHE_PATH, name, ext = "json")
  if (!file_exists(file)) {
    body <- request(str_c(API, "/", endpoint)) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 1) |>
      req_retry(max_tries = 4) |>
      req_perform() |>
      resp_body_string()
    fromJSON(body)
    write_file(body, file)
  }
  fromJSON(file, simplifyVector = FALSE)
}

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

tidy_text <- function(x) str_squish(str_remove_all(x, "<[^>]+>"))
key_words <- function(x) unique(str_sub(str_extract_all(str_to_lower(x), "[a-z]{4,}")[[1]], 1, 6))

parse_actions <- function(actions) {
  map(actions, \(x) {
    tibble(
      date = str_sub(x$ActionDate, 1, 10),
      body = x$ActionCommittee$Body %||% NA,
      floor = x$ActionCommittee$FullBody %||% NA,
      actor = x$ActionCommittee$FullName %||% NA,
      text = str_remove(str_squish(x$StatusText), ",$"),
      assigned = x$AssignedCommittee$FullName %||% NA,
      result = x$Result %||% NA,
      vote_id = x$Vote$VoteId %||% NA,
      yeas = if (is.null(x$Vote)) NA else x$Vote$Yeas %||% 0L,
      nays = if (is.null(x$Vote)) NA else x$Vote$Nays %||% 0L
    )
  }) |>
    list_rbind() |>
    mutate(
      result_text = case_when(is.na(vote_id) ~ "", result == "P" ~ ", Passed", result == "F" ~ ", Failed", .default = ""),
      action = str_c(
        if_else(body %in% "H", "House: ", if_else(body %in% "S", "Senate: ", "")),
        if_else(floor %in% FALSE, str_c(actor, " - "), ""), text,
        if_else(str_detect(text, "[Rr]eferred") & !is.na(assigned), str_c(" ", assigned), ""), result_text
      )
    )
}

find_status <- function(actions, type) {
  text <- actions$text
  last_governor <- last(str_subset(text, "^(Signed by (the )?Governor|Vetoed)"))
  passed <- actions |> filter(floor, result == "P", !is.na(vote_id), str_detect(text, "Do Pass|Adopt Resolution|Concur"))
  if (any(str_detect(text, "^Signed by (the )?Governor"))) return("Enacted: Signed by Governor")
  if (str_detect(type, "CR|JR") && all(c("H", "S") %in% passed$body)) return("Enacted: Adopted by both chambers")
  if (!is.na(last_governor)) return("Vetoed by Governor")
  last(actions$action)
}

scrape_vote <- function(vote_id, bill_id) {
  vote <- fetch(str_c("Votes/", vote_id), str_c("vote_", vote_id))
  stopifnot(bill_id %in% map_int(vote$Bill, "BillId"))
  members <- map(vote$RollCalls, \(x) tibble(name = str_c(x$LastName, ", ", x$FirstName), response = x$Vote1)) |>
    list_rbind() |>
    mutate(response = recode(response, "Not Voting" = "NV"))
  matches <- sum(members$response == "Yea") == vote$Yeas && sum(members$response == "Nay") == vote$Nays && !anyDuplicated(members$name)
  list(
    yeas = vote$Yeas, nays = vote$Nays, other = sum(vote$Excused, vote$Absent, vote$Present, vote$NotVoting),
    bills = length(vote$Bill), roll_call = if (matches) members else tibble(name = character(), response = character())
  )
}

scrape_bill <- function(uuid, year, bill_num, title, text_start, text_file, ...) {
  message(uuid)
  session <- SESSIONS[[as.character(year)]]
  parts <- str_match(bill_num, "^([A-Z]+)0*(\\d+)$")
  type <- recode(parts[2], H = "HB", S = "SB", SJRR = "SJR")
  listing <- fetch(str_c("Bills/Session/Light/", session), str_c("session_", session)) |>
    keep(\(x) x$BillType == type && x$BillNumberOnly == as.integer(parts[3]))
  if (length(listing) != 1) return(tibble(uuid, found = FALSE))
  bill_id <- listing[[1]]$BillId
  bill <- fetch(str_c("Bills/", bill_id), str_c("bill_", bill_id))
  actions <- parse_actions(fetch(str_c("Bills/ActionLog/", bill_id), str_c("actions_", bill_id)))

  ours <- if (!is.na(text_file) && file_exists(text_file)) read_file(text_file) else coalesce(text_start, title)
  overlap <- mean(key_words(bill$Title) %in% key_words(ours))
  if (overlap < .7) return(tibble(uuid, found = TRUE, same_bill = NA, page_title = bill$Title, note = "title does not match our text"))

  status <- find_status(actions, type)
  ids <- list(uuid = uuid, state = "SD", session = str_c(year, " Regular Session"), state_bill_id = str_c(type, parts[3]))
  url <- str_c("https://sdlegislature.gov/Session/Bill/", bill_id)
  write_output(c(ids, list(title = bill$Title, description = bill$Title, status = status, state_url = url, votes_covered = "member")), "bill_metadata", uuid)
  write_output(c(ids, list(history = actions |> select(date, action))), "bill_history", uuid)

  # P is the prime sponsor in each chamber; the one in the bill's own chamber is listed first
  sponsors <- if (length(bill$BillSponsor) > 0) {
    map(bill$BillSponsor, \(x) tibble(
      sponsor_name = str_c(x$Member$LastName, ", ", x$Member$FirstName),
      sponsor_type = if_else(x$SponsorType == "P", "sponsor", "cosponsor"), chamber = x$MemberType
    )) |>
      list_rbind()
  } else {
    tibble(sponsor_name = tidy_text(bill$BillCommitteeSponsor %||% character()), sponsor_type = "committee")
  }
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)

  votes <- actions |> filter(!is.na(vote_id)) |> distinct(vote_id, .keep_all = TRUE)
  details <- map(votes$vote_id, \(x) scrape_vote(x, bill_id))
  # the action log and the vote record each print a tally; a vote where they differ cannot be validated
  agree <- map2_lgl(details, seq_along(details), \(x, i) x$yeas == votes$yeas[i] && x$nays == votes$nays[i])
  votes <- votes[agree, ]
  details <- details[agree]
  walk(seq_along(details), \(i) {
    vote <- details[[i]]
    joint <- if (vote$bills > 1) str_c(" (one vote on ", vote$bills, " bills)") else ""
    write_output(
      c(ids, list(
        chamber = votes$body[i], date = votes$date[i], description = str_c(str_remove(votes$action[i], "^(House|Senate): "), joint),
        yeas = vote$yeas, nays = vote$nays, other = vote$other, roll_call = vote$roll_call
      )),
      "votes", str_c(uuid, "_", str_remove_all(votes$date[i], "-"), "_", i)
    )
  })
  tally_only <- sum(map_int(details, \(x) nrow(x$roll_call)) == 0)
  tibble(
    uuid, found = TRUE, same_bill = TRUE, page_title = bill$Title, status, sponsors = nrow(sponsors), actions = nrow(actions),
    votes = length(details), member_votes = length(details) - tally_only,
    note = if (!all(agree)) str_c(sum(!agree), " vote(s) left out: the source prints two different tallies") else NA_character_
  )
}

# Bills to scrape ---------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "SD_bills_to_process.csv"), show_col_types = FALSE)
results <- pmap(bills, \(...) {
  tryCatch(scrape_bill(...), error = \(e) {
    message("  failed: ", conditionMessage(e))
    tibble(uuid = list(...)$uuid, found = NA, note = conditionMessage(e))
  })
}) |>
  list_rbind()
write_csv(results, path(OUTPUT_PATH, "SD_scrape_log.csv"))
message(sum(results$same_bill %in% TRUE), " of ", nrow(results), " bills; ", sum(results$votes, na.rm = TRUE), " votes, ", sum(results$member_votes, na.rm = TRUE), " with members")
