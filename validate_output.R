##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Check a state's scraped output against OUTPUT_FORMAT.md and the legislator panel
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Usage (from the repo root): Rscript --no-init-file validate_output.R <ST> [output folder]
library(tidyverse)
library(jsonlite)
library(fs)

args <- commandArgs(trailingOnly = TRUE)
state_code <- args[1]
out <- path(state_code, if (length(args) > 1) args[2] else "output")
erc <- "~/Desktop/GitHub/election-roll-call"
options(width = 200)

read_folder <- function(folder) {
  files <- dir_ls(path(out, folder), glob = "*.json")
  # earlier scrapers wrap the arrays in a second list
  records <- map(files, \(f) {
    x <- read_json(f, simplifyVector = TRUE)
    for (field in c("history", "sponsors", "roll_call")) {
      if (is.list(x[[field]]) && !is.data.frame(x[[field]]) && length(x[[field]]) == 1) x[[field]] <- x[[field]][[1]]
    }
    x
  })
  set_names(records, path_ext_remove(path_file(files)))
}
problem <- function(label, ids) {
  ids <- unique(ids[!is.na(ids)])
  message(if (length(ids) == 0) "ok       " else "PROBLEM  ", label, if (length(ids) > 0) str_c(": ", length(ids), " e.g. ", str_c(head(ids, 5), collapse = ", ")))
}
text_or_na <- function(x) if (length(x) == 0) NA_character_ else as.character(x[[1]])

# Files and fields --------------------------------------------------------
bills <- read_csv(path(out, str_c(state_code, "_bills_to_process.csv")), show_col_types = FALSE, col_types = cols(.default = "c"))
log <- read_csv(path(out, str_c(state_code, "_scrape_log.csv")), show_col_types = FALSE, col_types = cols(.default = "c"))
meta_raw <- read_folder("bill_metadata")
meta <- map(meta_raw, \(x) tibble(uuid = text_or_na(x$uuid), title = text_or_na(x$title), status = text_or_na(x$status), votes_covered = text_or_na(x$votes_covered))) |> list_rbind()
history <- map(read_folder("bill_history"), \(x) tibble(uuid = text_or_na(x$uuid), date = as.character(x$history$date %||% NA), action = as.character(x$history$action %||% NA))) |> list_rbind()
sponsors <- map(read_folder("sponsors"), \(x) if (NROW(x$sponsors) > 0) tibble(uuid = text_or_na(x$uuid), name = x$sponsors$sponsor_name, type = x$sponsors$sponsor_type)) |> list_rbind()
votes_raw <- read_folder("votes")
votes <- imap(votes_raw, \(x, id) tibble(vote = id, uuid = text_or_na(x$uuid), chamber = text_or_na(x$chamber), date = text_or_na(x$date), description = text_or_na(x$description),
  yeas = as.integer(text_or_na(x$yeas)), nays = as.integer(text_or_na(x$nays)), members = NROW(x$roll_call),
  ry = sum(x$roll_call$response == "Yea"), rn = sum(x$roll_call$response == "Nay"))) |> list_rbind()
members <- imap(votes_raw, \(x, id) if (NROW(x$roll_call) > 0) tibble(vote = id, chamber = x$chamber, date = x$date, name = x$roll_call$name, response = x$roll_call$response)) |> list_rbind()

message("\n", state_code, ": ", nrow(bills), " bills; found ", sum(log$found %in% "TRUE"), ", not found ", sum(log$found %in% "FALSE"), ", fetch failed ", sum(is.na(log$found)),
  "; another bill ", sum(log$same_bill %in% "FALSE"), "; votes ", nrow(votes), " (", sum(votes$members > 0), " with members) on ", n_distinct(votes$uuid), " bills")
problem("listed bills missing from the log", setdiff(bills$uuid, log$uuid))
problem("output for bills not listed", setdiff(c(meta$uuid, history$uuid, sponsors$uuid, votes$uuid), bills$uuid))
problem("no title", meta$uuid[is.na(meta$title) | meta$title == ""])
problem("no history", setdiff(meta$uuid, history$uuid[!is.na(history$action)]))
problem("history date not a date", history$uuid[!is.na(history$date) & is.na(ymd(history$date, quiet = TRUE))])
problem("votes_covered not member/tally/none", meta$uuid[!meta$votes_covered %in% c("member", "tally", "none")])
problem("votes on a bill marked votes_covered none", intersect(votes$uuid, meta$uuid[meta$votes_covered == "none"]))
problem("history shows a tally but no vote file", history |> filter(str_detect(action, regex("(yeas|ayes|yea|aye)\\W{0,3}\\d+|\\b\\d{2,3}\\s?-\\s?\\d{1,3}\\b", ignore_case = TRUE)), !uuid %in% votes$uuid) |> pull(uuid))
if (nrow(votes) > 0) {
  problem("vote chamber not H/S", votes$vote[!votes$chamber %in% c("H", "S")])
  problem("vote without a tally", votes$vote[is.na(votes$yeas) | is.na(votes$nays)])
  problem("member list does not match the tally", votes$vote[votes$members > 0 & (votes$ry != votes$yeas | votes$rn != votes$nays)])
  problem("same vote twice on a bill", votes |> filter(n() > 1, .by = c(uuid, chamber, date, description, yeas, nays)) |> pull(vote))
  problem("vote date outside the legislature", votes |> mutate(y = as.integer(str_sub(uuid, 3, 6)), v = year(ymd(date, quiet = TRUE))) |> filter(is.na(v) | v < y - 2 | v > y + 2) |> pull(vote))
}
if (NROW(members) > 0) {
  problem("response not in the list", members$vote[!members$response %in% c("Yea", "Nay", "NV", "Absent", "Excused")])
  problem("member twice in one vote", members |> filter(n() > 1, .by = c(vote, name)) |> pull(vote))
}

# Against our records -----------------------------------------------------
both <- meta |> inner_join(bills |> select(uuid, ours = title, enacted), by = "uuid")
words <- \(x) map(str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{4,}"), unique)
both <- both |> mutate(shared = map2_dbl(words(title), words(ours), \(a, b) if (length(b) == 0) NA else length(intersect(str_sub(a, 1, 5), str_sub(b, 1, 5))) / min(length(a), length(b))))
message("\nBills whose page title shares under 30% of words with ours (check by hand): ", sum(both$shared < .3, na.rm = TRUE))
both |> filter(shared < .3) |> slice_head(n = 15) |> transmute(uuid, page = str_trunc(title, 80), ours = str_trunc(ours, 80)) |> as.data.frame() |> print()
mismatch <- both |> filter(!is.na(enacted), str_detect(status, "^Enacted") != (enacted == "TRUE"))
message("\nEnacted differs from our record: ", nrow(mismatch))
mismatch |> slice_head(n = 25) |> transmute(uuid, enacted, status = str_trunc(status, 60), title = str_trunc(title, 70)) |> as.data.frame() |> print()
message("\nBy year: bills, enacted, bills with votes, coverage")
meta |> mutate(year = str_sub(uuid, 3, 6), voted = uuid %in% votes$uuid) |>
  summarise(bills = n(), enacted = sum(str_detect(status, "^Enacted")), voted = sum(voted), member = sum(votes_covered == "member"), tally = sum(votes_covered == "tally"), none = sum(votes_covered == "none"), .by = year) |>
  arrange(year) |> as.data.frame() |> print()

# Names against the panel -------------------------------------------------
source(path_expand(path(erc, "pipeline/helpers.R")))
person <- readRDS(path_expand(path(erc, "person/output/all_legislators.rds"))) |> filter(STATE == state_code)
seats <- scraped_name_seats(haven::read_dta(path_expand(path(erc, "person/input/shor_mccarty/shor mccarty 1993-2022 individual legislator data January 2025 release.dta")))) |> filter(state == state_code)
no_fuzzy <- tibble(state = character(), year = integer(), chamber = character(), name = character(), PERSON_UUID = person$PERSON_UUID[0])
names_used <- bind_rows(
  if (NROW(members) > 0) members |> transmute(list = "roll call", year = year(ymd(date, quiet = TRUE)), chamber = if_else(chamber == "S", "upper", "lower"), name = str_to_upper(str_squish(name))),
  if (NROW(sponsors) > 0) sponsors |> filter(type != "committee") |> transmute(list = "sponsor", year = as.integer(str_sub(uuid, 3, 6)), chamber = if_else(str_sub(uuid, 7, 7) == "S", "upper", "lower"), name = str_to_upper(str_squish(name)))
) |>
  mutate(state = state_code, year = as.integer(year))
if (nrow(names_used) > 0) {
  lookup <- resolve_scraped_names(names_used |> distinct(state, year, chamber, name) |> drop_na(), person, seats, no_fuzzy)$lookup
  names_used <- names_used |> left_join(lookup |> select(state, year, chamber, name, match), by = c("state", "year", "chamber", "name"))
  message("\nNames linked to a legislator (a later step also links misspellings)")
  names_used |> summarise(rows = n(), linked = round(mean(match %in% c("panel", "seat", "near", "half")), 3), ambiguous = round(mean(match %in% "ambiguous"), 3), .by = list) |> as.data.frame() |> print()
  message("Most common unlinked names")
  names_used |> filter(!match %in% c("panel", "seat", "near", "half")) |> count(list, year, chamber, name, match, sort = TRUE) |> slice_head(n = 20) |> as.data.frame() |> print()
}
