##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape MT bills (metadata, history, sponsors, votes), 2001-2007
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Source: the archive API behind bills.legmt.gov (bills, sponsors, actions and tallies) and its floor vote sheets
# (PDF, one per roll call, each member's vote). No key needed. The site asks for 10 seconds between requests.
# Cosponsors are read from the "Introduced by" line of our saved bill text, which is the Legislature's own copy.
# Four bills listed under 2026 were filed early for the 2027 session and come from the API for current sessions.
# Usage (from the repo root): Rscript --no-init-file MT/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(jsonlite)
library(glue)
library(fs)

API <- "https://api.legmt.gov"
CACHE_PATH <- "MT/intermediate"
# BILL_FOLDER=MT/output_missing runs the bill list in that folder and writes there
OUTPUT_PATH <- Sys.getenv("BILL_FOLDER", "MT/output")
SESSIONS <- tribble(
  ~session, ~ordinal, ~year,
  20011, 57, 2001,
  20031, 58, 2003,
  20051, 59, 2005,
  20071, 60, 2007
)
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(path(CACHE_PATH, c("api", "sheets")))

# Download ----------------------------------------------------------------
fetch <- function(url, file, body = NULL) {
  if (!file_exists(file)) {
    message(path_file(file))
    call <- request(url) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 0.1, realm = "legmt") |>
      req_timeout(180) |>
      req_retry(max_tries = 4, retry_on_failure = TRUE)
    if (!is.null(body)) call <- req_body_json(call, body)
    response <- req_perform(call)
    temp <- str_c(file, ".part")
    writeBin(resp_body_raw(response), temp)
    file_move(temp, file)
  }
  file
}
read_api <- function(...) read_json(fetch(...))

fetch_session <- function(session) {
  page <- \(i) {
    read_api(glue("{API}/archive/v1/bills/search?limit=100&offset={i}"), path(CACHE_PATH, "api", glue("bills_{session}_{i}.json")),
             list(sessionId = session, sortBy = "billNumber"))$bills
  }
  first <- page(0)
  pages <- if (first$totalPages > 1) map(seq_len(first$totalPages - 1), page) else list()
  c(first$content, list_flatten(map(pages, "content")))
}

fetch_sheet_index <- function(session, ordinal, chamber) {
  folder <- read_api(
    glue("{API}/docs/v1/folders/findByPath?path={ordinal}%2F{session}%2FBills%2FFloorVotes%2F{chamber}"),
    path(CACHE_PATH, "api", glue("folder_{session}_{chamber}.json"))
  )$id
  read_api(glue("{API}/docs/v1/documents/listByFolder?folderId={folder}"), path(CACHE_PATH, "api", glue("sheets_{session}_{chamber}.json"))) |>
    map(\(x) {
      attributes <- set_names(map(x$attributes, \(a) a$stringValue %||% NA_character_), map_chr(x$attributes, "name"))
      tibble(session, chamber = str_sub(chamber, 1, 1), sheet = str_to_upper(path_ext_remove(x$fileName)),
             sheet_bill = attributes$BillNumber %||% NA_character_, link = attributes$DocumentLink %||% NA_character_)
    }) |>
    list_rbind()
}


fetch_sheet <- function(session, sheet, link) fetch(link, path(CACHE_PATH, "sheets", glue("{session}_{sheet}.pdf")))

# Members -----------------------------------------------------------------
fetch_members <- function(session) {
  read_api(glue("{API}/archive/v1/legislators/findBySession?sessionId={session}&limit=9999"), path(CACHE_PATH, "api", glue("members_{session}.json")))$content |>
    map(\(x) tibble(session, last = x$lawEntity$lastName, first = x$lawEntity$firstName, chamber = x$chamber$houseCode, position = x$position$description %||% NA_character_)) |>
    list_rbind() |>
    distinct()
}

# "D. BROWN" -> "BROWN, D"
last_first <- function(x) {
  x <- str_squish(x)
  initial <- str_match(x, "^((?:[A-Z][A-Za-z]{0,2}\\.\\s*)+)(.+)$")
  if_else(is.na(initial[, 1]), x, str_c(initial[, 3], ", ", str_remove_all(str_squish(initial[, 2]), "\\.")))
}

# A sponsor line gives a surname, with initials when two members share it
find_member <- function(name, members) {
  parts <- str_split_fixed(last_first(name), ", ", 2)
  key <- \(x) str_remove_all(str_to_upper(x), "[^A-Z]")
  hits <- members |> filter(key(last) == key(parts[1]), startsWith(key(first), key(parts[2])))
  if (nrow(hits) == 1) {
    tibble(sponsor_name = str_c(hits$last, ", ", hits$first), sponsor_chamber = hits$chamber)
  } else {
    chamber <- if (n_distinct(hits$chamber) == 1) hits$chamber[1] else NA_character_
    tibble(sponsor_name = last_first(name), sponsor_chamber = chamber)
  }
}

read_introducers <- function(text_file) {
  if (is.na(text_file) || !file_exists(text_file)) return(character())
  read_file(text_file) |>
    str_squish() |>
    str_match("INTRODUCED BY\\s+(.{1,1500}?)\\s*(?:\\b\\d{1,2}\\s+)?(?:BY REQUEST|A BILL FOR|AN ACT|A JOINT|A RESOLUTION)") |>
    pluck(2) |>
    str_split_1(",\\s*|\\s+AND\\s+") |>
    str_squish() |>
    discard(\(x) is.na(x) | x == "")
}

# Vote sheets -------------------------------------------------------------
SIDES <- c(Yeas = "Yea", Ayes = "Yea", Nays = "Nay", Noes = "Nay", Excused = "Excused", `Absent or not voting` = "Absent")

parse_sheet <- function(file) {
  text <- system2("pdftotext", c("-layout", shQuote(file), "-"), stdout = TRUE) |> str_c(collapse = " ") |> str_squish()
  sides <- str_match_all(text, "(Yeas|Ayes|Nays|Noes|Excused|Absent or not voting)\\s*:\\s*(.*?)\\s*Total\\s*(\\d+)")[[1]]
  lists <- map(seq_len(nrow(sides)), \(i) {
    names <- sides[i, 3] |> str_remove("\\.$") |> str_split_1(",\\s*") |> str_squish() |> discard(\(x) x %in% c("", "None"))
    tibble(name = last_first(names), response = rep(SIDES[[sides[i, 2]]], length(names)))
  }) |>
    list_rbind()
  totals <- set_names(as.integer(sides[, 4]), SIDES[sides[, 2]])
  counted <- map_int(names(totals), \(r) sum(lists$response == r))
  list(
    bill = str_match(text, "Bill:\\s*(?:[A-Z]{2}\\s+)?([HS][BJ]R?\\s*\\d+)")[, 2],
    date = mdy(str_match(text, "Date:\\s*(\\d{1,2}/\\d{1,2}/\\d{4})")[, 2], quiet = TRUE),
    motion = str_squish(str_match(text, "Motion:\\s*(.*?)\\s*(?:Yeas|Ayes)\\s*:")[, 2]),
    yeas = unname(totals["Yea"]), nays = unname(totals["Nay"]), other = sum(totals[names(totals) %in% c("Excused", "Absent")]),
    roll_call = lists,
    matches = all(c("Yea", "Nay") %in% names(totals)) && all(counted == totals)
  )
}

# Sheets list the presiding officer by title; the roster says who that was
name_presiding <- function(roll_call, session, chamber) {
  officer <- MEMBERS |> filter(.data$session == .env$session, .data$chamber == .env$chamber, position == if_else(.env$chamber == "H", "Speaker", "President"))
  if (nrow(officer) != 1) stop("no single presiding officer: ", session, chamber)
  roll_call |> mutate(name = if_else(str_detect(name, "^(Speaker|President)\\b"), str_c(officer$last, ", ", officer$first), name))
}

# One bill ----------------------------------------------------------------
write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}
stems <- function(x) str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{4,}")[[1]] |> str_sub(1, 5) |> unique()
overlap <- function(a, b) length(intersect(stems(a), stems(b))) / max(1, min(length(stems(a)), length(stems(b))))

scrape_bill <- function(uuid, year, title, sponsor, text_file) {
  message(uuid)
  session <- as.integer(str_c(year, "1"))
  # the site writes House joint resolutions as HJ
  type <- c(H = "HB", S = "SB", HJR = "HJ", HJ = "HJ", SJR = "SJ", SJ = "SJ")[[str_extract(str_sub(uuid, 7), "^[A-Z]+")]]
  number <- as.integer(str_extract(uuid, "\\d+$"))
  bill <- records |> keep(\(b) b$id$sessionId == session && str_trim(b$billType %||% "") == type && identical(as.integer(b$billNumber), number)) |> pluck(1)
  if (is.null(bill)) return(tibble(uuid, found = FALSE))
  members <- filter(MEMBERS, .data$session == .env$session)
  primary <- bill$primarySponsorBillRoles |> map(\(x) str_c(x$lawEntity$lastName, ", ", x$lawEntity$firstName)) |> list_c()
  same_sponsor <- str_remove_all(str_to_lower(str_remove(primary[1], ",.*")), "[^a-z]") == str_remove_all(str_remove(sponsor, ",.*"), "[^a-z]")
  same <- overlap(bill$shortTitle, title) >= .5
  log <- tibble(uuid, found = TRUE, same_bill = same, page_title = bill$shortTitle, match_title = overlap(bill$shortTitle, title), same_sponsor)
  if (!same) return(mutate(log, note = "title does not match ours"))

  actions <- bill$billActions |>
    map(\(a) tibble(
      time = ymd_hms(a$date, quiet = TRUE), action = a$actionType$description,
      yeas = as.integer(a$yesVotes %||% NA), nays = as.integer(a$noVotes %||% NA), sheet = str_to_upper(a$voteSeq %||% NA),
      committee = a$committee$committeeName %||% NA_character_
    )) |>
    list_rbind() |>
    mutate(order = row_number()) |>
    arrange(time, desc(order)) |>
    mutate(
      date = as_date(time),
      chamber = str_match(action, "^\\(([HS])\\)")[, 2],
      text = str_remove(action, "^\\([A-Z]+\\)\\s*"),
      text = if_else(is.na(committee), text, str_c(text, " [", str_remove(committee, "^\\([A-Z]\\)\\s*"), "]"))
    )
  all_text <- str_c(actions$action, collapse = " | ")
  status <- case_when(
    str_detect(all_text, "Chapter Number Assigned|Became Law|Filed with Secretary of State|Transmitted to Secretary of State") ~ "Enacted",
    str_detect(all_text, "Vetoed by Governor") & !str_detect(all_text, "Veto Overridden by (House|Senate).*Veto Overridden|Override.*Passed.*Override.*Passed") ~ "Vetoed",
    .default = last(actions$text)
  )
  ids <- list(uuid = uuid, state = "MT", session = str_c(year, " Regular Session"), state_bill_id = str_c(type, number))
  url <- glue("https://bills.legmt.gov/#/bill/{session}/{bill$id$billDraftNumber}?open_tab=sum")
  write_output(c(ids, list(title = bill$shortTitle, description = bill$shortTitle, status = status, state_url = as.character(url), votes_covered = "member")), "bill_metadata", uuid)
  history <- actions |> transmute(
    date = as.character(date),
    action = str_c(case_when(chamber == "H" ~ "House: ", chamber == "S" ~ "Senate: ", .default = ""), text, if_else(is.na(yeas), "", str_c(" ", yeas, "-", nays)))
  )
  write_output(c(ids, list(history = history)), "bill_history", uuid)

  introducers <- read_introducers(text_file)
  sponsors <- map(primary, \(n) tibble(sponsor_name = n, sponsor_chamber = str_sub(type, 1, 1))) |>
    c(map(introducers, \(n) find_member(n, members))) |>
    list_rbind() |>
    distinct(sponsor_name, .keep_all = TRUE) |>
    filter(!(row_number() > length(primary) & map_lgl(sponsor_name, \(n) !str_detect(n, ",") & any(str_starts(str_to_upper(primary), str_c(str_to_upper(n), ",")))))) |>
    mutate(sponsor_type = if_else(row_number() <= length(primary), "sponsor", "cosponsor"), .after = sponsor_name)
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)

  # every sheet filed under this bill, plus the tallies that have no sheet
  listed <- SHEETS |>
    filter(.data$session == .env$session, str_remove_all(sheet_bill, "[\\s.]") == str_c(type, number) | sheet %in% actions$sheet)
  sheet_votes <- pmap(listed, \(session, chamber, sheet, link, ...) {
    parsed <- parse_sheet(fetch_sheet(session, sheet, link))
    # a procedural motion may leave the bill number blank and name the bill in the motion
    if (is.na(parsed$bill)) parsed$bill <- str_extract(coalesce(parsed$motion, ""), "\\b[HS]B ?\\d+\\b")
    parsed$bill <- str_replace(parsed$bill, "^([HS])JR", "\\1J")
    if (!identical(str_remove_all(parsed$bill, "\\s"), str_c(type, number))) {
      message("  sheet ", sheet, " is for ", parsed$bill)
      return(NULL)
    }
    # 2001 sheets have no date; the history's date is used when its tally is the same
    dated <- actions |> filter(.data$sheet == .env$sheet, yeas == parsed$yeas, nays == parsed$nays)
    if (is.na(parsed$date) && nrow(dated) > 0) parsed$date <- dated$date[1]
    if (is.na(parsed$yeas) || is.na(parsed$date)) {
      message("  sheet ", sheet, " could not be read")
      return(NULL)
    }
    if (!parsed$matches) message("  sheet ", sheet, " does not match its totals")
    from <- actions |> filter(.data$sheet == .env$sheet)
    if (nrow(from) > 0 && !any(from$yeas %in% parsed$yeas & from$nays %in% parsed$nays)) message("  sheet ", sheet, ": history says ", from$yeas[1], "-", from$nays[1], ", sheet ", parsed$yeas, "-", parsed$nays)
    tibble(chamber, date = parsed$date, sheet, description = str_c(if (nrow(from) > 0) str_c(from$text[1], ": ") else "", parsed$motion),
           yeas = parsed$yeas, nays = parsed$nays, other = parsed$other,
           roll_call = list(if (parsed$matches) name_presiding(parsed$roll_call, session, chamber) else tibble(name = character(), response = character())))
  }) |>
    list_rbind()
  tallies <- actions |>
    filter(!is.na(yeas), !is.na(nays), yeas + nays > 0, !is.na(chamber), !sheet %in% sheet_votes$sheet) |>
    transmute(chamber, date, sheet, description = text, yeas, nays, other = NA_integer_, roll_call = list(tibble(name = character(), response = character())))
  # the history can cite the wrong sheet number; its tally then repeats a sheet no action points to
  if (nrow(sheet_votes) > 0) {
    unlinked <- sheet_votes |> filter(!sheet %in% actions$sheet)
    tallies <- anti_join(tallies, unlinked, by = c("chamber", "date", "yeas", "nays"))
  }
  votes <- bind_rows(sheet_votes, tallies)
  if (nrow(votes) > 0) votes <- votes |> arrange(date, sheet) |> mutate(name = str_c(uuid, "_", format(date, "%Y%m%d"), "_", row_number()))
  pwalk(votes, \(chamber, date, description, yeas, nays, other, roll_call, name, ...) {
    write_output(c(ids, list(chamber = chamber, date = as.character(date), description = description, yeas = yeas, nays = nays, other = other, roll_call = roll_call)), "votes", name)
  })
  stale <- setdiff(path_file(dir_ls(path(OUTPUT_PATH, "votes"), regexp = glue("{uuid}_"))), str_c(votes$name, ".json"))
  if (length(stale) > 0) message("  vote files no longer produced: ", str_c(stale, collapse = ", "))
  lost <- setdiff(na.omit(actions$sheet), sheet_votes$sheet)
  with_names <- sum(map_int(votes$roll_call, nrow) > 0)
  log |> mutate(status, sponsors = nrow(sponsors), actions = nrow(actions), votes = nrow(votes), member_votes = with_names,
                note = if (length(lost) > 0) str_c("no sheet for ", str_c(lost, collapse = ", ")) else NA_character_)
}

# Early filings for the 2027 session; nothing has been voted on yet
scrape_prefiled <- function(uuid, text_file) {
  text_start <- str_sub(str_squish(read_file(text_file)), 1, 1500)
  type <- if (str_sub(uuid, 7, 7) == "H") "HB" else "SB"
  number <- as.integer(str_sub(uuid, 8))
  bill <- PREFILED |> keep(\(b) identical(b$billType$code, type) && identical(as.integer(b$billNumber), number)) |> pluck(1)
  if (is.null(bill)) return(tibble(uuid, found = FALSE))
  same <- str_detect(coalesce(text_start, ""), glue("2027 {type} {number}\\.")) && overlap(bill$draft$shortTitle, text_start) >= .5
  log <- tibble(uuid, found = TRUE, same_bill = same, page_title = bill$draft$shortTitle, match_title = overlap(bill$draft$shortTitle, text_start))
  if (!same) return(mutate(log, same_bill = NA, note = "could not be matched to our text"))
  ids <- list(uuid = uuid, state = "MT", session = "2027 Regular Session", state_bill_id = str_c(type, number))
  history <- bill$draft$billStatuses |>
    map(\(x) tibble(time = x$timeStamp, action = str_replace(x$billStatusCode$name, "^\\((H|S)\\)\\s*", \(m) if_else(str_detect(m, "H"), "House: ", "Senate: ")))) |>
    list_rbind() |>
    arrange(time) |>
    transmute(date = str_sub(time, 1, 10), action)
  person <- PREFILED_MEMBERS |> keep(\(m) m$id == bill$sponsorId) |> pluck(1)
  sponsors <- tibble(sponsor_name = str_c(person$lastName, ", ", person$firstName), sponsor_type = "sponsor", sponsor_chamber = str_sub(type, 1, 1))
  status <- str_remove(last(history$action), "^(House|Senate): ")
  write_output(c(ids, list(title = bill$draft$shortTitle, description = bill$draft$shortTitle, status = status,
                           state_url = as.character(glue("https://bills.legmt.gov/#/laws/bill/3/{bill$draft$draftNumber}?open_tab=sum")), votes_covered = "none")), "bill_metadata", uuid)
  write_output(c(ids, list(history = history)), "bill_history", uuid)
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)
  log |> mutate(status, sponsors = nrow(sponsors), actions = nrow(history), votes = 0L, member_votes = 0L, note = "filed early for the 2027 session, which had not met")
}

# Run ---------------------------------------------------------------------
records <- map(SESSIONS$session, fetch_session) |> list_flatten()
MEMBERS <- map(SESSIONS$session, fetch_members) |> list_rbind()
SHEETS <- SESSIONS |>
  select(session, ordinal) |>
  expand_grid(chamber = c("House", "Senate")) |>
  pmap(fetch_sheet_index) |>
  list_rbind() |>
  distinct(session, chamber, sheet, .keep_all = TRUE)
PREFILED <- read_api(glue("{API}/bills/v1/bills/search?includeCounts=false&limit=9999&offset=0"), path(CACHE_PATH, "api", "bills_2027.json"), list(sessionIds = list(3)))$content
PREFILED_MEMBERS <- read_api(glue("{API}/legislators/v1/legislators/search?limit=9999&offset=0"), path(CACHE_PATH, "api", "members_2027.json"), list(sessionIds = list(3)))$content
message(length(records), " bills and ", nrow(SHEETS), " vote sheets in the archive")

bills <- read_csv(path(OUTPUT_PATH, "MT_bills_to_process.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
results <- pmap(bills, \(uuid, year, title, sponsor, text_file, text_start, ...) {
  tryCatch(
    if (year == "2026") scrape_prefiled(uuid, text_file) else scrape_bill(uuid, year, title, sponsor, text_file),
    error = \(e) {
      message("  failed: ", conditionMessage(e))
      tibble(uuid, found = NA, note = conditionMessage(e))
    }
  )
}) |>
  list_rbind()
write_csv(results, path(OUTPUT_PATH, "MT_scrape_log.csv"), na = "")
message(sum(results$same_bill %in% TRUE), " of ", nrow(results), " bills scraped")
