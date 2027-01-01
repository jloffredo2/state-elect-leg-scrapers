##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape NY bills (metadata, history, sponsors, votes), 2001-2010 and 2026
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Bill pages at nyassembly.gov give sponsors, both chambers' history and Assembly roll calls.
# Senate roll calls come from the Senate's Open Legislation API, which has bills from 2009 on. Before that, the counts
# announced on the floor are read from the API's transcripts.
# The API steps need a key in ~/.Renviron (NYAPI) and is skipped without one. The key is never written or printed.
# Usage (from the repo root): Rscript --no-init-file NY/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

# BILL_FOLDER=NY/output_missing runs the bill list in that folder and writes there
OUTPUT_PATH <- Sys.getenv("BILL_FOLDER", "NY/output")
PAGE_CACHE <- "NY/intermediate/html"
API_CACHE <- "NY/intermediate/api"
TRANSCRIPT_CACHE <- "NY/intermediate/transcripts"
API_START <- 2009
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(c(PAGE_CACHE, API_CACHE, TRANSCRIPT_CACHE))

# Downloads ---------------------------------------------------------------
fetch_page <- function(session, bill_num) {
  file <- path(PAGE_CACHE, glue("{session}_{bill_num}.html"))
  if (!file_exists(file)) {
    page <- request(glue("https://nyassembly.gov/leg/?default_fld=&leg_video=&bn={bill_num}&term={session}&Summary=Y&Actions=Y&Floor%26nbspVotes=Y")) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 1) |>
      req_retry(max_tries = 4) |>
      req_perform() |>
      resp_body_string()
    if (!str_detect(page, "jump_to_Actions") || !str_detect(page, "</html>")) stop("incomplete page")
    write_file(page, file)
  }
  read_html(file)
}

# Errors are replaced, since the original message can contain the request URL and so the key
call_api <- function(segments, ...) {
  body <- tryCatch(
    request("https://legislation.nysenate.gov/api/3") |>
      req_url_path_append(str_c(segments, collapse = "/")) |>
      req_url_query(..., key = Sys.getenv("NYAPI")) |>
      req_throttle(rate = 1) |>
      req_retry(max_tries = 4) |>
      req_perform() |>
      resp_body_string(),
    error = \(e) NULL
  )
  if (is.null(body) || !isTRUE(fromJSON(body, simplifyVector = FALSE)$success)) stop("Senate API request failed")
  body
}

fetch_senate <- function(session, number) {
  file <- path(API_CACHE, glue("{session}_{number}.json"))
  if (!file_exists(file)) {
    if (!nzchar(Sys.getenv("NYAPI"))) return(NULL)
    write_file(call_api(c("bills", session, number), view = "no_fulltext"), file)
  }
  read_json(file)$result
}

fetch_transcript <- function(day) {
  file <- path(TRANSCRIPT_CACHE, glue("{day}.txt.gz"))
  if (!file_exists(file)) {
    if (!nzchar(Sys.getenv("NYAPI"))) return(NULL)
    sittings <- fromJSON(call_api(c("transcripts", year(day)), limit = 1000))$result$items$dateTime |> str_subset(str_c("^", day))
    text <- map_chr(sittings, \(sitting) fromJSON(call_api(c("transcripts", sitting)))$result$text)
    if (length(text) == 0) return(NULL)
    write_lines(text, file)
  }
  # page numbers, and from 2005 the line numbers and the transcriber's footer
  lines <- read_lines(file)
  lines[!str_detect(lines, "^\\s*\\d+\\s*$|Candyco Transcription|\\(518\\) 371-8910")] |>
    str_remove("^\\s{0,10}\\d{1,2}\\s{3,}") |> str_c(collapse = " ") |> str_squish()
}

# Assembly page -----------------------------------------------------------
clean <- function(x) str_squish(str_replace_all(x, "\u00a0", " "))

section_rows <- function(page, id) {
  page |>
    html_elements(xpath = glue("//h3[@id='jump_to_{id}']/following-sibling::table[1]//tr")) |>
    map(\(row) clean(html_text(html_elements(row, "td"))))
}

EXECUTIVE <- regex("governor|^signed|^vetoed|memo\\.|secretary of state|attorney-general", ignore_case = TRUE)
# After "substituted by", the page goes on with the other bill's history under an "AMEND=" line. Our bill's own
# history resumes where the dates jump back, or at once if the first date is after the substitution.
parse_actions <- function(page) {
  rows <- section_rows(page, "Actions") |> map(\(cells) cells[cells != ""]) |> keep(\(cells) length(cells) > 0)
  own <- TRUE
  first <- FALSE
  last_date <- NA_Date_
  out <- list()
  for (cells in rows) {
    day <- mdy(cells[1], quiet = TRUE)
    if (is.na(day)) {
      if (str_detect(cells[1], "AMEND=")) {
        first <- own
        own <- FALSE
      }
      next
    }
    if (!own && isTRUE(if (first) day > last_date else day < last_date)) own <- TRUE
    first <- FALSE
    last_date <- day
    if (own) out <- append(out, list(tibble(date = day, action = str_c(cells[-1], collapse = " "))))
  }
  # Assembly actions are printed in lower case and Senate actions in capitals
  out <- list_rbind(out)
  if (nrow(out) == 0) return(out)
  out |> mutate(chamber = case_when(str_detect(action, EXECUTIVE) ~ NA, str_detect(action, "[a-z]{3}") ~ "House", .default = "Senate"))
}

# The API keeps each bill's own actions apart, which the page cannot when two bills replace each other
senate_actions <- function(result) {
  map(result$actions$items, \(a) tibble(date = ymd(a$date), action = str_squish(a$text), chamber = if_else(a$chamber == "ASSEMBLY", "House", "Senate"), order = a$sequenceNo)) |>
    list_rbind() |>
    arrange(order) |>
    mutate(chamber = if_else(str_detect(action, EXECUTIVE), NA, chamber), order = NULL)
}

format_name <- function(x, session) {
  speaker <- if (session < 2015) "SILVER" else "HEASTIE"
  x |>
    clean() |>
    str_remove("\\s*\\(MS\\)") |>
    str_replace("^Mr\\. Speaker$", speaker) |>
    str_to_upper() |>
    str_replace("^(.{3,}) ([A-Z]{1,2})$", "\\1, \\2")
}

parse_sponsors <- function(rows, session) {
  field <- \(label) keep(rows, \(r) length(r) > 1 && r[1] == label) |> map_chr(2) |> str_c(collapse = ", ")
  prime <- str_remove(field("SPONSOR"), "\\s*\\(MS\\)$")
  # bills introduced by a committee name the member who asked for it in parentheses
  committee <- str_extract(prime, regex("^(rules|budget)\\b", ignore_case = TRUE))
  member <- if (is.na(committee)) prime else str_match(prime, "\\((.+)\\)")[, 2]
  others <- str_split_1(str_c(field("COSPNSR"), field("MLTSPNSR"), sep = ","), ",")
  bind_rows(
    tibble(sponsor_name = member, sponsor_type = "sponsor"),
    tibble(sponsor_name = committee, sponsor_type = "committee"),
    tibble(sponsor_name = others, sponsor_type = "cosponsor")
  ) |>
    mutate(sponsor_name = format_name(sponsor_name, session)) |>
    filter(!is.na(sponsor_name), sponsor_name != "") |>
    distinct(sponsor_name, .keep_all = TRUE)
}

ASSEMBLY_CODES <- c(Yes = "Yea", No = "Nay", ER = "Excused", EL = "Excused", AB = "Absent", NV = "NV")
parse_assembly_votes <- function(page, actions, session) {
  # one container holds every vote: a captioned table, then one block per member
  parts <- html_elements(page, xpath = "//div[contains(@class, 'floor-vote-container')]//*[self::caption or @class='vote' or @class='name']")
  kind <- coalesce(html_attr(parts, "class"), "caption")
  map(split(seq_along(parts), cumsum(kind == "caption")), \(i) {
    caption <- clean(html_text(parts[i[1]]))
    tally <- str_match(caption, "YEA/NAY: (\\d+)/(\\d+)")
    day <- mdy(str_extract(caption, "\\d+/\\d+/\\d+"))
    codes <- clean(html_text(parts[i[kind[i] == "vote"]])) |> str_remove("\\s*\u2021") |> str_replace("^$", "NV")
    names <- clean(html_text(parts[i[kind[i] == "name"]])) |> str_remove("\\s*\u2021")
    if (length(codes) != length(names) || !all(codes %in% names(ASSEMBLY_CODES))) stop("unknown vote code: ", str_c(setdiff(codes, names(ASSEMBLY_CODES)), collapse = ", "))
    roll_call <- tibble(name = format_name(names, session), response = unname(ASSEMBLY_CODES[codes]))
    action <- actions |> filter(date == day, chamber == "House", str_detect(action, regex("passed|lost|defeated", ignore_case = TRUE))) |> pull(action) |> first()
    tibble(chamber = "H", date = day, description = str_c("Assembly floor vote", if (is.na(action)) "" else str_c(": ", action)),
           yeas = as.integer(tally[, 2]), nays = as.integer(tally[, 3]), roll_call = list(roll_call))
  }) |>
    list_rbind()
}

# Senate API --------------------------------------------------------------
SENATE_CODES <- c(AYE = "Yea", AYEWR = "Yea", NAY = "Nay", EXC = "Excused", ABS = "Absent", ABD = "NV")
# the short name is the surname, with an initial where two members share it
senate_name <- function(member) {
  surname <- str_remove(member$shortName, " [A-Z]{1,2}$")
  first <- str_to_upper(str_extract(member$fullName %||% "", "^\\S+"))
  if (is.na(first)) member$shortName else str_c(surname, ", ", first)
}

# A roll call is kept when the bill's Senate history has an action that day
parse_senate_votes <- function(result, actions) {
  map(result$votes$items, \(vote) {
    day <- ymd(vote$voteDate)
    roll_call <- imap(vote$memberVotes$items, \(group, code) {
      if (!code %in% names(SENATE_CODES)) stop("unknown vote code: ", code)
      tibble(name = map_chr(group$items, senate_name), response = SENATE_CODES[[code]], district = map_int(group$items, \(m) m$districtCode %||% NA_integer_))
    }) |>
      list_rbind()
    same_day <- actions |> filter(date == day, chamber == "Senate") |> pull(action)
    floor <- vote$voteType == "FLOOR"
    main <- str_subset(same_day, "PASSED|LOST|ADOPTED|DEFEATED")
    tibble(
      chamber = "S", date = day,
      description = if (floor) str_c("Senate floor vote", if (length(main) > 0) str_c(": ", main[1]) else "") else str_c("Committee vote, Senate ", vote$committee$name),
      yeas = sum(roll_call$response == "Yea"), nays = sum(roll_call$response == "Nay"), roll_call = list(roll_call),
      confirmed = if (floor) length(main) > 0 else length(same_day) > 0
    )
  }) |>
    list_rbind()
}

# Senate floor transcripts ------------------------------------------------
# The Secretary reads a bill by calendar and print number; an announced count goes to the bill last read, unless it
# was laid aside. A count is used only when "the bill is passed" follows it directly.
clean_names <- function(x) {
  x |>
    str_remove(regex("\\s*(Those )?(Senators? )?(Absent|excused).*$", ignore_case = TRUE)) |>
    str_replace_all("\\. Also,?|,? and also,?", ", and") |>
    str_remove_all("\\bSenators? ") |>
    str_remove("[. ]+$")
}

read_floor_counts <- function(text) {
  find <- function(pattern, event) {
    hits <- str_locate_all(text, regex(pattern, ignore_case = TRUE))[[1]]
    tibble(event, start = hits[, 1], words = str_sub(text, hits[, 1], hits[, 2]))
  }
  events <- bind_rows(
    find("Calendar Number \\d+, (?:(?!Calendar Number|laid aside|lay it aside).){0,160}?(Senate|Assembly) (Bill )?Print,? (Number )?\\d+[A-Z]?", "read"),
    find("Calendar Number \\d+, (by|substituted)", "read_short"),
    find("(recorded|voting) in the negative on Calendar Number \\d+( are| is|:)", "negatives"),
    find("PRESIDENT[^:]{0,20}: [^.:]{0,80}\\baside\\b", "aside"),
    find("Ayes,? \\d+(?:(?!Ayes|Calendar Number).){0,600}?The bill is passed", "passed")
  ) |>
    arrange(start, event)
  calendar <- house <- print <- NA_character_
  out <- list(tibble(calendar = character(), house = character(), print = character(), yeas = integer(), nays = integer(), named_nays = character(), at = integer()))
  for (i in seq_len(nrow(events))) {
    words <- events$words[i]
    number <- str_extract(words, "(?<=Number )\\d+")
    if (events$event[i] == "read") {
      calendar <- number
      parts <- str_match(words, regex("(Senate|Assembly) (?:Bill )?Print,? (?:Number )?(\\d+[A-Z]?)$", ignore_case = TRUE))
      house <- str_to_upper(str_sub(parts[, 2], 1, 1))
      print <- parts[, 3]
    } else if (events$event[i] == "read_short" && !identical(number, calendar)) {
      calendar <- number
      house <- print <- NA_character_
    } else if (events$event[i] == "aside") {
      calendar <- house <- print <- NA_character_
    } else if (events$event[i] == "negatives") {
      # a later announcement can revise the count of a bill read earlier
      earlier <- keep(out, \(x) identical(x$calendar, number))
      if (!identical(number, calendar) && length(earlier) > 0) {
        calendar <- number
        house <- last(earlier)$house
        print <- last(earlier)$print
      }
    } else if (events$event[i] == "passed") {
      before <- str_sub(text, max(1, events$start[i] - 700), events$start[i] - 1)
      listed <- str_match(before, regex(".*in the negative on Calendar Number \\d+(?: are| is|:) (.{3,600}?)\\s*$", ignore_case = TRUE))[, 2]
      after <- str_match(words, regex("(?:\\d\\.?|,) ((?:Senators?) [^0-9]{3,200}?) (?:voting|recorded) in the negative", ignore_case = TRUE))[, 2]
      out <- append(out, list(tibble(
        calendar, house, print, yeas = as.integer(str_extract(words, "\\d+")), nays = as.integer(coalesce(str_match(words, regex("Nays?,? (\\d+)", ignore_case = TRUE))[, 2], "0")),
        named_nays = clean_names(coalesce(listed, after)), at = events$start[i]
      )))
    }
  }
  list_rbind(out)
}

# Senators may ask to be recorded as no after the count is announced; the announced count is kept and this is noted
late_changes <- function(text, calendar, at) {
  str_detect(str_sub(text, at, -1), regex(glue("in the negative on Calendar (Numbers? )?([^.]{{0,80}}\\b)?{calendar}\\b"), ignore_case = TRUE))
}

sittings_read <- new.env()
read_sitting <- function(day) {
  key <- as.character(day)
  if (is.null(sittings_read[[key]])) {
    text <- fetch_transcript(day)
    sittings_read[[key]] <- list(text = text, counts = if (!is.null(text)) read_floor_counts(text))
  }
  sittings_read[[key]]
}

parse_transcript_vote <- function(bill, day, calendar) {
  sitting <- read_sitting(day)
  text <- sitting$text
  if (is.null(text)) return(NULL)
  counts <- sitting$counts |> filter(house == str_sub(bill$number, 1, 1), str_remove(print, "[A-Z]$") == str_sub(bill$number, 2))
  vote <- counts |> slice_tail(n = 1)
  named <- length(str_split_1(coalesce(vote$named_nays[1], ""), ",? and |, "))
  if (nrow(vote) > 0 && named != vote$nays) vote$named_nays <- NA_character_
  if (nrow(vote) == 0 || vote$calendar != calendar || vote$yeas <= vote$nays || vote$yeas + vote$nays > 62) return(NULL)
  tibble(
    chamber = "S", date = day, yeas = vote$yeas, nays = vote$nays, roll_call = list(tibble(name = character(), response = character())),
    description = str_c("Senate floor vote: PASSED SENATE", if (is.na(vote$named_nays)) "" else str_c(" (no votes named: ", vote$named_nays, ")")),
    named_nays = vote$named_nays, announced = nrow(counts), late = late_changes(text, calendar, vote$at)
  )
}

# One bill ----------------------------------------------------------------
squash <- function(x) str_remove_all(str_to_lower(x), "[^a-z]")

# The sponsor must be in our text or record with the print number or introduction date; a bill sponsored only by
# a committee needs the number, session and date
check_bill <- function(bill, sponsors, actions) {
  known <- squash(str_c(bill$text_start, " ", bill$sponsor))
  surname <- sponsors |> filter(sponsor_type != "cosponsor") |> pull(sponsor_name) |> str_remove(",.*")
  introduced <- mdy(str_extract(bill$text_start, "(January|February|March|April|May|June|July|August|September|October|November|December) \\d{1,2}, \\d{4}"), quiet = TRUE)
  c(
    session = str_detect(bill$text_start, str_c(bill$session, "-", bill$session + 1)),
    sponsor = length(surname) > 0 && any(str_detect(known, fixed(squash(surname)))),
    number = str_detect(str_sub(bill$text_start, 1, 60), str_c("\\b", str_remove(bill$number, "^[A-Z]"), "\\b")),
    introduced = !is.na(introduced) && nrow(actions) > 0 && abs(as.integer(introduced - min(actions$date))) <= 7
  )
}

write_output <- function(x, folder, name) {
  file <- path(OUTPUT_PATH, folder, name, ext = "json")
  write_json(x, path(file, ext = "part"), auto_unbox = TRUE, pretty = TRUE, na = "null")
  file_move(path(file, ext = "part"), file)
}

scrape_bill <- function(bill) {
  page <- fetch_page(bill$session, bill$bill_num)
  rows <- section_rows(page, "Summary")
  actions <- parse_actions(page)
  if (nrow(actions) == 0) return(tibble(uuid = bill$uuid, found = FALSE, note = "the Assembly site has no such bill"))
  sponsors <- parse_sponsors(rows, bill$session)
  summary <- rows |> keep(\(r) length(r) == 1 && r != "") |> map_chr(1) |> last()
  if (is.na(summary)) summary <- NULL

  senate <- if (bill$session >= API_START) fetch_senate(bill$session, bill$number)
  if (!is.null(senate)) actions <- senate_actions(senate)
  title <- senate$title %||% summary
  checks <- check_bill(bill, sponsors, actions)
  note <- if (is.na(bill$twin)) character() else str_c("same bill as ", bill$twin)
  # with no text held, the title was read by hand
  same_bill <- bill$text_start == "" || (checks[["sponsor"]] && (checks[["introduced"]] || (checks[["number"]] && checks[["session"]]))) || all(checks[c("session", "number", "introduced")])
  log <- tibble(uuid = bill$uuid, found = TRUE, same_bill = if (same_bill) TRUE else NA, page_title = title %||% NA_character_)
  if (!same_bill) {
    note <- c(note, str_c("not confirmed as our bill: ", str_c(names(checks), checks, sep = " ", collapse = ", ")))
    return(log |> mutate(note = str_c(note, collapse = "; ")))
  }

  votes <- parse_assembly_votes(page, actions, bill$session)
  if (!is.null(senate)) {
    senate_votes <- parse_senate_votes(senate, actions)
    if (nrow(senate_votes) > 0) {
      dropped <- senate_votes |> filter(!confirmed)
      if (nrow(dropped) > 0) note <- c(note, str_c("Senate vote not in the bill's history, left out: ", str_c(dropped$date, " ", dropped$description, collapse = ", ")))
      votes <- bind_rows(votes, senate_votes |> filter(confirmed) |> select(-confirmed))
    }
  }

  # passages the history shows but no roll call does; before 2009 the Senate's are looked up in the transcripts
  passages <- actions |> filter(str_detect(action, regex("^(re)?passed (assembly|senate)", ignore_case = TRUE))) |> mutate(side = if_else(chamber == "House", "H", "S"))
  for (day in passages |> filter(side == "S", bill$session < API_START) |> pull(date) |> unique() |> as.character()) {
    calendar <- actions |> filter(chamber == "Senate", date <= day, str_detect(action, "CAL\\.\\s?\\d")) |> pull(action) |> last() |> str_extract("(?<=CAL\\.)\\s?\\d+")
    vote <- parse_transcript_vote(bill, as.Date(day), calendar)
    if (is.null(vote)) next
    if (vote$late) note <- c(note, str_c("a senator asked to be recorded as no after the count on ", day))
    if (vote$announced > 1) note <- c(note, str_c("count announced ", vote$announced, " times on ", day, ", last one used"))
    votes <- bind_rows(votes, vote |> select(-announced, -late))
  }
  hidden <- if (nrow(votes) > 0) passages |> anti_join(votes, by = c("side" = "chamber", "date")) else passages
  if (nrow(hidden) > 0) note <- c(note, str_c("no roll call in the source for: ", str_c(hidden$date, " ", hidden$action, collapse = ", ")))
  motions <- actions |> filter(str_detect(action, regex("\\blost\\b|defeated", ignore_case = TRUE)))
  if (nrow(motions) > 0) note <- c(note, str_c("no count recorded for: ", str_c(motions$date, " ", motions$action, collapse = ", ")))
  # a bill with any unseen passage vote is not covered, though its other votes are kept
  tally_only <- nrow(votes) > 0 && any(map_int(votes$roll_call, nrow) == 0)
  votes_covered <- if (nrow(hidden) > 0) "none" else if (tally_only) "tally" else "member"

  status <- actions |> filter(str_detect(action, regex("^signed chap|^vetoed|^became law|^approved chap|^chap", ignore_case = TRUE))) |> pull(action) |> last()
  status <- case_when(
    is.na(status) ~ last(actions$action),
    str_detect(status, regex("^vetoed", ignore_case = TRUE)) ~ str_c("Vetoed: ", status),
    .default = str_c("Enacted: ", status)
  )

  ids <- list(uuid = bill$uuid, state = "NY", session = str_c(bill$session, "-", bill$session + 1), state_bill_id = bill$number)
  write_output(c(ids, list(title = title %||% "", description = summary %||% title %||% "", status = status,
                           state_url = str_c("https://nyassembly.gov/leg/?bn=", bill$bill_num, "&term=", bill$session), votes_covered = votes_covered)), "bill_metadata", bill$uuid)
  write_output(c(ids, list(history = actions |> transmute(date = as.character(date), action = if_else(is.na(chamber), action, str_c(chamber, ": ", action))))), "bill_history", bill$uuid)
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", bill$uuid)

  file_names <- character()
  member_votes <- 0
  if (nrow(votes) > 0) {
    votes <- votes |> arrange(date) |> mutate(file = str_c(bill$uuid, "_", format(date, "%Y%m%d"), "_", row_number()))
    file_names <- votes$file
    for (i in seq_len(nrow(votes))) {
      vote <- votes[i, ]
      roll_call <- vote$roll_call[[1]]
      agrees <- sum(roll_call$response == "Yea") == vote$yeas && sum(roll_call$response == "Nay") == vote$nays && !anyDuplicated(roll_call$name)
      counted <- nrow(roll_call) == 0
      member_votes <- member_votes + (agrees && !counted)
      other <- sum(!roll_call$response %in% c("Yea", "Nay"))
      if (!agrees && !counted) {
        note <- c(note, str_c("member list does not match the tally on ", vote$date))
        roll_call <- tibble(name = character(), response = character())
      }
      write_output(c(ids, list(chamber = vote$chamber, date = as.character(vote$date), description = vote$description, yeas = vote$yeas, nays = vote$nays,
                               other = other, roll_call = roll_call), if (!is.na(vote[["named_nays"]] %||% NA)) list(named_nays = vote$named_nays)), "votes", vote$file)
    }
  }
  stale <- setdiff(path_ext_remove(path_file(dir_ls(path(OUTPUT_PATH, "votes"), regexp = str_c("/", bill$uuid, "_")))), file_names)
  if (length(stale) > 0) message("vote files no longer produced: ", str_c(stale, collapse = ", "))
  counts <- tibble(status = status, sponsors = nrow(sponsors), actions = nrow(actions), votes = nrow(votes), member_votes = member_votes, note = str_c(note, collapse = "; "))
  bind_cols(log, counts)
}

# Bills to scrape ---------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "NY_bills_to_process.csv"), show_col_types = FALSE, col_types = cols(.default = "c", year = "i")) |>
  mutate(session = year - (year %% 2 == 0), number = str_replace(bill_num, "^([A-Z])0+", "\\1"), across(c(sponsor, text_start), \(x) replace_na(x, ""))) |>
  mutate(twin = if (n() > 1) map_chr(uuid, \(u) str_c(setdiff(uuid, u), collapse = ", ")) else NA_character_, .by = c(session, number))
if (!nzchar(Sys.getenv("NYAPI"))) message("NYAPI is not set: Senate votes come only from the cache")

results <- map(seq_len(nrow(bills)), \(i) {
  tryCatch(scrape_bill(bills[i, ]), error = \(e) {
    message(bills$uuid[i], " failed: ", str_remove_all(conditionMessage(e), "key=[^&\\s]+"))
    tibble(uuid = bills$uuid[i], found = NA, note = "failed")
  })
}) |>
  list_rbind() |>
  select(uuid, found, same_bill, page_title, status, sponsors, actions, votes, member_votes, note)
write_csv(results, path(OUTPUT_PATH, "NY_scrape_log.csv"))
message(sum(results$same_bill %in% TRUE), " of ", nrow(results), " bills confirmed and written")
