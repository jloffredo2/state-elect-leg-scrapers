##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape AL bills (metadata, history, sponsors, votes), 2001-2009 and one 2023 bill
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Bills come from AL/output/AL_bills_to_process.csv (exported from election-roll-call).
# Pages are cached in AL/intermediate/html, so a rerun only fetches what is missing.
# Usage (from the repo root): Rscript --no-init-file AL/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(jsonlite)
library(glue)
library(fs)

SITE <- "https://alaleg.gov/legislation/"
CACHE_PATH <- "AL/intermediate/html"
OUTPUT_PATH <- "AL/output"
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(CACHE_PATH)

# Functions ---------------------------------------------------------------
# The pages carry their data as JSON inside script chunks
page_payload <- function(html) {
  chunks <- str_match_all(html, 'self\\.__next_f\\.push\\(\\[1,("(?:[^"\\\\]|\\\\.)*")\\]\\)')[[1]][, 2]
  str_c(map_chr(chunks, \(x) fromJSON(str_c("[", x, "]"))), collapse = "")
}

# The value of the first "data" key that starts with `start`
json_data <- function(payload, start) {
  at <- str_locate(payload, fixed(str_c('"data":', start)))[1, "start"]
  if (is.na(at)) return(NULL)
  text <- str_sub(payload, at + 7)
  masked <- str_replace_all(text, '"(?:[^"\\\\]|\\\\.)*"', \(s) strrep(" ", nchar(s)))
  chars <- str_split_1(masked, "")
  depth <- cumsum(chars %in% c("{", "[")) - cumsum(chars %in% c("}", "]"))
  fromJSON(str_sub(text, 1, which(depth == 0)[1]), simplifyVector = FALSE)
}

# Status 200 pages are cached only when they hold the data asked for; 404 is remembered in a .missing file
fetch_page <- function(address, name, marker) {
  file <- path(CACHE_PATH, name, ext = "html")
  missing <- path(CACHE_PATH, name, ext = "missing")
  if (file_exists(missing)) return(NULL)
  if (!file_exists(file)) {
    response <- request(str_c(SITE, address)) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 1) |>
      req_timeout(60) |>
      req_retry(max_tries = 4, is_transient = \(r) resp_status(r) %in% c(429, 500, 502, 503, 504)) |>
      req_error(is_error = \(r) !resp_status(r) %in% c(200, 404)) |>
      req_perform()
    if (resp_status(response) == 404) {
      file_create(missing)
      return(NULL)
    }
    html <- resp_body_string(response)
    if (!str_detect(page_payload(html), fixed(marker))) stop("page without data: ", address)
    write_file(html, file)
  }
  page_payload(read_file(file))
}

# "Coleman (L)" becomes "Coleman, L"
clean_name <- function(x) str_squish(x) |> str_replace("^(.*\\S)\\s*\\(([^)]*)\\)$", "\\1, \\2")
or_na <- function(x) if (is.null(x)) NA else x

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

content_words <- function(x) {
  str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{4,}")[[1]] |> unique() |> str_sub(1, 5) |> unique()
}

# Member list of one roll call, NULL when the page fails or its counts differ from the bill page's tally
member_votes <- function(bill, session, body, number, yeas, nays) {
  payload <- tryCatch(
    fetch_page(glue("{bill}-{session}/{body}-R{number}"), glue("{session}_{bill}_{body}_R{number}"), "Roll_Vote_Table"),
    error = \(e) NULL
  )
  if (is.null(payload)) return(NULL)
  rows <- json_data(payload, '[{"vote"')
  roll <- tibble(
    name = clean_name(map_chr(rows, \(r) r$member$lastNameFirstInitial %||% NA_character_)),
    vote = map_chr(rows, \(r) r$vote %||% NA_character_)
  ) |>
    filter(!str_detect(name, regex("vacant|^,?$", ignore_case = TRUE)) | vote %in% c("Y", "N"))
  if (anyNA(roll) || sum(roll$vote == "Y") != yeas || sum(roll$vote == "N") != nays) return(NULL)
  roll
}

scrape_bill <- function(uuid, bill, session, sponsor, text_start, text_file) {
  message(uuid)
  payload <- fetch_page(glue("{bill}-{session}"), glue("{session}_{bill}"), '"data":{"currentStatus"')
  if (is.null(payload)) return(tibble(uuid, found = FALSE))
  data <- json_data(payload, '{"currentStatus"')
  if (data$instrumentNbr != bill || data$sessionAbbreviation != session) stop("page is for another bill")

  # Same bill: our sponsor is the page's, or our text has the title's words
  page_sponsor <- data$sponsor$lastName %||% ""
  our_text <- if (!is.na(text_file) && file_exists(text_file)) read_file(text_file) else text_start
  title_words <- content_words(data$shortTitle)
  title_share <- mean(title_words %in% content_words(our_text))
  surname <- str_to_lower(str_remove(page_sponsor, "\\s*\\(.*"))
  sponsor_same <- surname != "" && str_detect(str_to_lower(str_c(coalesce(sponsor, ""), " ", str_sub(text_start, 1, 250))), fixed(surname))
  same_bill <- if (sponsor_same || title_share >= .6) TRUE else NA
  checked <- tibble(uuid, found = TRUE, same_bill, page_title = or_na(data$shortTitle), sponsor_same, title_share = round(title_share, 2))
  if (is.na(same_bill)) return(checked |> mutate(note = "sponsor and title do not confirm the bill"))

  ids <- list(uuid = uuid, state = "AL", session = data$session$name, state_bill_id = bill)
  # Newest first on the page
  events <- map(data$history, \(h) tibble(
    date = or_na(h$calendarDate) |> as.character(), body = or_na(h$body) |> as.character(), action = str_squish(h$matter %||% ""),
    number = as.integer(or_na(h$rollCallNbr)), yeas = as.integer(or_na(h$voteSummary$yeas)), nays = as.integer(or_na(h$voteSummary$nays))
  )) |>
    list_rbind()
  birs <- map(data$birs, \(h) tibble(
    date = or_na(h$calendarDate) |> as.character(), body = or_na(h$body) |> as.character(),
    action = str_c("Budget Isolation Resolution: ", str_squish(h$matter %||% "")), bir_number = as.integer(or_na(h$rollCallNbr))
  )) |>
    list_rbind()
  events <- bind_rows(tibble(number = integer(), bir_number = integer(), yeas = integer(), nays = integer()), events, birs) |>
    slice(n():1) |>
    arrange(date)

  status <- case_when(
    str_detect(data$currentStatus %||% "", "^(Enacted|Vetoed)") ~ data$currentStatus %||% "",
    .default = last(events$action[!is.na(events$date)])
  )
  votes <- events |>
    filter(!is.na(number), !is.na(yeas), !is.na(nays), !is.na(date)) |>
    distinct(body, number, .keep_all = TRUE)
  rolls <- pmap(votes |> select(body, number, yeas, nays), \(body, number, yeas, nays) member_votes(bill, session, body, number, yeas, nays))
  bir_votes <- sum(!is.na(events$bir_number))
  no_tally <- sum(!is.na(events$number) & is.na(events$yeas))
  covered <- if (nrow(votes) == 0 && bir_votes + no_tally > 0) "none" else if (nrow(votes) > 0 && every(rolls, is.null)) "tally" else "member"

  write_output(
    c(ids, list(title = data$shortTitle, description = data$shortTitle, status = status, state_url = str_c(SITE, bill, "-", session), votes_covered = covered)),
    "bill_metadata", uuid
  )
  write_output(c(ids, list(history = events |> transmute(date, action = if_else(is.na(body), action, str_c(body, ": ", action))))), "bill_history", uuid)
  first <- str_squish(str_remove(data$sponsor$fullName %||% "", fixed(page_sponsor)))
  lead <- if (first == "" || str_detect(page_sponsor, "\\(") || str_detect(first, ",")) page_sponsor else str_c(page_sponsor, ", ", first)
  people <- bind_rows(
    tibble(sponsor_name = lead, sponsor_type = "sponsor"),
    tibble(sponsor_name = map_chr(data$cosponsors, \(x) x$lastNameFirstInitial %||% ""), sponsor_type = "cosponsor")
  ) |>
    filter(sponsor_name != "") |>
    mutate(sponsor_name = clean_name(sponsor_name)) |>
    distinct(sponsor_name, .keep_all = TRUE)
  write_output(c(ids, list(sponsors = people)), "sponsors", uuid)

  iwalk(rolls, \(roll, i) {
    vote <- votes[i, ]
    write_output(
      c(ids, list(
        chamber = if_else(vote$body == "House", "H", "S"), date = vote$date, description = vote$action, yeas = vote$yeas, nays = vote$nays,
        other = if (is.null(roll)) NA else sum(!roll$vote %in% c("Y", "N")),
        roll_call = if (is.null(roll)) list() else roll |> transmute(name, response = case_when(vote == "Y" ~ "Yea", vote == "N" ~ "Nay", .default = "NV"))
      )),
      "votes", str_c(uuid, "_", str_remove_all(vote$date, "-"), "_", i)
    )
  })
  note <- c(
    if (bir_votes > 0) str_c(bir_votes, " budget isolation vote(s) without a published tally"),
    if (no_tally > 0) str_c(no_tally, " roll call(s) without a tally"),
    if (some(rolls, is.null)) str_c(sum(map_lgl(rolls, is.null)), " roll call(s) without a usable member list")
  )
  checked |> mutate(status, sponsors = nrow(people), actions = nrow(events), votes = nrow(votes), member_votes = sum(!map_lgl(rolls, is.null)),
    note = if (is.null(note)) NA_character_ else str_c(note, collapse = "; "))
}

# Bills to scrape ---------------------------------------------------------
# The to-do list's text and sponsor for AL2003H3 are the regular session's income tax bill. The record (felon voting, enacted) is
# HB3 of the second special session, Act 2003-415.
EXCEPTIONS <- tribble(
  ~uuid, ~new_session, ~new_sponsor, ~new_note,
  "AL2003H3", "2003SS", "kennedy, yvonne", "second special session; the to-do list's text and sponsor are another bill's"
)

# Our text file's name gives the session, e.g. 2001RS
bills <- read_csv(path(OUTPUT_PATH, "AL_bills_to_process.csv"), show_col_types = FALSE, col_types = cols(.default = "c")) |>
  mutate(
    session = coalesce(str_extract(path_file(text_file), "^\\d{4}[0-9A-Z]{2}(?=_)"), str_c(year, "RS")),
    bill = str_c(str_sub(bill_num, 1, 1), "B", as.integer(str_extract(bill_num, "\\d+")))
  ) |>
  left_join(EXCEPTIONS, by = "uuid") |>
  mutate(
    session = coalesce(new_session, session),
    sponsor = coalesce(new_sponsor, sponsor),
    text_start = if_else(is.na(new_session), text_start, ""),
    text_file = if_else(is.na(new_session), text_file, NA)
  )

results <- pmap(bills |> select(uuid, bill, session, sponsor, text_start, text_file), \(...) {
  tryCatch(scrape_bill(...), error = \(e) {
    message("  failed: ", conditionMessage(e))
    tibble(uuid = list(...)$uuid, found = NA, note = conditionMessage(e))
  })
}) |>
  list_rbind() |>
  left_join(EXCEPTIONS |> select(uuid, new_note), by = "uuid") |>
  unite("note", new_note, note, sep = "; ", na.rm = TRUE) |>
  mutate(note = na_if(note, ""))
write_csv(results, path(OUTPUT_PATH, "AL_scrape_log.csv"), na = "")
message(sum(results$found %in% TRUE), " of ", nrow(results), " bills scraped")
