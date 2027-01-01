##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape WY bills (metadata, history, sponsors, votes), 2001-2009
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Source: the bill digests at wyoleg.gov, one page per bill with its sponsors, every action and every roll call by name.
# Pages are cached in WY/intermediate/html, so a rerun only fetches what is missing.
# Usage (from the repo root): Rscript --no-init-file WY/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

CACHE_PATH <- "WY/intermediate/html"
OUTPUT_PATH <- "WY/output"
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(CACHE_PATH)

# Functions ---------------------------------------------------------------
fetch <- function(url, file) {
  missing <- path(str_c(file, ".404"))
  if (file_exists(missing)) return(NA_character_)
  if (!file_exists(file)) {
    response <- request(url) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 0.95) |>
      req_timeout(60) |>
      req_retry(max_tries = 4, retry_on_failure = TRUE) |>
      req_error(is_error = \(r) resp_status(r) >= 400 && resp_status(r) != 404) |>
      req_perform()
    if (resp_status(response) == 404) {
      file_create(missing)
      return(NA_character_)
    }
    temp <- str_c(file, ".part")
    writeBin(resp_body_raw(response), temp)
    file_move(temp, file)
  }
  file
}

# One string per paragraph; the pages are Word exports in Windows encoding
read_lines_html <- function(file) {
  page <- read_html(file, encoding = "windows-1252")
  walk(html_elements(page, "br"), \(x) xml2::xml_text(x) <- "\n")
  page |>
    html_elements("p, h1, h2, h3, h4, h5, h6") |>
    html_text() |>
    str_replace_all("[\\s\u00a0]+", " ") |>
    str_squish() |>
    discard(\(x) x == "")
}

# "Anderson, J., Case and Zwonitzer, Dn." -> surnames, keeping the initials that tell two members apart
split_names <- function(x) {
  parts <- x |>
    str_remove_all("(Representative|Senator)(\\(s\\)|s)?") |>
    str_replace_all(" and ", ", ") |>
    str_split_1(",") |>
    str_squish() |>
    str_remove("\\.+$") |>
    discard(\(p) p == "")
  initial <- str_detect(parts, "^[A-Z][a-z]?$")
  names <- str_c(parts, if_else(lead(initial, default = FALSE), str_c(", ", lead(parts)), ""))
  names[!initial] |> str_replace("Zwonitzer, Dn", "Zwonitzer, Dan") |> str_replace("Zwonitzer, Dv", "Zwonitzer, Dave")
}

LISTS <- c(Ayes = "Yea", Nays = "Nay", Excused = "Excused", Absent = "Absent", Conflicts = "NV")
TALLY <- "Ayes\\s*(\\d+)\\s*Nays\\s*(\\d+)\\s*Excused\\s*(\\d+)\\s*Absent\\s*(\\d+)\\s*Conflicts?\\s*(\\d+)"

parse_roll_call <- function(text) {
  tally <- as.integer(str_match(text, TALLY)[, -1])
  lists <- text |>
    str_remove(str_c(TALLY, ".*")) |>
    str_replace_all("\\bNa ys\\b", "Nays") |>
    str_replace_all("\\bAy es\\b", "Ayes") |>
    str_match_all("(Ayes|Nays|Excused|Absent|Conflicts?)\\s*:\\s*(.*?)(?=(?:Ayes|Nays|Excused|Absent|Conflicts?)\\s*:|$)") |>
    pluck(1)
  roll_call <- map(seq_len(nrow(lists)), \(i) {
    tibble(name = split_names(lists[i, 3]), response = LISTS[[if (str_detect(lists[i, 2], "Conflict")) "Conflicts" else lists[i, 2]]])
  }) |>
    list_rbind()
  counts <- if (nrow(roll_call) == 0) rep(0L, 5) else map_int(unname(LISTS), \(r) sum(roll_call$response == r))
  list(
    yeas = tally[1], nays = tally[2], other = sum(tally[3:5]),
    roll_call = if (nrow(roll_call) == 0) tibble(name = character(), response = character()) else roll_call,
    matches = all(counts == tally),
    voter = case_when(str_detect(text, "Representative") & !str_detect(text, "Senator") ~ "H", str_detect(text, "Senator") & !str_detect(text, "Representative") ~ "S")
  )
}

parse_digest <- function(file) {
  lines <- read_lines_html(file)
  first <- which(str_detect(lines, "^\\d{1,2}/\\d{1,2}/\\d{2,4}"))[1]
  head <- str_c(lines[seq_len(first - 1)], collapse = " ") |> str_squish()
  body <- lines[first:length(lines)]
  dated <- str_match(body, "^(\\d{1,2}/\\d{1,2}/\\d{2,4})\\s*(.*)$")
  rows <- tibble(line = body, date = mdy(dated[, 2], quiet = TRUE), action = dated[, 3]) |>
    mutate(step = cumsum(!is.na(date)))
  actions <- rows |>
    summarise(
      date = first(date),
      text = first(action),
      rest = list(line[-1]),
      .by = step
    ) |>
    mutate(
      chapter = map_chr(rest, \(r) str_c(str_subset(r, "^Chapter No"), collapse = " ")),
      chamber = str_match(text, "^([HS])(?:\\d{2})?\\b")[, 2],
      action = str_squish(str_c(str_remove(text, "^[HS] (?=\\S)"), " ", chapter))
    )
  votes <- pmap(actions, \(date, rest, action, chamber, ...) {
    all <- str_c(rest, collapse = "\n")
    calls <- str_locate_all(all, regex("ROLL\\s+CALL", ignore_case = TRUE))[[1]]
    if (nrow(calls) == 0) return(NULL)
    map(seq_len(nrow(calls)), \(i) {
      end <- if (i < nrow(calls)) calls[i + 1, 1] - 1 else nchar(all)
      before <- str_sub(all, if (i > 1) calls[i - 1, 2] + 1 else 1, calls[i, 1] - 1)
      amendment <- str_extract_all(before, "[HS][BFJ]\\d{4}[A-Z0-9]{3,}(?:\\.\\d+)?/[A-Z]+")[[1]] |> last()
      vote <- parse_roll_call(str_squish(str_sub(all, calls[i, 2] + 1, end)))
      tibble(date, chamber, voter = vote$voter, description = str_c(action, if (is.na(amendment)) "" else str_c(" ", amendment)),
             yeas = vote$yeas, nays = vote$nays, other = vote$other, roll_call = list(vote$roll_call), matches = vote$matches)
    }) |>
      list_rbind()
  }) |>
    list_rbind()
  parts <- str_match(head, "([HS])\\.?\\s?([BFJ])\\.?\\s?(?:R\\.?)?\\s*No\\.?\\s*(\\d+)\\s*(.*?)\\s*Sponsored By\\s*:\\s*(.*?)\\s*((?:AN ACT|A JOINT RESOLUTION|A BILL)\\b.*)$")
  list(
    id = str_c(parts[, 2], parts[, 3], parts[, 4]), title = str_remove(parts[, 5], "\\.$"), sponsors = parts[, 6], description = parts[, 7],
    actions = actions, votes = votes
  )
}

parse_sponsors <- function(x) {
  if (is.na(x) || x == "") return(tibble(sponsor_name = character(), sponsor_type = character()))
  if (str_detect(x, regex("committee|council", ignore_case = TRUE))) return(tibble(sponsor_name = x, sponsor_type = "committee"))
  # sponsor_chamber: a House bill often has Senate cosponsors
  x |>
    str_split_1("(?=(?:Representative|Senator)\\(s\\))") |>
    map(\(group) tibble(sponsor_name = split_names(group), sponsor_chamber = if (str_detect(group, "Senator")) "S" else "H")) |>
    list_rbind() |>
    filter(!sponsor_name %in% c("", "and")) |>
    mutate(sponsor_type = if_else(row_number() == 1, "sponsor", "cosponsor"), .after = sponsor_name)
}

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

stems <- function(x) str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{4,}")[[1]] |> str_sub(1, 5) |> unique()
overlap <- function(a, b) if (length(stems(b)) < 3) NA_real_ else length(intersect(stems(a), stems(b))) / min(length(stems(a)), length(stems(b)))

scrape_bill <- function(uuid, year, term, title, sponsor, text_start) {
  message(uuid)
  chamber <- str_sub(uuid, 7, 7)
  number <- str_pad(str_extract(uuid, "\\d+$"), 4, pad = "0")
  type <- case_when(str_detect(coalesce(text_start, ""), "JOINT RESOLUTION NO") ~ "J", chamber == "H" ~ "B", .default = "F")
  url <- glue("https://www.wyoleg.gov/{year}/Digest/{chamber}{type}{number}.htm")
  file <- fetch(url, path(CACHE_PATH, uuid, ext = "html"))
  if (is.na(file)) return(tibble(uuid, found = FALSE))
  page <- parse_digest(file)
  # the same act by its title clause, our text, or the sponsor
  match_title <- overlap(str_c(page$title, " ", page$description), title)
  match_text <- overlap(page$description, str_sub(text_start, 1, 1000))
  same_sponsor <- !is.na(sponsor) & str_detect(str_to_lower(page$sponsors), fixed(str_extract(coalesce(sponsor, "-"), "^[^,]+")))
  same <- max(match_title, match_text, na.rm = TRUE) >= .5
  if (!is.finite(max(match_title, match_text, na.rm = TRUE))) same <- if (same_sponsor) TRUE else NA
  log <- tibble(uuid, found = TRUE, same_bill = same, page_title = page$title, match_title, match_text, same_sponsor)
  if (!same %in% TRUE) return(mutate(log, note = "page could not be matched to our title, sponsor or text"))

  actions <- page$actions
  all_text <- str_c(actions$action, collapse = " | ")
  vetoed <- str_detect(all_text, regex("governor vetoed", ignore_case = TRUE)) & !str_detect(all_text, regex("overr", ignore_case = TRUE))
  status <- case_when(vetoed ~ "Vetoed", str_detect(all_text, "Chapter No") ~ "Enacted", .default = last(actions$action))
  ids <- list(uuid = uuid, state = "WY", session = str_c(year, if (as.integer(year) %% 2 == 0) " Budget Session" else " General Session"), state_bill_id = page$id)
  sponsors <- parse_sponsors(page$sponsors)
  write_output(c(ids, list(title = page$title, description = page$description, status = status, state_url = as.character(url), votes_covered = "member")), "bill_metadata", uuid)
  write_output(c(ids, list(history = actions |> transmute(date = as.character(date), action = str_c(case_when(chamber == "H" ~ "House: ", chamber == "S" ~ "Senate: ", .default = ""), action)))), "bill_history", uuid)
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)

  votes <- page$votes
  if (NROW(votes) > 0) {
    bad <- votes |> filter(is.na(yeas) | (!is.na(chamber) & !is.na(voter) & chamber != voter))
    if (nrow(bad) > 0) message("  dropped, no tally or chamber unclear: ", str_c(bad$description, collapse = "; "))
    votes <- votes |>
      filter(!is.na(yeas), is.na(chamber) | is.na(voter) | chamber == voter) |>
      mutate(chamber = coalesce(voter, chamber), name = str_c(uuid, "_", format(date, "%Y%m%d"), "_", row_number()))
    pwalk(votes, \(date, chamber, description, yeas, nays, other, roll_call, matches, name, ...) {
      if (!matches) message("  names do not match the tally: ", name, " ", yeas, "-", nays)
      write_output(c(ids, list(chamber = chamber, date = as.character(date), description = description, yeas = yeas, nays = nays, other = other,
                               roll_call = if (matches) roll_call else list())), "votes", name)
    })
  }
  stale <- setdiff(path_file(dir_ls(path(OUTPUT_PATH, "votes"), regexp = glue("{uuid}_"))), str_c(votes$name, ".json"))
  if (length(stale) > 0) message("  vote files no longer produced: ", str_c(stale, collapse = ", "))
  matched <- as.logical(votes$matches)
  log |> mutate(status, sponsors = nrow(sponsors), actions = nrow(actions), votes = length(matched), member_votes = sum(matched), note = NA_character_)
}

# Bills to scrape ---------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "WY_bills_to_process.csv"), show_col_types = FALSE, col_types = cols(.default = "c")) |>
  select(uuid, year, term, title, sponsor, text_start)
results <- pmap(bills, \(uuid, ...) {
  tryCatch(scrape_bill(uuid, ...), error = \(e) {
    message("  failed: ", conditionMessage(e))
    tibble(uuid, found = NA, note = conditionMessage(e))
  })
}) |>
  list_rbind()
write_csv(results, path(OUTPUT_PATH, "WY_scrape_log.csv"), na = "")
message(sum(results$same_bill %in% TRUE), " of ", nrow(results), " bills scraped")
