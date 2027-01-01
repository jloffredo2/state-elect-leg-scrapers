##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape ID bills (metadata, history, sponsors, votes), 2001-2009
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Each bill page on legislature.idaho.gov holds the full history with every floor roll call by name.
# Pages are cached in ID/intermediate/html, so a rerun only fetches what is missing.
# Usage (from the repo root): Rscript --no-init-file ID/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

CACHE_PATH <- "ID/intermediate/html"
# BILL_FOLDER=ID/output_missing runs the bill list in that folder and writes there
OUTPUT_PATH <- Sys.getenv("BILL_FOLDER", "ID/output")
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(CACHE_PATH)

# Shared surnames are printed with the district; initials from the legislature's member lists
SAME_NAME <- tribble(
  ~name, ~district, ~initial, ~from, ~to,
  "FIELD", 13, "D", 2001, 2002,
  "FIELD", 18, "D", 2003, 2006,
  "FIELD", 20, "F", 2001, 2002,
  "FIELD", 23, "F", 2003, 2006,
  "SHEPHERD", 2, "M", 2003, 2010,
  "SHEPHERD", 8, "P", 2005, 2010,
  "SMITH", 23, "L", 2002, 2002,
  "SMITH", 33, "E", 2002, 2002,
  "SMITH", 24, "L", 2003, 2010,
  "SMITH", 30, "E", 2003, 2010,
  "WOOD", 27, "F", 2007, 2010,
  "WOOD", 35, "J", 2003, 2010
)

# Functions ---------------------------------------------------------------
fetch_page <- function(url, name) {
  file <- path(CACHE_PATH, name, ext = "html")
  if (!file_exists(file)) {
    page <- request(url) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 1) |>
      req_retry(max_tries = 4) |>
      req_perform() |>
      resp_body_string()
    write_file(page, file)
  }
  read_file(file)
}

page_lines <- function(html) {
  html |>
    str_remove_all("(?s)<(script|style)[^>]*>.*?</\\1>") |>
    str_replace_all("<[^>]*>", " ") |>
    str_replace_all(c("&nbsp;|&#160;|\u00a0" = " ", "&#8211;|&ndash;|\u2013" = "--", "&#8217;|&#039;|\u2019" = "'", "&amp;|&#038;" = "&", "&quot;|&#822[01];" = "\"", "&#167;" = "\u00a7")) |>
    str_split_1("\n") |>
    str_squish() |>
    discard(\(x) x == "")
}

# The status block: from the bill number and "by ..." down to the bill text or the page footer
status_block <- function(lines) {
  start <- str_which(lines, "^(H|S|HJM|SJM|HJR|SJR)\\d+[A-Za-z, ]*\\.{3,} ?by ")
  if (length(start) == 0) {
    start <- str_which(lines, "^(H|S|HJM|SJM|HJR|SJR)\\d+[A-Za-z, ]*$")
    start <- start[str_detect(lead(lines)[start], "^by ")]
  }
  if (length(start) == 0) return(NULL)
  block <- lines[start[1]:length(lines)]
  end <- str_which(block, "^Bill Text$|^Who's My Legislator")
  block[seq_len(if (length(end) > 0) end[1] - 1 else length(block))]
}

# "Smith(30)" carries a district. "Smylie(Luker)" is a substitute voting in a member's seat (member first; in the 2009
# Senate the substitute is first): written as SUBSTITUTE FOR the member, so the vote is never credited to the member
parse_names <- function(text, year) {
  text <- str_squish(text)
  if (is.na(text) || text %in% c("", "None") || str_detect(text, "seat vacant")) return(tibble(name = character(), district = character()))
  tibble(raw = str_squish(str_split_1(text, ","))) |>
    filter(raw != "") |>
    mutate(
      district = str_match(raw, "\\((\\d+)\\)")[, 2] |> as.integer(),
      name = str_to_upper(str_squish(str_remove(raw, "\\s*\\(\\d+\\)"))),
      name = if_else(name == "MR. SPEAKER", if_else(year <= 2006, "NEWCOMB", "DENNEY"), name),
      member = if_else(name %in% c("WELKER(MORTIMER)", "HERZFELD(BOCK)", "SAGNESS(MALEPEAI)", "THORSON(STENNETT)"), str_extract(name, "(?<=\\().*(?=\\))"), str_remove(name, "\\(.*")),
      name = if_else(str_detect(name, "\\("), str_c("SUBSTITUTE FOR ", str_squish(member)), name)
    ) |>
    left_join(filter(SAME_NAME, year >= from, year <= to) |> select(name, district, initial), by = c("name", "district")) |>
    transmute(name = if_else(is.na(initial), name, str_c(name, ", ", initial)), district = as.character(district))
}

NAME_LISTS <- regex("AYES\\s*--\\s*(.*?)\\s*NAYS\\s*--\\s*(.*?)\\s*(?:Absent and excused\\s*--\\s*(.*?)\\s*)?(?=Floor Spon|Title apvd|To |Rpt |Ret'd|Held |Filed |Motion |Rls |Ref'd |Sp signed|Pres signed|$)", dotall = TRUE)
DATED <- "^\\d\\d/\\d\\d\\b(?!/)"
TALLY <- "(\\d+)-(\\d+)-(\\d+)|Ayes (\\d+) Nays (\\d+) Abs/Excd (\\d+)"

parse_events <- function(block, year) {
  first <- str_which(block, DATED)[1]
  days <- tibble(line = block[first:length(block)]) |>
    mutate(day = str_extract(line, DATED), line = str_squish(str_remove(line, DATED))) |>
    fill(day)
  # from 2009 each line is one action; before that the lines of a day are wrapped text
  text <- days |>
    mutate(entry = if (year >= 2009) cumsum(!str_detect(line, "^\\d\\d/\\d\\d/")) else 1L) |>
    summarise(text = str_squish(str_c(line, collapse = " ")), .by = c(day, entry)) |>
    select(-entry)
  pmap(text, \(day, text) {
    date <- ymd(str_c(year, "/", day))
    lists <- str_match_all(text, NAME_LISTS)[[1]]
    parts <- str_split_1(text, NAME_LISTS)
    map(seq_along(parts), \(i) {
      tallies <- str_match_all(parts[i], TALLY)[[1]]
      tibble(date, action = str_squish(parts[i]), tallies = list(tallies),
             lists = list(if (i <= nrow(lists)) lists[i, 2:4] else NULL))
    }) |>
      list_rbind()
  }) |>
    list_rbind() |>
    filter(action != "")
}

# The chamber acting: each "intro" line names it, and a bill "to House" or "to Senate" has left the other one
add_chamber <- function(events, own) {
  current <- own
  chambers <- character(nrow(events))
  for (i in seq_len(nrow(events))) {
    a <- events$action[i]
    if (str_detect(a, "(?i)^House (intro|concurred|refused)|^(Received|Returned) from the Senate")) current <- "H"
    if (str_detect(a, "(?i)^Senate (intro|concurred|refused)|^(Received|Returned) from the House")) current <- "S"
    chambers[i] <- current
    if (str_detect(a, "to Senate\\b")) current <- "S"
    if (str_detect(a, "to House\\b")) current <- "H"
  }
  mutate(events, chamber = chambers)
}

build_votes <- function(events, year) {
  votes <- pmap(events, \(date, action, tallies, lists, chamber) {
    if (nrow(tallies) == 0) return(NULL)
    map(seq_len(nrow(tallies)), \(i) {
      counts <- as.integer(if (is.na(tallies[i, 2])) tallies[i, 5:7] else tallies[i, 2:4])
      # the names follow the last tally of the entry
      members <- NULL
      if (i == nrow(tallies) && !is.null(lists)) {
        sides <- map(lists, \(x) parse_names(x, year))
        members <- bind_rows(mutate(sides[[1]], response = "Yea"), mutate(sides[[2]], response = "Nay"), mutate(sides[[3]], response = "Excused"))
        ok <- nrow(sides[[1]]) == counts[1] && nrow(sides[[2]]) == counts[2] && nrow(sides[[3]]) == counts[3] && !any(duplicated(members[c("name", "district")]))
        if (!ok) {
          message("  names do not match the tally on ", date)
          members <- NULL
        }
      }
      described <- str_match(action, str_c("([^.]*?)(?:", TALLY, ")"))[1]
      tibble(chamber, date, description = if (nrow(tallies) == 1) described else str_squish(str_extract(action, str_c("[^,;]*", fixed_tally(tallies[i, 1])))),
             yeas = counts[1], nays = counts[2], other = counts[3], roll_call = list(members))
    }) |>
      list_rbind()
  }) |>
    list_rbind()
  # a tally that fills neither the chamber's seats nor its seats less vacancies belongs to something else
  if (nrow(votes) == 0) return(votes)
  seats <- if_else(votes$chamber == "H", 70L, 35L)
  total <- votes$yeas + votes$nays + votes$other
  if (any(total > seats | total < seats - 2)) message("  dropped, not a full chamber: ", str_c(votes$description[total > seats | total < seats - 2], collapse = "; "))
  filter(votes, total <= seats, total >= seats - 2)
}
fixed_tally <- function(x) str_replace_all(x, "([/-])", "\\\\\\1")

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

scrape_bill <- function(uuid, year, title, text_start) {
  message(uuid)
  year <- as.integer(year)
  parts <- str_match(uuid, "^ID\\d{4}([HS])(JM|JR|CR)?0*(\\d+)$")
  prefix <- str_c(parts[2], coalesce(parts[3], ""))
  number <- str_c(prefix, str_pad(parts[4], if (is.na(parts[3])) 4 else 3, pad = "0"))
  url <- glue("https://legislature.idaho.gov/sessioninfo/{year}/legislation/{number}/")
  lines <- page_lines(fetch_page(url, uuid))
  block <- status_block(lines)
  if (is.null(block) || !str_starts(block[1], number)) return(tibble(uuid, found = FALSE, note = "no status block on the page"))

  # the heading may break before its dash; some pages have none
  heading <- str_match(str_c(lines, collapse = "\n"), "(?:HOUSE|SENATE) [A-Z ]*NO\\. \\d+\\s*-- ([^\n]+)")[, 2]
  first_date <- str_which(block, DATED)[1]
  top <- str_squish(str_c(block[seq_len(first_date - 1)], collapse = " ")) |> str_remove("^\\S+?\\.{3,} ?|^\\S+ (?=by )")
  by <- str_match(block[str_detect(block, "by [A-Z]")][1], "by (.*)$")[, 2] |> str_squish()
  description <- str_squish(str_remove(top, fixed(str_c("by ", by))))

  # our text and the page must name the same chamber, number and session; a title we hold must match too
  same_words <- \(a, b) length(intersect(str_extract_all(str_to_lower(a), "[a-z]{4,}")[[1]], str_extract_all(str_to_lower(b), "[a-z]{4,}")[[1]]))
  kind <- c(H = "HOUSE BILL", S = "SENATE BILL", HJM = "HOUSE JOINT MEMORIAL")[prefix]
  text_named <- str_detect(coalesce(text_start, ""), regex(str_c(year, ".*", kind, " NO\\. ", parts[4], "\\b"), dotall = TRUE))
  same_bill <- text_named | (!is.na(title) && same_words(title, str_c(coalesce(heading, ""), " ", description)) > 0)
  if (!same_bill) return(tibble(uuid, found = TRUE, same_bill = NA, page_title = coalesce(heading, description), note = "neither our text nor our title confirms the page"))

  events <- parse_events(block, year) |> add_chamber(parts[2])
  votes <- build_votes(events, year)
  all_text <- str_c(events$action, collapse = " | ")
  vetoed <- str_detect(all_text, regex("veto", ignore_case = TRUE)) && !str_detect(all_text, regex("overrid", ignore_case = TRUE))
  last_action <- events$action |> str_remove("Floor Sponsors? ?-+ ?.*?(?= Title apvd| Filed |$)") |> str_squish() |> discard(\(x) x == "") |> last()
  status <- case_when(
    vetoed ~ "Vetoed",
    str_detect(all_text, regex("Governor signed|signed by governor|Session Law Chapter|without signature|to Secretary of State", ignore_case = TRUE)) ~ "Enacted",
    .default = last_action
  )
  ids <- list(uuid = uuid, state = "ID", session = glue("{year} Regular Session"), state_bill_id = number)
  write_output(c(ids, list(title = coalesce(heading, description), description = description, status = status, state_url = as.character(url), votes_covered = "member")), "bill_metadata", uuid)
  history <- events |> transmute(date = as.character(date), action = str_c(if_else(chamber == "H", "House: ", "Senate: "), action))
  write_output(c(ids, list(history = history)), "bill_history", uuid)

  # Bills are introduced by committees; the member who carried it in its own chamber is the floor sponsor
  floor <- events |> filter(chamber == parts[2]) |> pull(action) |> str_match("Floor Sponsors? ?-+ ?(.*?)(?= Title apvd| To | Filed |$)") |> _[, 2] |> discard(is.na)
  floor <- str_split(floor, " & |, ") |> unlist() |> str_squish() |> unique()
  carriers <- if (length(floor) > 0) parse_names(str_c(floor, collapse = ", "), year)$name else character()
  sponsors <- bind_rows(
    tibble(sponsor_name = str_c(str_remove(by, " COMMITTEE$"), " COMMITTEE"), sponsor_type = "committee"),
    tibble(sponsor_name = carriers, sponsor_type = "sponsor")
  )
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)

  # a name sitting next to a district keeps it; the field is left out where none is printed
  if (nrow(votes) > 0) {
    votes <- votes |> mutate(vote_name = str_c(uuid, "_", format(date, "%Y%m%d"), "_", row_number()))
    pwalk(votes, \(chamber, date, description, yeas, nays, other, roll_call, vote_name) {
      members <- roll_call %||% tibble(name = character(), response = character())
      if ("district" %in% names(members)) members <- select(members, name, response, district)
      write_json(c(ids, list(chamber = chamber, date = as.character(date), description = description, yeas = yeas, nays = nays, other = other, roll_call = members)),
                 path(OUTPUT_PATH, "votes", vote_name, ext = "json"), auto_unbox = TRUE, pretty = TRUE)
    })
  }
  stale <- setdiff(path_file(dir_ls(path(OUTPUT_PATH, "votes"), regexp = glue("{uuid}_"))), str_c(votes$vote_name, ".json"))
  if (length(stale) > 0) message("  vote files no longer produced: ", str_c(stale, collapse = ", "))
  member_votes <- if (nrow(votes) > 0) sum(map_lgl(votes$roll_call, \(x) NROW(x) > 0)) else 0L
  tibble(uuid, found = TRUE, same_bill = TRUE, page_title = coalesce(heading, description), status, sponsors = nrow(sponsors), actions = nrow(events), votes = nrow(votes), member_votes, note = NA_character_)
}

# Bills to scrape ---------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "ID_bills_to_process.csv"), col_types = cols(.default = "c"))
results <- bills |>
  select(uuid, year, title, text_start) |>
  pmap(\(uuid, year, title, text_start) {
    tryCatch(scrape_bill(uuid, year, title, text_start), error = \(e) {
      message("  failed: ", conditionMessage(e))
      tibble(uuid, found = NA, note = conditionMessage(e))
    })
  }) |>
  list_rbind() |>
  select(any_of(c("uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note")))
write_csv(results, path(OUTPUT_PATH, "ID_scrape_log.csv"))
message(sum(results$found %in% TRUE), " of ", nrow(results), " bills scraped")
