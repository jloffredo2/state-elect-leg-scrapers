##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape MN bills (metadata, history, sponsors, votes), 2001-2008
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Covers the years SLES and LegiScan lack. Bills come from the legacy NCSL list. MN numbers run across a two-year
# legislature, so a bill listed in both years is scraped once, under its first listing's UUID.
# Pages are cached in MN/intermediate/html, so a rerun only fetches what is missing.
# Usage (from the repo root): Rscript --no-init-file MN/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

TRACKER <- "https://raw.githubusercontent.com/jloffredo2/state-elect-law-db/refs/heads/main/output/ncsl_2001_2010_sleg.csv"
CACHE_PATH <- "MN/intermediate/html"
OUTPUT_PATH <- "MN/output"
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(CACHE_PATH)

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
  read_html(file)
}

# The page numbers and text links sit in an "action_item" column; only the vote tally there is kept
parse_actions <- function(page, chamber) {
  rows <- page |> html_elements(glue("#separated-tab-pane div.{chamber} table.actions tr"))
  map(rows, \(row) {
    cells <- html_elements(row, "td")
    if (length(cells) < 2) return(NULL)
    items <- html_text2(html_elements(cells[[2]], "div.action_item")) |> str_c(collapse = " ")
    text <- html_text2(html_elements(cells[[2]], "div.col:not(.action_item)")) |> str_c(collapse = " ") |> str_squish()
    if (text == "") text <- str_squish(html_text2(cells[[2]]))
    tally <- str_match(str_c(text, " ", items), "vote:\\s*(\\d+)\\s*-\\s*(\\d+)")
    tibble(
      chamber = chamber,
      date = mdy(str_squish(html_text2(cells[[1]])), quiet = TRUE),
      action = str_squish(str_remove(text, "vote:\\s*\\d+\\s*-\\s*\\d+")),
      yeas = as.integer(tally[, 2]),
      nays = as.integer(tally[, 3])
    )
  }) |>
    list_rbind()
}

parse_authors <- function(page) {
  # the first list is the bill's own chamber; "House Authors" on a Senate file (or the reverse) are the companion's
  page |>
    html_element("div.author") |>
    html_elements("li") |>
    html_text2() |>
    str_remove(";\\s*$") |>
    str_squish() |>
    discard(\(x) x == "")
}

# House member votes: one panel per roll call
parse_house_votes <- function(page) {
  panels <- html_elements(page, "div.collapsible-panel")
  map(panels, \(panel) {
    head <- panel |> html_elements("table") |> pluck(1) |> html_elements("tbody td") |> html_text2()
    sides <- html_elements(panel, "div.panel-content table")
    side_names <- \(i) if (length(sides) < i) character() else {
      sides[[i]] |> html_elements("td") |> html_text2() |> str_squish() |> discard(\(x) x == "")
    }
    content <- html_text2(html_element(panel, "div.panel-content"))
    has_yea <- str_detect(content, "voted in the affirmative were")
    has_nay <- str_detect(content, "voted in the negative were")
    yea <- if (has_yea) side_names(1) else character()
    nay <- if (has_nay) side_names(if (has_yea) 2 else 1) else character()
    tibble(
      date = mdy(head[7]),
      description = str_squish(str_c(str_replace_all(head[2], "\\n", " "), " ", head[3])),
      yeas = as.integer(head[4]),
      nays = as.integer(head[5]),
      roll_call = list(tibble(name = c(yea, nay), response = rep(c("Yea", "Nay"), c(length(yea), length(nay)))))
    )
  }) |>
    list_rbind()
}

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

scrape_bill <- function(uuid, year, chamber, number) {
  message(uuid)
  body <- if (chamber == "H") "House" else "Senate"
  file_number <- str_c(chamber, "F", str_pad(number, 4, pad = "0"))
  url <- glue("https://www.revisor.mn.gov/bills/bill.php?b={body}&f={file_number}&ssn=0&y={year}")
  page <- fetch_page(url, uuid)
  heading <- page |> html_element("h1.card-title") |> html_text2()
  if (is.na(heading) || str_remove_all(heading, "\\s") != str_c(chamber, "F", number)) {
    message("  no bill page: ", url)
    return(tibble(uuid, found = FALSE))
  }
  session <- page |> html_element("div.card-header p") |> html_text2() |> str_extract("[0-9]+(st|nd|rd|th) Legislature.*")
  ids <- list(uuid = uuid, state = "MN", session = session, state_bill_id = str_c(chamber, "F", number))
  title <- page |> html_element(xpath = "//h2[normalize-space()='Description']/following-sibling::p[1]") |> html_text2()

  actions <- bind_rows(parse_actions(page, "house"), parse_actions(page, "senate")) |> arrange(date)
  all_text <- str_c(actions$action, collapse = " | ")
  status <- case_when(
    str_detect(all_text, regex("veto", ignore_case = TRUE)) & !str_detect(all_text, regex("overrid|notwithstanding", ignore_case = TRUE)) ~ "Vetoed",
    str_detect(all_text, regex("governor.{0,12}(action )?approval|chapter number|secretary of state,? (filed|ch)", ignore_case = TRUE)) ~ "Enacted",
    .default = last(actions$action)
  )
  write_output(c(ids, list(title = title, description = title, status = status, state_url = as.character(url), votes_covered = "tally")), "bill_metadata", uuid)
  write_output(
    c(ids, list(history = actions |> transmute(date = as.character(date), action = str_c(str_to_title(chamber), ": ", action)))),
    "bill_history", uuid
  )

  authors <- parse_authors(page)
  write_output(
    c(ids, list(sponsors = tibble(sponsor_name = authors, sponsor_type = if_else(seq_along(authors) == 1, "sponsor", "cosponsor")))),
    "sponsors", uuid
  )

  # Tallies on the bill page; a chamber's table also repeats the other chamber's concurrence vote
  tallies <- actions |>
    filter(!is.na(yeas), !(chamber == "house" & str_detect(action, "^Senate")), !(chamber == "senate" & str_detect(action, "^House")))
  votes_link <- page |> html_elements("a") |> html_attr("href") |> str_subset("/votes/Details") |> first()
  house_votes <- if (is.na(votes_link)) tibble() else parse_house_votes(fetch_page(votes_link, str_c(uuid, "_votes")))
  votes <- tallies |> transmute(chamber = if_else(chamber == "house", "H", "S"), date, description = action, yeas, nays)
  if (nrow(house_votes) > 0) {
    votes <- bind_rows(
      house_votes |> mutate(chamber = "H"),
      votes |> anti_join(house_votes |> mutate(chamber = "H"), by = c("chamber", "date", "yeas", "nays"))
    )
  }
  old_files <- dir_ls(path(OUTPUT_PATH, "votes"), regexp = glue("{uuid}_"))
  votes <- votes |> mutate(vote_name = str_c(uuid, "_", format(date, "%Y%m%d"), "_", row_number()))
  pwalk(votes, \(chamber, date, description, yeas, nays, vote_name, roll_call = NULL) {
    write_output(
      c(ids, list(chamber = chamber, date = as.character(date), description = description, yeas = yeas, nays = nays, other = 0,
                  roll_call = roll_call %||% tibble(name = character(), response = character()))),
      "votes", vote_name
    )
  })
  stale <- setdiff(path_file(old_files), str_c(votes$vote_name, ".json"))
  if (length(stale) > 0) message("  vote files no longer produced: ", str_c(stale, collapse = ", "))
  tibble(uuid, found = TRUE, title, status, authors = length(authors), actions = nrow(actions), votes = nrow(votes),
         member_votes = nrow(house_votes))
}

# Bills to scrape ---------------------------------------------------------
bills <- read_csv(TRACKER, show_col_types = FALSE) |>
  filter(str_detect(UUID, "^MN200[1-8][HS][0-9]+$")) |>
  distinct(uuid = UUID) |>
  mutate(
    year = as.integer(str_sub(uuid, 3, 6)),
    chamber = str_sub(uuid, 7, 7),
    number = as.integer(str_sub(uuid, 8)),
    legislature = year - (year %% 2 == 0)
  ) |>
  arrange(legislature, chamber, number, year) |>
  slice_head(n = 1, by = c(legislature, chamber, number)) |>
  select(-legislature)
write_csv(bills, path(OUTPUT_PATH, "MN_bills_to_process.csv"))

results <- pmap(bills, \(uuid, year, chamber, number) {
  tryCatch(scrape_bill(uuid, year, chamber, number), error = \(e) {
    message("  failed: ", conditionMessage(e))
    tibble(uuid, found = NA)
  })
}) |>
  list_rbind()
write_csv(results, path(OUTPUT_PATH, "MN_scrape_log.csv"))
message(sum(results$found %in% TRUE), " of ", nrow(results), " bills scraped")
