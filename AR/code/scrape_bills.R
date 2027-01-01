##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape AR bills (metadata, history, sponsors, votes), 2001-2009
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Bill and roll-call pages come from arkleg.state.ar.us. Pages are cached in AR/intermediate, so a rerun only fetches
# what is missing. Usage (from the repo root): Rscript --no-init-file AR/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

SITE <- "https://www.arkleg.state.ar.us"
CACHE_PATH <- "AR/intermediate"
# BILL_FOLDER=AR/output_missing runs the bill list in that folder and writes there
OUTPUT_PATH <- Sys.getenv("BILL_FOLDER", "AR/output")
RESPONSES <- c(Yeas = "Yea", Nays = "Nay", `Non Voting` = "NV", Present = "NV", Excused = "Excused")
# The site links a February 2007 motion to roll call 1570 (the bill's own number), a vote taken a month later
WRONG_LINKS <- "id=HB1570&rcs=1570&chamber=House&ddBienniumSession=2007"
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(path(CACHE_PATH, c("bills", "votes")))

# Functions ---------------------------------------------------------------
fetch_page <- function(url, name, must_have) {
  file <- path(CACHE_PATH, name, ext = "html")
  if (!file_exists(file)) {
    page <- request(url) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 1) |>
      req_timeout(60) |>
      req_retry(max_tries = 4, retry_on_failure = TRUE, backoff = \(i) 20 * i) |>
      req_perform() |>
      resp_body_string()
    if (!str_detect(page, fixed(must_have))) stop("unexpected page: ", url)
    write_file(page, file)
  }
  read_html(file)
}

cell_text <- function(nodes) nodes |> html_text2() |> str_squish()

# "J. Taylor" -> "TAYLOR, J"; the site prints a given name or initial only where surnames repeat
surname_first <- function(name) {
  name <- str_squish(str_remove_all(name, "^(Representative|Senator|Rep\\.|Sen\\.)\\s+"))
  str_replace(name, "^((?:[A-Z]\\.\\s*)+|[A-Z][a-z]+\\s+)(?=[A-Z])(.+)$", "\\2, \\1") |>
    str_remove("\\.?\\s*$") |>
    str_to_upper()
}

# The presiding officer is printed by title, but the link carries the name
member_name <- function(link) {
  printed <- cell_text(link)
  linked <- html_attr(link, "href") |> str_match("member=([^&]*)") |> (\(x) x[, 2])() |> str_replace_all("\\+", " ") |> map_chr(URLdecode) |> str_replace_all("\\+", " ")
  surname_first(if_else(str_detect(printed, "^(Mr|Madam|Mrs|Ms)\\.? "), linked, printed))
}

parse_details <- function(page) {
  rows <- html_elements(page, xpath = "//div[contains(@class,'tableRow')][.//div[contains(@class,'col-md-4')]][.//div[contains(@class,'col-md-8')]]")
  tibble(
    field = map_chr(rows, \(r) cell_text(html_element(r, "div.col-md-4"))) |> str_remove(":$"),
    value = map_chr(rows, \(r) cell_text(html_element(r, "div.col-md-8"))),
    links = map(rows, \(r) cell_text(html_elements(r, "div.col-md-8 a[href*='member='], div.col-md-8 a[href*='ommittee']")))
  )
}

parse_history <- function(page) {
  grid <- html_element(page, xpath = "//h3[normalize-space()='Bill Status History']/following::div[@role='grid'][1]")
  rows <- html_elements(grid, "div.tableRow, div.tableRowAlt")
  map(rows, \(row) {
    cells <- html_elements(row, "div[role='gridcell']")
    tibble(
      chamber = cell_text(cells[[1]]),
      date = mdy_hms(cell_text(cells[[2]]), quiet = TRUE) |> as_date(),
      action = cell_text(cells[[3]]),
      vote_url = html_attr(html_element(cells[[4]], "a[href*='rcs=']"), "href")
    )
  }) |>
    list_rbind() |>
    mutate(listed = as.integer(html_attr(grid, "aria-rowcount")) - 1) |>
    slice(n():1)
}

parse_vote <- function(page) {
  heads <- html_elements(page, xpath = "//b[contains(@style,'23px')]")
  labels <- str_match(cell_text(heads), "^(Yeas|Nays|Non Voting|Present|Excused): (\\d+)$")
  heads <- heads[!is.na(labels[, 1])]
  labels <- labels[!is.na(labels[, 1]), , drop = FALSE]
  counts <- set_names(as.integer(labels[, 3]), labels[, 2])
  sides <- map2(heads, seq_along(heads), \(head, i) {
    links <- html_elements(page, xpath = str_glue(
      "//a[contains(@href,'member=')][ancestor::div[@class='voteList']][count(preceding::b[contains(@style,'23px')][contains('|Yeas|Nays|Non Voting|Present|Excused|', concat('|', substring-before(., ':'), '|'))]) = {i}]"
    ))
    tibble(name = if (length(links) > 0) member_name(links) else character(), response = RESPONSES[[labels[i, 2]]], side = labels[i, 2])
  }) |>
    list_rbind()
  heading <- str_match(html_text2(page), "(House|Senate) Vote - \\w+, (\\w+ \\d+, \\d{4})")
  complete <- all(map_int(names(counts), \(side) sum(sides$side == side)) == counts) && !any(duplicated(sides$name))
  list(
    chamber = heading[, 2], date = mdy(heading[, 3]), yeas = counts[["Yeas"]], nays = counts[["Nays"]],
    other = sum(counts) - counts[["Yeas"]] - counts[["Nays"]], complete = complete, roll_call = select(sides, name, response)
  )
}

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

title_words <- function(x) {
  str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{4,}")[[1]] |> str_sub(1, 5) |> unique() |> setdiff(c("amend", "arkan", "code", "elect", "conce"))
}

scrape_bill <- function(uuid, year, title, sponsor, text_start) {
  message(uuid)
  id <- str_match(uuid, "^AR(\\d{4})([A-Z]+)(\\d+)$")
  bill <- str_c(c(H = "HB", S = "SB", SB = "SB", HJR = "HJR", SJR = "SJR", SJRR = "SJR")[[id[, 3]]], id[, 4])
  # one regular session per legislature, in the odd year
  session <- as.integer(year) - (as.integer(year) %% 2 == 0)
  url <- glue("{SITE}/Bills/Detail?id={bill}&ddBienniumSession={session}%2FR")
  page <- fetch_page(url, path("bills", uuid), "Arkansas State Legislature")
  heading <- page |> html_elements("h1") |> cell_text() |> str_subset(str_c("^", bill, " -")) |> first()
  if (is.na(heading)) return(tibble(uuid, found = FALSE, note = "no bill page"))
  page_title <- str_squish(str_remove(heading, "^\\S+ -"))
  details <- parse_details(page)
  field <- \(name) details |> filter(field == name) |> pull(value) |> first()
  lead <- details |> filter(field == "Lead Sponsor")
  lead_names <- if (nrow(lead) > 0 && length(lead$links[[1]]) > 0) lead$links[[1]] else str_subset(coalesce(field("Lead Sponsor"), ""), ".")

  # Same bill: the lead sponsor, or else the title, agrees with our record and text
  ours <- str_to_lower(str_c(coalesce(title, ""), " ", coalesce(text_start, "")))
  shared <- mean(title_words(page_title) %in% title_words(ours))
  lead_ok <- length(lead_names) > 0 && str_detect(str_to_lower(str_c(coalesce(sponsor, ""), " ", ours)), fixed(str_to_lower(str_extract(lead_names[1], "[A-Za-z'-]+$"))))
  log <- tibble(uuid, found = TRUE, page_title)
  if (!(shared >= .7 || (lead_ok && shared >= .3))) {
    return(mutate(log, same_bill = NA, note = glue("not confirmed: lead {str_c(lead_names, collapse = '/')}, shared words {round(shared, 2)}")))
  }

  ids <- list(uuid = uuid, state = "AR", session = glue("{session} Regular Session"), state_bill_id = bill)
  history <- parse_history(page)
  notes <- character()
  if (nrow(history) != history$listed[1]) notes <- c(notes, glue("history has {nrow(history)} of {history$listed[1]} rows"))
  text <- str_c(history$action, collapse = " | ")
  act <- field("Act Number") |> str_extract("\\d+")
  status <- case_when(
    !is.na(act) | str_detect(text, "is now Act") ~ str_squish(str_c("Enacted: Act ", coalesce(act, str_match(text, "is now Act (\\d+)")[, 2]))),
    # a proposed amendment goes to the voters, not the Governor, once both chambers have passed it
    str_detect(bill, "JR") & str_detect(text, "Correctly enrolled") ~ "Enacted: passed by both chambers, referred to the voters",
    str_detect(text, regex("veto", ignore_case = TRUE)) ~ "Vetoed",
    .default = coalesce(field("Status"), last(history$action))
  )
  write_output(c(ids, list(title = page_title, description = page_title, status = status, state_url = as.character(url), votes_covered = "member")), "bill_metadata", uuid)
  write_output(
    c(ids, list(history = history |> transmute(date = as.character(date), action = if_else(chamber %in% c("House", "Senate"), str_c(chamber, ": ", action), action)))),
    "bill_history", uuid
  )

  sponsors <- details |>
    filter(str_detect(field, regex("sponsor", ignore_case = TRUE))) |>
    mutate(name = map2(links, value, \(l, v) if (length(l) > 0) l else str_squish(str_split_1(v, ",")))) |>
    select(field, name) |>
    unnest(name) |>
    filter(name != "") |>
    transmute(
      sponsor_type = case_when(str_detect(name, regex("committee", ignore_case = TRUE)) ~ "committee", str_detect(field, regex("^co", ignore_case = TRUE)) ~ "cosponsor", .default = "sponsor"),
      sponsor_name = if_else(sponsor_type == "committee", name, surname_first(name))
    ) |>
    distinct(sponsor_name, .keep_all = TRUE) |>
    select(sponsor_name, sponsor_type)
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)

  links <- page |> html_elements("a[href*='/Bills/Votes?'][href*='rcs=']") |> html_attr("href") |> unique()
  if (any(str_detect(links, fixed(WRONG_LINKS)))) notes <- c(notes, "one roll call link points to another bill's vote; left out")
  links <- str_subset(links, fixed(WRONG_LINKS), negate = TRUE)
  votes <- map(links, \(link) {
    call <- str_match(link, "rcs=(\\d+)&chamber=(\\w+)")
    page <- fetch_page(str_c(SITE, link), path("votes", glue("{session}_{bill}_{call[, 3]}_{call[, 2]}")), "Yeas:")
    vote <- parse_vote(page)
    stopifnot(vote$chamber == call[, 3], str_detect(html_text2(page), str_c("\\b", bill, " -")))
    action <- history |> filter(vote_url == link) |> pull(action) |> first()
    tibble(
      chamber = str_sub(vote$chamber, 1, 1), date = vote$date, description = glue("{coalesce(action, 'Floor vote')} (roll call {call[, 2]})"),
      yeas = vote$yeas, nays = vote$nays, other = vote$other, roll_call = list(if (vote$complete) vote$roll_call else vote$roll_call[0, ])
    )
  }) |>
    list_rbind()
  file_delete(dir_ls(path(OUTPUT_PATH, "votes"), regexp = glue("{uuid}_")))
  if (nrow(votes) > 0) {
    votes <- votes |> arrange(date) |> mutate(vote_name = str_c(uuid, "_", format(date, "%Y%m%d"), "_", row_number()))
    pwalk(votes, \(vote_name, date, ...) write_output(c(ids, list(...)["chamber"], list(date = as.character(date)), list(...)[-1]), "votes", vote_name))
  }
  member_votes <- if (nrow(votes) > 0) sum(map_int(votes$roll_call, nrow) > 0) else 0
  if (member_votes < nrow(votes)) notes <- c(notes, glue("{nrow(votes) - member_votes} votes where the list does not match the tally"))
  passages <- sum(str_detect(history$action, regex("read the third time and (passed|failed)", ignore_case = TRUE)))
  if (passages > nrow(votes)) notes <- c(notes, glue("{passages - nrow(votes)} floor passages with no roll call posted"))
  mutate(log, same_bill = TRUE, status, sponsors = nrow(sponsors), actions = nrow(history), votes = nrow(votes), member_votes, note = str_c(notes, collapse = "; "))
}

# Bills to scrape ---------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "AR_bills_to_process.csv"), col_types = cols(.default = "c"))
results <- bills |>
  select(uuid, year, title, sponsor, text_start) |>
  pmap(\(uuid, year, title, sponsor, text_start) {
    tryCatch(scrape_bill(uuid, year, title, sponsor, text_start), error = \(e) {
      message("  failed: ", conditionMessage(e))
      tibble(uuid, found = NA, note = str_c("failed: ", conditionMessage(e)))
    })
  }) |>
  list_rbind()
results |>
  select(uuid, found, same_bill, page_title, status, sponsors, actions, votes, member_votes, note) |>
  write_csv(path(OUTPUT_PATH, "AR_scrape_log.csv"))
message(sum(results$found %in% TRUE), " of ", nrow(results), " bills scraped")
