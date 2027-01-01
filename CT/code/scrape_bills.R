##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape CT bills (metadata, history, sponsors, votes), 2001-2014
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Pages are cached in CT/intermediate/html, so a rerun only fetches what is missing.
# Usage (from the repo root): Rscript --no-init-file CT/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

SITE <- "https://www.cga.ct.gov"
CACHE_PATH <- "CT/intermediate/html"
# BILL_FOLDER=CT/output_missing runs the bill list in that folder and writes there
OUTPUT_PATH <- Sys.getenv("BILL_FOLDER", "CT/output")
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes", "committee_votes")))
dir_create(CACHE_PATH)

# Functions ---------------------------------------------------------------
# Returns NULL when the page could not be fetched; only pages with the expected marker are cached
fetch_page <- function(url, name, marker) {
  file <- path(CACHE_PATH, str_c(name, ".html"))
  if (!file_exists(file)) {
    page <- tryCatch(
      request(url) |>
        req_user_agent("Mozilla/5.0") |>
        req_throttle(rate = 1) |>
        req_retry(max_tries = 4, retry_on_failure = TRUE) |>
        req_perform() |>
        resp_body_raw() |>
        rawToChar() |>
        iconv("UTF-8", "UTF-8", sub = " "),
      error = \(e) {
        message("  failed: ", url, " ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(page) || !str_detect(page, marker)) return(NULL)
    temp <- str_c(file, ".tmp")
    write_file(page, temp)
    file_move(temp, file)
  }
  read_html(file)
}

clean <- \(x) str_squish(str_replace_all(x, "\u00a0", " "))

# "JOHN W. FONFARA" -> "FONFARA, JOHN W."; surname particles stay with the surname
surname_first <- function(x) {
  x <- clean(x) |> str_remove(regex(",?\\s+(jr|sr|ii|iii|iv)\\.?$", ignore_case = TRUE))
  parts <- str_match(x, regex("^(.*?)\\s+((?:(?:san|del|de|di|la|le|van|von|st\\.|mc)\\s+)*\\S+)$", ignore_case = TRUE))
  if_else(is.na(parts[, 1]), x, str_c(parts[, 3], ", ", parts[, 2]))
}

parse_sponsors <- function(page) {
  html <- as.character(page)
  primary <- str_match(html, regex("<h5>\\s*Introduced by:\\s*</h5>(.*?)</div>", dotall = TRUE))[, 2]
  primary <- if (is.na(primary)) character() else str_split_1(primary, "<br\\s*/?>")
  co <- page |> html_elements(xpath = "//h4[starts-with(normalize-space(), 'Co-sponsors of')]/following-sibling::div[@class='row']/div[contains(@class, 'medium-6')]") |> html_text2()
  tibble(raw = c(primary, co), sponsor_type = rep(c("sponsor", "cosponsor"), c(length(primary), length(co)))) |>
    mutate(raw = clean(str_remove_all(raw, "<[^>]+>"))) |>
    filter(raw != "") |>
    mutate(
      member = str_detect(raw, "^(Rep|Sen)\\."),
      sponsor_type = case_when(member & sponsor_type == "sponsor" & cumsum(member) > 1 ~ "cosponsor", member ~ sponsor_type, .default = "committee"),
      sponsor_name = if_else(member, surname_first(str_remove(str_remove(raw, ",\\s*\\d+\\w*\\s+Dist\\.?.*$"), "^(Rep|Sen)\\.\\s*")), str_remove(raw, "\\.$"))
    ) |>
    mutate(chamber = if_else(member, if_else(str_detect(raw, "^Sen"), "S", "H"), NA)) |>
    distinct(sponsor_name, .keep_all = TRUE) |>
    select(sponsor_name, sponsor_type, chamber)
}

parse_history <- function(page) {
  rows <- page |> html_elements("table[summary='Bill history'] tbody tr")
  map(rows, \(row) {
    cells <- clean(html_text2(html_elements(row, "td")))
    if (length(cells) < 4) return(NULL)
    tibble(date = mdy(cells[2], quiet = TRUE), action = clean(str_c(cells[3], " ", cells[4])))
  }) |>
    rev() |>
    list_rbind() |>
    mutate(action = case_when(
      str_detect(action, "^House |, House$|Calendar.* House$") ~ str_c("House: ", action),
      str_detect(action, "^Senate |, Senate$") ~ str_c("Senate: ", action),
      .default = action
    ))
}

printed <- function(text, label) as.integer(str_match(text, regex(str_c(label, "\\s*:?\\s*(\\d+)"), ignore_case = TRUE))[, 2])

# Floor votes: a mark (Y, N, X), a district in the Senate, then the name
parse_floor_vote <- function(page, year) {
  text <- clean(html_text2(page))
  taken <- str_match(text, "Taken on\\s+(\\d+)/\\s*(\\d+)")
  tokens <- page |> html_elements("td") |> keep(\(x) length(html_elements(x, "td")) == 0) |> html_text2() |> clean() |> discard(\(x) x == "")
  is_mark <- tokens %in% c("Y", "N", "X", "A")
  members <- tibble(token = tokens, is_mark, entry = cumsum(is_mark)) |>
    filter(entry > 0, !is_mark) |>
    summarise(district = first(token[str_detect(token, "^\\d+$")]), name = first(token[!str_detect(token, "^\\d+$")]), .by = entry) |>
    mutate(response = c(Y = "Yea", N = "Nay", X = "Absent", A = "NV")[tokens[is_mark][entry]]) |>
    filter(!is.na(name), !str_detect(name, regex("vacan", ignore_case = TRUE)))
  list(
    bill = str_remove_all(str_match(text, "Vote for\\s+([A-Z]{2,3}-?\\s*\\d+)")[, 2], "[-\\s]"),
    date = make_date(year, as.integer(taken[, 2]), as.integer(taken[, 3])),
    yeas = printed(text, "voting Yea"), nays = printed(text, "voting Nay"), other = printed(text, "absent and not voting"),
    members = members
  )
}

# Committee tally sheets: each name is followed by four cells (yea, nay, abstain, absent)
parse_committee_vote <- function(page) {
  text <- clean(html_text2(page))
  members <- page |> html_elements("tr") |> map(\(row) {
    cells <- row |> html_elements("td") |> html_text2() |> clean()
    at <- which(str_detect(cells, "^(Sen|Rep)\\."))
    map(at, \(i) {
      mark <- which(cells[i + 1:4] == "X")
      tibble(raw = cells[i], response = if (length(mark) == 1) c("Yea", "Nay", "NV", "Absent")[mark] else NA_character_)
    }) |> list_rbind()
  }) |> list_rbind()
  totals <- str_match(text, "Voice Vote\\s+(\\d+)\\s+(\\d+)\\s+(\\d+)\\s+(\\d+)\\s+(\\d+)")
  if (NROW(members) > 0) {
    members <- members |> distinct() |> mutate(
      district = str_extract(raw, "[SH]?\\d+$"),
      chamber = if_else(str_detect(raw, "^Sen"), "S", "H"),
      name = raw |> str_remove("^(Sen|Rep)\\.\\s*") |> str_remove("\\s*[SH]?\\d+$") |> str_replace("\\s+,", ",") |> clean()
    )
  }
  list(
    committee = clean(str_match(text, "^(.*?COMMITTEE)")[, 2]),
    action = clean(str_match(text, "Action:\\s*(.*?)\\s*(Language Change|TOTALS)")[, 2]),
    date = mdy(str_match(text, "Vote date:\\s*([\\d/]+)")[, 2], quiet = TRUE),
    yeas = as.integer(totals[, 3]), nays = as.integer(totals[, 4]), other = as.integer(totals[, 5]) + as.integer(totals[, 6]),
    members = members
  )
}

# An amendment goes to the voters after three-fourths of each chamber, or as an "approving" resolution in the next legislature
bill_status <- function(actions, title, type) {
  has <- \(pattern) any(str_detect(actions, regex(pattern, ignore_case = TRUE)))
  adopted <- \(chamber) has(glue("(^|: )(Adopted, {chamber}|{chamber} (Adopted|Passed))($|,| as amended)"))
  short <- has("3/4") && !str_detect(title, "^RESOLUTION APPROVING")
  case_when(
    has("vetoed") & !has("repassed|overrid") ~ "Vetoed",
    has("signed by (the )?governor|became law|without (the )?(governor'?s )?signature|(public|special) act \\d") ~ "Enacted",
    type %in% c("HJ", "SJ") & adopted("House") & adopted("Senate") & !short ~ "Enacted: adopted by both chambers",
    type %in% c("HJ", "SJ") & adopted("House") & adopted("Senate") ~ "Adopted by both chambers without three-fourths; held for the next legislature",
    type == "HR" & adopted("House") ~ "Enacted: adopted",
    type == "SR" & adopted("Senate") ~ "Enacted: adopted",
    .default = last(actions) %||% NA_character_
  )
}

write_output <- function(x, folder, name) {
  file <- path(OUTPUT_PATH, folder, str_c(name, ".json"))
  write_json(x, str_c(file, ".tmp"), auto_unbox = TRUE, pretty = TRUE, na = "null")
  file_move(str_c(file, ".tmp"), file)
}

STOP_WORDS <- c("concerning", "act", "an", "the", "of", "and", "to", "for", "in", "on", "a", "by", "or", "with", "resolution", "state", "connecticut", "general", "assembly", "bill", "session", "january", "february", "committee", "referred", "introduced", "proposed", "raised", "substitute", "house", "senate", "no")
words <- \(x) setdiff(unique(str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{3,}")[[1]]), STOP_WORDS)
share <- \(a, b) if (length(words(a)) == 0) NA_real_ else length(intersect(words(a), words(b))) / length(words(a))

ELECTION <- regex("elect|vot|ballot|campaign|referend|primar|initiative|recall|term of office|terms of|candidate|redistrict|apportion|legislat|constitution", ignore_case = TRUE)

scrape_bill <- function(uuid, year, bill_num, title, sponsor, text_file, ...) {
  message(uuid)
  type <- str_extract(bill_num, "^[A-Z]+")
  number <- as.integer(str_extract(bill_num, "\\d+"))
  type <- recode(type, H = "HB", S = "SB", HJR = "HJ", SJR = "SJ")
  id <- str_c(type, number)
  url <- glue("{SITE}/asp/cgabillstatus/cgabillstatus.asp?selBillType=Bill&bill_num={id}&which_year={year}")
  page <- fetch_page(url, uuid, "Session Year")
  if (is.null(page)) return(tibble(uuid, found = NA, note = "fetch failed"))
  heading <- page |> html_elements("h3.text-center") |> html_text2() |> clean() |> str_subset("Session Year") |> first()
  if (str_detect(clean(html_text2(page)), "Bill not found in Database")) return(tibble(uuid, found = FALSE, note = "no such bill"))
  if (is.na(heading) || !str_detect(str_remove_all(heading, "[.\\s]"), str_c(type, "No", number, "SessionYear", year))) {
    return(tibble(uuid, found = NA, note = str_c("unexpected heading: ", heading)))
  }
  page_title <- page |> html_element(xpath = "//h4[contains(@class, 'x') or not(@class)][1]") |> html_text2() |> clean()
  purpose <- page |> html_element("p.text-justify") |> html_text2() |> clean()
  sponsors <- parse_sponsors(page)
  history <- parse_history(page)

  # Same bill: our title, our text or our sponsor must agree with the page
  our_text <- if (!is.na(text_file) && file_exists(text_file)) str_sub(read_file(text_file), 1, 6000) else ""
  title_share <- share(title, page_title)
  text_share <- share(page_title, our_text)
  same_sponsor <- !is.na(sponsor) && any(str_detect(str_to_lower(sponsors$sponsor_name), fixed(str_to_lower(str_extract(sponsor, "^[^,]+")))))
  same_bill <- case_when(
    coalesce(title_share, 0) >= .5 | coalesce(text_share, 0) >= .6 ~ TRUE,
    same_sponsor & (coalesce(title_share, 0) >= .2 | coalesce(text_share, 0) >= .3) ~ TRUE,
    is.na(title) & type %in% c("HJ", "SJ", "HR", "SR") & str_detect(page_title, ELECTION) ~ TRUE,
    .default = NA
  )
  note <- case_when(
    is.na(same_bill) ~ "page not confirmed as our bill",
    is.na(title) & coalesce(text_share, 0) < .6 ~ "our text file is a different bill (a Senate or House bill with this number); confirmed by type, number, year and election subject only",
    .default = ""
  )
  base <- tibble(uuid, found = TRUE, same_bill, page_title, title_share, text_share, same_sponsor, note)
  if (is.na(same_bill)) return(base)

  ids <- list(uuid = uuid, state = "CT", session = str_c(year, " Regular Session"), state_bill_id = id)
  status <- bill_status(history$action, page_title, type)

  # Floor votes
  links <- page |> html_elements("a")
  links <- tibble(href = html_attr(links, "href"), label = clean(html_text2(links)))
  floor <- links |> filter(str_detect(href, regex("/vote/[hs]/.*\\.htm$", ignore_case = TRUE))) |> distinct(href, .keep_all = TRUE)
  floor_votes <- pmap(floor, \(href, label) {
    vote_page <- fetch_page(str_c(SITE, href), path_ext_remove(path_file(href)), "(?i)voting Yea")
    if (is.null(vote_page)) return(list(failed = href))
    c(parse_floor_vote(vote_page, year), list(label = label, chamber = if (str_detect(href, regex("/vote/h/", ignore_case = TRUE))) "H" else "S", failed = NULL))
  })
  tally_links <- links |> filter(str_detect(href, regex("/ts/[hs]/.*\\.htm$", ignore_case = TRUE))) |> distinct(href, .keep_all = TRUE)
  committee_votes <- pmap(tally_links, \(href, label) {
    vote_page <- fetch_page(str_c(SITE, href), path_ext_remove(path_file(href)), "(?i)tally sheet")
    if (is.null(vote_page)) return(list(failed = href))
    c(parse_committee_vote(vote_page), list(label = label, failed = NULL))
  })
  failed <- c(floor_votes, committee_votes) |> map("failed") |> compact() |> list_c()
  if (length(failed) > 0) note <- str_c(note, " fetch failed: ", str_c(failed, collapse = " "))

  old <- dir_ls(path(OUTPUT_PATH, c("votes", "committee_votes")), glob = glue("*/{uuid}_*.json"))
  if (length(old) > 0) file_delete(old)
  kept <- 0
  with_members <- 0
  for (vote in floor_votes) {
    if (!is.null(vote$failed)) next
    if (is.na(vote$date) || is.na(vote$yeas) || is.na(vote$nays)) {
      note <- str_c(note, " unreadable vote: ", vote$label)
      next
    }
    # a page that names another bill cannot be tied to this one
    if (!is.na(vote$bill) && str_replace(vote$bill, "(?<=^[A-Z]{2})0+", "") != id) {
      note <- str_c(note, " vote page names ", vote$bill, ": ", vote$label)
      next
    }
    members <- vote$members
    if (vote$chamber == "S") members <- members |> mutate(name = surname_first(name))
    ok <- nrow(members) > 0 && sum(members$response == "Yea") == vote$yeas && sum(members$response == "Nay") == vote$nays && !anyDuplicated(str_c(members$name, coalesce(members$district, "")))
    if (!ok) note <- str_c(note, " members do not match tally: ", vote$label)
    kept <- kept + 1
    with_members <- with_members + ok
    roll_call <- if (!ok) list() else if (vote$chamber == "S") members |> select(name, response, district) else members |> select(name, response)
    write_output(
      c(ids, list(chamber = vote$chamber, date = as.character(vote$date), description = vote$label, yeas = vote$yeas, nays = vote$nays, other = coalesce(vote$other, 0L), roll_call = roll_call)),
      "votes", str_c(uuid, "_", format(vote$date, "%Y%m%d"), "_", kept)
    )
  }

  # Joint committee votes have members of both chambers, so they stay out of votes/
  n_committee <- 0
  for (vote in committee_votes) {
    if (!is.null(vote$failed) || is.na(vote$date) || is.na(vote$yeas)) next
    members <- vote$members
    ok <- NROW(members) > 0 && !anyNA(members$response) && sum(members$response == "Yea") == vote$yeas && sum(members$response == "Nay") == vote$nays
    n_committee <- n_committee + 1
    write_output(
      c(ids, list(chamber = "J", committee = vote$committee, date = as.character(vote$date), description = str_c(vote$label, ": ", vote$action), yeas = vote$yeas, nays = vote$nays, other = vote$other, roll_call = if (ok) select(members, name, chamber, district, response) else list())),
      "committee_votes", str_c(uuid, "_", format(vote$date, "%Y%m%d"), "_", n_committee)
    )
  }

  # A passage in the history without a vote file means the source is not complete for this bill
  passed <- unique(str_match(history$action, "^(?:House: |Senate: )?(House|Senate) Passed")[, 2]) |> discard(is.na)
  voted <- map_chr(discard(floor_votes, \(v) !is.null(v$failed)), "chamber")
  missing <- passed[!str_sub(passed, 1, 1) %in% voted]
  if (length(missing) > 0) note <- str_c(note, " passed without a listed roll call (see README): ", str_c(missing, collapse = ", "))
  covered <- if (length(failed) > 0 || length(missing) > 0) "none" else "member"

  write_output(c(ids, list(title = page_title, description = coalesce(purpose, page_title), status = status, state_url = as.character(url), votes_covered = covered)), "bill_metadata", uuid)
  write_output(c(ids, list(history = history |> mutate(date = as.character(date)))), "bill_history", uuid)
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)
  base |> mutate(status, sponsors = nrow(sponsors), actions = nrow(history), votes = kept, member_votes = with_members, committee_votes = n_committee, note = str_squish(.env$note))
}

# Scrape ------------------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "CT_bills_to_process.csv"), col_types = cols(.default = "c"))
log <- pmap(bills, scrape_bill) |> list_rbind()
log |>
  select(uuid, found, same_bill, page_title, status, sponsors, actions, votes, member_votes, note, committee_votes, title_share, text_share, same_sponsor) |>
  write_csv(path(OUTPUT_PATH, "CT_scrape_log.csv"), na = "")
message(sum(log$found %in% TRUE), " found, ", sum(log$same_bill %in% TRUE), " confirmed, ", sum(log$votes, na.rm = TRUE), " floor votes")
