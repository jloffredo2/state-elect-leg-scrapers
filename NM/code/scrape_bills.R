##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape NM bills (metadata, history, sponsors, votes), 2001-2011
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Sources: bill pages, committee reports, floor amendments and Senate roll-call sheets at nmlegis.gov.
# The pages date actions by legislative day, counted separately in each chamber. Calendar dates come from documents
# tied to a day (read dates of committee reports, floor amendments, roll-call sheets), on our bills and on every bill
# of the session that had a floor amendment.
# Usage (from the repo root): Rscript --no-init-file NM/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

SITE <- "https://www.nmlegis.gov"
CACHE_PATH <- "NM/intermediate"
# BILL_FOLDER=NM/output_missing runs the bill list in that folder and writes there
OUTPUT_PATH <- Sys.getenv("BILL_FOLDER", "NM/output")
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(path(CACHE_PATH, c("html", "files")))

# Download ----------------------------------------------------------------
# A missing document is remembered in a .404 file; any other error stops that bill
fetch <- function(url, file) {
  missing <- path(str_c(file, ".404"))
  if (file_exists(missing)) return(NA_character_)
  if (!file_exists(file)) {
    response <- request(url) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 0.95) |>
      req_timeout(90) |>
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

# type: B for bills, J for joint resolutions
fetch_bill <- function(session, chamber, number, type = "B") {
  leg <- if (type == "J") "JR" else "B"
  code <- str_sub(session, 1, 2)
  fetch(
    glue("{SITE}/Legislation/Legislation?chamber={chamber}&legType={leg}&legNo={number}&year={code}"),
    path(CACHE_PATH, "html", glue("{code}_{chamber}{type}{str_pad(number, 4, pad = '0')}.html"))
  )
}

fetch_document <- function(link) {
  name <- link |> url_unescape() |> str_remove("^/?Sessions/") |> str_replace_all("[/ ]+", "_")
  fetch(str_c(SITE, str_replace_all(link, " ", "%20")), path(CACHE_PATH, "files", name))
}

url_unescape <- function(x) curl::curl_unescape(x)

fetch_listing <- function(year, chamber) {
  folder <- if (chamber == "H") "house" else "senate"
  file <- fetch(glue("{SITE}/Sessions/{year}%20Regular/bills/{folder}/"), path(CACHE_PATH, "html", glue("listing_{year}_{folder}.html")))
  read_html(file) |> html_elements("a") |> html_attr("href") |> str_subset("(?i)/[HS]B\\d+")
}

# Bill pages --------------------------------------------------------------
# Committee report files end in a committee code; these are the action line's names for them
COMMITTEES <- c(
  AF = "HAFC", AG = "HAGC", BI = "HBIC", CP = "HCPAC", EC = "HEC", EN = "HENRC", GU = "HGUAC", HG = "HHGAC", JC = "HJC",
  LA = "HLC", RC = "HRC", TC = "HTC", TR = "HTRC", VE = "HVEC", CC = "SCC", CO = "SCONC", CT = "SCORC", ED = "SEC",
  FC = "SFC", IC = "SIAC", JU = "SJC", PA = "SPAC", RU = "SRC"
)

page_text <- function(page, id) page |> html_element(glue("[id$='{id}']")) |> html_text2() |> str_squish()

# One row per action: the legislative day, the chamber whose day count it follows, and the committee holding the bill
parse_action_line <- function(line, origin) {
  line <- line |>
    str_replace_all("Ch\\.\\s*(\\d)", "Ch.\\1") |>
    str_replace_all("(PASSED|FAILED)/([HS])\\s*\\((\\d+)\\s*-\\s*(\\d+)\\)", "\\1/\\2(\\3:\\4)") |>
    str_replace_all("re-ref", "reref") |>
    str_replace_all("(SGND|VETO)\\s*\\(", " \\1(") |>
    str_replace_all("(?<!-)\\s*(API\\.|POCKET VETO|\\(Succeeding)", " - \\1")
  segments <- str_split_1(line, "(?=\\[\\d+\\])")
  chamber <- origin
  committee <- NA_character_
  rows <- list()
  for (segment in segments) {
    day <- as.integer(str_match(segment, "^\\[(\\d+)\\]")[, 2])
    items <- segment |> str_remove("^\\[\\d+\\]") |> str_split_1("-| (?=SGND|VETO)") |> str_squish() |> discard(\(x) x == "")
    day_chamber <- NA_character_
    for (item in items) {
      if (str_detect(item, "^h/")) chamber <- "H"
      if (str_detect(item, "^s/")) chamber <- "S"
      referral <- str_extract(item, "\\b[HS](?:[A-Z]{2,5})\\b(?!.*\\b[HS][A-Z]{2,5}\\b)|^[HS][A-Z]{2,5}(?=/)")
      if (is.na(day_chamber)) day_chamber <- if (!is.na(referral) && !str_detect(item, "PREF")) str_sub(referral, 1, 1) else chamber
      rows <- c(rows, list(tibble(day, day_chamber, committee, item, acting = chamber)))
      if (!is.na(referral) && !str_detect(item, "^\\(|PREF")) {
        committee <- if (str_detect(item, "/")) NA_character_ else referral
        chamber <- str_sub(referral, 1, 1)
      }
      passed <- str_match(item, "^PASSED/([HS])")[, 2]
      if (!is.na(passed)) chamber <- if (passed == origin) setdiff(c("H", "S"), origin) else origin
    }
  }
  list_rbind(rows)
}

parse_page <- function(file) {
  page <- read_html(file)
  origin <- str_match(file, "_([HS])[BJ]\\d+\\.html$")[, 2]
  documents <- \(panel) {
    links <- page |> html_elements(glue("[id*='{panel}'][id*='linkPDF']"))
    tibble(
      link = html_attr(links, "href"),
      label = links |> html_element("span") |> html_text2(),
      read = links |> html_element("span.badge") |> html_text2() |> mdy(quiet = TRUE)
    )
  }
  line <- page_text(page, "lblActionText")
  list(
    session = page_text(page, "formViewLegislationTitle_lblSession"),
    bill = page_text(page, "formViewLegislation_lblBillID"),
    title = page_text(page, "formViewLegislation_lblTitle"),
    sponsor = page |> html_elements("[id*='formViewLegislation_linkSponsor'], [id*='formViewLegislation_linkSponsor'] b") |> html_text2() |> str_squish() |> unique(),
    line = line,
    actions = if (is.na(line) || line == "") NULL else parse_action_line(line, origin),
    votes = documents("tabPanelVotes"),
    reports = documents("tabPanelReports")
  )
}

# Documents ---------------------------------------------------------------
pdf_text <- function(file) suppressWarnings(system2("pdftotext", c("-layout", shQuote(file), "-"), stdout = TRUE, stderr = FALSE))
LONG_DATE <- "(January|February|March|April|May|December) \\d{1,2}, ?20\\d\\d"

split_names <- function(x) {
  parts <- x |> str_replace_all("\\s+and\\s+", ", ") |> str_split_1(",") |> str_squish() |> str_remove("\\.$") |> discard(\(p) p %in% c("", "None"))
  if (length(parts) == 0) return(character())
  initial <- str_detect(parts, "^[A-Z]{1,2}$")
  str_c(parts, if_else(lead(initial, default = FALSE), str_c(", ", lead(parts)), ""))[!initial]
}

# A committee report prints the count and names the losing side and absentees; the winning side is usually just a number
parse_report <- function(file) {
  lines <- pdf_text(file)
  text <- str_squish(str_c(lines, collapse = " "))
  tally <- str_match(text, "roll call vote was\\s*(\\d+)\\s*For\\s*(\\d+)\\s*Against")
  after <- str_sub(text, str_locate(text, "roll call vote was")[, 1])
  side <- \(label) str_match(after, glue("\\b(?:{label})\\s*:\\s*(.*?)\\s*(?=(?:Yes|No|Nays|Excused|Absent)\\s*:|[.\\\\_]|[A-Z]{{1,3}}\\d{{3,4}}|$)"))[, 2] |> coalesce("")
  names <- map(c(Yea = "Yes", Nay = "No|Nays", Excused = "Excused", Absent = "Absent"), \(l) {
    found <- side(l)
    if (str_detect(found, "^\\d+$")) character() else split_names(found)
  })
  yeas <- as.integer(tally[, 2])
  nays <- as.integer(tally[, 3])
  complete <- !is.na(yeas) && length(names$Yea) == yeas && length(names$Nay) == nays
  list(
    bill = str_match_all(text, "(HOUSE|SENATE)\\s+(?:BILLS?|JOINT\\s+RESOLUTIONS?)\\s*([\\d, &and]+)")[[1]],
    date = mdy(str_extract(text, LONG_DATE), quiet = TRUE),
    motion = case_when(
      str_detect(text, "DO NOT PASS, but that .{0,200}?SUBSTITUTE .{0,120}?DO PASS") ~ "Committee substitute do pass",
      str_detect(text, "DO NOT PASS, but that .{0,200}?SUBSTITUTE") ~ "Committee substitute without recommendation",
      str_detect(text, "DO NOT PASS") ~ "Do not pass",
      str_detect(text, "DO PASS, (as )?amended") ~ "Do pass as amended",
      str_detect(text, "DO PASS") ~ "Do pass",
      str_detect(text, "WITHOUT RECOMMENDATION") ~ "Without recommendation",
      str_detect(text, "GERMANE") ~ "Germane",
      str_detect(text, "TABLE") ~ "Table"
    ),
    yeas = yeas, nays = nays, other = length(names$Excused) + length(names$Absent),
    roll_call = if (complete) enframe(names, name = "response", value = "name") |> unnest(name) |> select(name, response) else tibble(name = character(), response = character())
  )
}

# Senate roll-call sheet: two columns of members, an X under YES, NO, ABS or EXC
parse_sheet <- function(file) {
  lines <- pdf_text(file)
  text <- str_squish(str_c(lines, collapse = " "))
  header <- str_subset(lines, "YES\\s+NO\\s+ABS\\s+EXC\\s+YES")[1]
  centers <- str_locate_all(header, "YES|NO|ABS|EXC")[[1]] |> rowMeans()
  rows <- map(str_subset(lines, "\\sX(\\s|$)"), \(line) {
    marks <- str_locate_all(line, "(?<=\\s)X(?=\\s|$)")[[1]][, 1]
    starts <- c(1, marks[-length(marks)] + 1)
    tibble(name = str_squish(str_sub(line, starts, marks - 1)), response = c("Yea", "Nay", "Absent", "Excused")[(map_int(marks, \(m) which.min(abs(centers - m))) - 1) %% 4 + 1])
  }) |>
    list_rbind()
  totals <- as.integer(str_match(text, "TOTALS\\s*=>\\s*(\\d+)\\s+(\\d+)\\s+(\\d+)\\s+(\\d+)")[, -1])
  counted <- map_int(c("Yea", "Nay", "Absent", "Excused"), \(r) sum(rows$response == r))
  list(
    bill = str_match(text, "(SENATE|HOUSE) (?:BILL|JOINT RESOLUTION) (\\d+)"), day = as.integer(str_match(text, "LEGISLATIVE DAY (\\d+)")[, 2]),
    date = mdy(str_match(text, "DATE:\\s*([\\d-]+)")[, 2], quiet = TRUE),
    yeas = totals[1], nays = totals[2], other = totals[3] + totals[4], roll_call = rows, matches = all(counted == totals)
  )
}

# Calendar ----------------------------------------------------------------
amendment_date <- function(file) {
  read_file(file, locale = locale(encoding = "latin1")) |> str_remove_all("<[^>]+>") |> str_squish() |> str_extract(LONG_DATE) |> mdy(quiet = TRUE)
}

is_report <- function(x) str_detect(x, "^(DP|DNP|w/o rec|germane)")

# Dates tied to a legislative day by one bill's own documents
bill_dates <- function(id, page) {
  if (is.null(page$actions)) return(NULL)
  steps <- page$actions |> filter(is_report(item), !is.na(committee)) |> mutate(short = str_sub(committee, 1, 4)) |> filter(n() == 1, .by = short)
  reports <- page$reports |>
    filter(str_detect(label, "Committee Report"), !str_detect(label, "Conference")) |>
    mutate(short = str_sub(str_extract(label, "^[HS][A-Z]+"), 1, 4)) |>
    filter(n() == 1, .by = short)
  read <- steps |> inner_join(reports, by = "short") |> transmute(chamber = str_sub(committee, 1, 1), day, date = read, source = "report")
  amended <- page$actions |> filter(str_detect(item, "^fl/")) |> distinct(chamber = day_chamber, day) |> filter(n() == 1, .by = chamber) |>
    inner_join(AMENDMENT_DATES |> filter(.data$id == .env$id) |> summarise(date = max(date), .by = chamber), by = "chamber") |>
    mutate(source = "amendment")
  sheets <- SHEETS[page$votes$link] |> compact() |> map(\(s) tibble(chamber = "S", day = s$day, date = s$date, source = "sheet")) |> list_rbind()
  bind_rows(sheets, read, amended) |> drop_na() |> distinct() |> mutate(id, session = str_sub(id, 1, 2))
}

# Run ---------------------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "NM_bills_to_process.csv"), show_col_types = FALSE, col_types = cols(.default = "c")) |>
  mutate(
    session = str_sub(year, 3, 4),
    chamber = str_sub(uuid, 7, 7),
    number = as.integer(str_extract(uuid, "\\d+$")),
    type = if_else(str_detect(uuid, "JR"), "J", "B"),
    id = glue("{session}_{chamber}{type}{str_pad(number, 4, pad = '0')}")
  )
walk(seq_len(nrow(bills)), \(i) fetch_bill(bills$session[i], bills$chamber[i], bills$number[i], bills$type[i]))

# Bills with floor amendments are read only to date legislative days
amendments <- expand_grid(session = setdiff(unique(bills$session), "11"), chamber = c("H", "S")) |>
  mutate(link = map2(session, chamber, fetch_listing)) |>
  unnest(link) |>
  filter(str_detect(link, "(?i)/[HS]B\\d{4}F[HS]\\d\\.html?$")) |>
  mutate(
    number = as.integer(str_match(link, "(?i)/[HS]B(\\d{4})F")[, 2]),
    id = as.character(glue("{session}_{chamber}B{str_pad(number, 4, pad = '0')}")),
    floor = str_to_upper(str_match(link, "(?i)\\dF([HS])\\d\\.html?$")[, 2])
  )
pwalk(distinct(amendments, session, chamber, number), fetch_bill)
AMENDMENT_DATES <- amendments |>
  mutate(file = map_chr(link, fetch_document)) |>
  drop_na(file) |>
  mutate(date = map_vec(file, amendment_date)) |>
  drop_na(date) |>
  select(id, chamber = floor, date)

page_files <- c(
  dir_ls(path(CACHE_PATH, "html"), regexp = "_[HS]B\\d+\\.html$"),
  path(CACHE_PATH, "html", str_c(unique(bills$id[bills$type == "J"]), ".html"))
) |>
  keep(file_exists)
pages <- map(set_names(page_files, path_ext_remove(path_file(page_files))), parse_page)

ours <- pages[as.character(bills$id)]
report_links <- map(ours, \(p) filter(p$reports, str_detect(label, "Committee (Report|Vote)"), !str_detect(label, "Conference"))$link) |> list_c() |> unique()
REPORTS <- map(set_names(report_links), \(l) {
  file <- fetch_document(l)
  if (is.na(file)) NULL else parse_report(file)
}) |> compact()
sheet_links <- map(ours, \(p) p$votes$link) |> list_c() |> unique()
SHEETS <- map(set_names(sheet_links), \(l) {
  file <- fetch_document(l)
  if (is.na(file)) NULL else parse_sheet(file)
}) |> compact()

evidence <- imap(pages, \(p, id) bill_dates(id, p)) |> list_rbind()
# A legislative day can run over several calendar days, above all in the Senate, so a day gets a date only on firm
# evidence. Tried on bills whose own date is known: dates on which committee reports were read, when nine in ten agree,
# are right 98% (House) and 92% (Senate) of the time; one House report alone, 97%. A floor amendment carries the date it
# was drafted, often a day early, but the latest such date shared by two House bills was right 19 times of 19
read_days <- evidence |>
  filter(source != "amendment") |>
  distinct(session, chamber, day, id, date) |>
  count(session, chamber, day, date) |>
  mutate(documents = sum(n), .by = c(session, chamber, day)) |>
  arrange(desc(n), desc(date)) |>
  slice_head(n = 1, by = c(session, chamber, day)) |>
  mutate(firm = n / documents >= .9 & (documents >= 2 | chamber == "H"), basis = "reading dates")
draft_days <- evidence |>
  filter(source == "amendment") |>
  summarise(n = n_distinct(id[date == max(date)]), documents = n_distinct(id), date = max(date), .by = c(session, chamber, day)) |>
  mutate(firm = n >= 2 & chamber == "H", basis = "amendment dates")
calendar <- bind_rows(read_days, draft_days) |>
  arrange(desc(firm), desc(basis)) |>
  slice_head(n = 1, by = c(session, chamber, day)) |>
  left_join(evidence |> summarise(earliest = min(date), latest = max(date), .by = c(session, chamber, day)), by = c("session", "chamber", "day")) |>
  arrange(session, chamber, day)
if (OUTPUT_PATH == "NM/output") {
  write_csv(rename(calendar, likely_date = date, agreeing = n), path(OUTPUT_PATH, "NM_legislative_days.csv"))
} else {
  # another bill list: keep the firm days the main run found from its larger set of bills
  firm_days <- read_csv("NM/output/NM_legislative_days.csv", col_types = cols(session = "c")) |>
    filter(firm) |>
    rename(date = likely_date, n = agreeing)
  calendar <- bind_rows(firm_days, anti_join(calendar, firm_days, by = c("session", "chamber", "day")))
}

date_actions <- function(actions, id) {
  year <- 2000L + as.integer(str_sub(id, 1, 2))
  own <- evidence |> filter(.data$id == .env$id)
  reports <- own |> filter(source == "report") |> summarise(read = max(date), .by = c(chamber, day))
  floor <- own |> filter(source == "sheet") |> summarise(floor = max(date), .by = c(chamber, day))
  signed <- str_match(actions$item, "^(?:SGND|VETO)\\s*\\((\\w{3})\\w*\\.?\\s*(\\d+)\\)")
  actions |>
    left_join(reports, by = c("day_chamber" = "chamber", "day")) |>
    left_join(floor, by = c("day_chamber" = "chamber", "day")) |>
    left_join(calendar |> filter(firm, session == str_sub(id, 1, 2)) |> select(chamber, day, date), by = c("day_chamber" = "chamber", "day")) |>
    mutate(
      date = case_when(
        str_detect(item, "^(PASSED|FAILED|fl/)") ~ coalesce(floor, date),
        is_report(item) ~ coalesce(read, date),
        .default = date
      ),
      date = if_else(is.na(signed[, 2]), date, make_date(year, match(signed[, 2], month.abb), as.integer(signed[, 3]))),
      date = if_else(str_detect(item, "^(API|POCKET|\\(Succ|SGND|VETO)") & is.na(signed[, 2]), as.Date(NA), date)
    )
}

WORDS <- c(
  "^DP/a$" = "Do pass as amended", "^DP$" = "Do pass", "^DNP$" = "Do not pass", "^w/o rec$" = "Without recommendation", "^w/drn$" = "Withdrawn from committee or calendar",
  "^CS/DP/a$" = "Committee substitute, do pass as amended", "^CS/DP$" = "Committee substitute, do pass", "^API\\.$" = "Action postponed indefinitely", "^h/cncrd$" = "House concurred in Senate amendments",
  "^s/cncrd$" = "Senate concurred in House amendments", "^tbld$" = "Tabled", "^fl/a+$" = "Floor amendment adopted", "^germane$" = "Ruled germane", "^POCKET VETO\\.?$" = "Pocket veto",
  "^SGND" = "Signed by governor ", "^VETO" = "Vetoed by governor "
)

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}
stems <- function(x) str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{4,}")[[1]] |> str_sub(1, 5) |> unique()
overlap <- function(a, b) length(intersect(stems(a), stems(b))) / max(1, min(length(stems(a)), length(stems(b))))

last_first <- function(x) {
  x <- str_squish(str_remove(x, ",?\\s+(Jr|Sr|II|III)\\.?$"))
  surname <- str_extract(x, "(?i)(Ortiz y Pino|Wilson Beffort|Lujan Grisham|[^ ]+)$")
  str_c(surname, ", ", str_squish(str_remove(x, fixed(surname))))
}

# Floor votes of SJR 6 (2010), dated by hand from the vote sheets linked on its page: the House sheet (RCS 2628) counts
# absent and excused together, and the Senate sheet is a scan
SHEET_DATES <- tribble(
  ~uuid, ~item, ~date, ~other,
  "NM2010SJRR6", "PASSED/S", ymd("2010-02-15"), NA,
  "NM2010SJRR6", "PASSED/H", ymd("2010-02-18"), 13L
)
NOTES <- c(
  NM2010SJRR6 = "floor votes dated from the vote sheets linked on the page; House sheet does not tell absent from excused, so no member list",
  NM2003HJR18 = "filling a vacancy in the office of Lieutenant Governor: borderline topic"
)

scrape_bill <- function(uuid, id, chamber, number, year, title, sponsor, type) {
  id <- as.character(id)
  message(uuid)
  page <- pages[[id]]
  if (is.null(page) || is.na(page$title)) return(tibble(uuid, found = FALSE))
  same_sponsor <- str_detect(str_to_lower(str_c(page$sponsor, collapse = " ")), fixed(str_remove(sponsor, ",.*")))
  same <- overlap(page$title, title) >= .5
  log <- tibble(uuid, found = TRUE, same_bill = same, page_title = page$title, match_title = overlap(page$title, title), same_sponsor)
  if (!same) return(mutate(log, note = "title does not match ours"))

  actions <- date_actions(page$actions, id) |> filter(!str_detect(item, "PREF$"))
  by_hand <- filter(SHEET_DATES, .data$uuid == .env$uuid)
  actions$date <- coalesce(by_hand$date[match(str_sub(actions$item, 1, 8), by_hand$item)], actions$date)
  leg <- if (type == "J") "JR" else "B"
  ids <- list(uuid = uuid, state = "NM", session = page$session, state_bill_id = str_c(chamber, leg, number))
  url <- glue("{SITE}/Legislation/Legislation?chamber={chamber}&legType={leg}&legNo={number}&year={str_sub(year, 3, 4)}")
  successor <- str_match(page$line, "Succeeding entries:\\s*([HS])\\s*(?:B|JR)?\\s*(\\d+)")
  status <- case_when(
    str_detect(page$line, "VETO") ~ "Vetoed",
    str_detect(page$line, "SGND") ~ "Enacted",
    !is.na(successor[, 1]) ~ str_c("Folded into ", successor[, 2], leg, " ", successor[, 3]),
    str_detect(last(actions$item), "^FAILED/") ~ str_c("Failed in ", if (last(actions$day_chamber) == "H") "House" else "Senate"),
    .default = str_replace_all(str_remove(last(actions$item), "(?<!API)\\.$"), WORDS)
  )
  write_output(c(ids, list(title = page$title, description = page$title, status = status, state_url = as.character(url), votes_covered = "tally")), "bill_metadata", uuid)
  history <- actions |> transmute(
    date = as.character(date),
    action = str_c(
      if_else(str_detect(item, "^(SGND|VETO|POCKET|API|\\()"), "", if_else(day_chamber == "H", "House: ", "Senate: ")),
      if_else(is_report(item) & !is.na(committee), str_c(committee, " report: "), ""),
      str_replace_all(item, WORDS) |> str_replace("^((?:[HS][A-Z]{2,5}/?)+)$", "Referred to \\1") |>
        str_replace("^(PASSED|FAILED)/([HS])\\((\\d+):(\\d+)\\)", "\\1/\\2 (\\3-\\4)"),
      if_else(is.na(day) | day == 99, "", str_c(" [legislative day ", day, "]"))
    )
  )
  write_output(c(ids, list(history = history)), "bill_history", uuid)
  write_output(c(ids, list(sponsors = tibble(sponsor_name = last_first(page$sponsor), sponsor_type = "sponsor", sponsor_chamber = chamber))), "sponsors", uuid)

  # floor votes on the action line; a Senate sheet supplies the names when its count agrees
  none <- tibble(name = character(), response = character())
  floor <- actions |>
    filter(str_detect(item, "^(PASSED|FAILED)/[HS]\\(")) |>
    mutate(tally = str_match(item, "^(PASSED|FAILED)/([HS])\\((\\d+):(\\d+)\\)")) |>
    transmute(chamber = tally[, 3], date, description = str_c(str_to_sentence(tally[, 2]), " ", if_else(tally[, 3] == "H", "House", "Senate"), ", legislative day ", day),
              yeas = as.integer(tally[, 4]), nays = as.integer(tally[, 5]), other = by_hand$other[match(str_sub(item, 1, 8), by_hand$item)], roll_call = list(none))
  sheets <- SHEETS[page$votes$link] |> compact()
  for (sheet in sheets) {
    right_bill <- sheet$bill[, 2] == if_else(chamber == "H", "HOUSE", "SENATE") && as.integer(sheet$bill[, 3]) == number
    at <- which(floor$chamber == "S" & floor$yeas == sheet$yeas & floor$nays == sheet$nays)
    if (!isTRUE(right_bill) || length(at) != 1 || !isTRUE(sheet$matches)) {
      message("  Senate sheet not used: ", sheet$yeas, "-", sheet$nays, if (!isTRUE(sheet$matches)) " (marks do not add up)")
      next
    }
    floor$roll_call[[at]] <- sheet$roll_call
    floor$date[at] <- sheet$date
    floor$other[at] <- sheet$other
  }
  committee <- page$reports |>
    filter(link %in% names(REPORTS)) |>
    pmap(\(link, label, read) {
      r <- REPORTS[[link]]
      numbers <- str_extract_all(r$bill[, 3], "\\d+") |> unlist() |> as.integer()
      if (is.na(r$yeas) || is.na(r$date) || !number %in% numbers || r$yeas + r$nays == 0) return(NULL)
      tibble(chamber = str_sub(label, 1, 1), date = r$date, description = str_c(label, if (is.na(r$motion)) "" else str_c(": ", r$motion)),
             yeas = r$yeas, nays = r$nays, other = r$other, roll_call = list(r$roll_call))
    }) |>
    list_rbind()
  undated <- floor |> filter(is.na(date))
  undated_out <- if (nrow(undated) > 0) {
    undated |>
      transmute(uuid, session = str_sub(id, 1, 2), chamber, day = as.integer(str_extract(description, "\\d+$")), description, yeas, nays) |>
      left_join(select(calendar, session, chamber, day, likely_date = date, earliest, latest, basis), by = c("session", "chamber", "day"))
  }
  # no usable vote at all although the floor voted: not covered
  if (nrow(undated) > 0 && nrow(committee) == 0 && nrow(undated) == nrow(floor)) {
    meta_file <- path(OUTPUT_PATH, "bill_metadata", uuid, ext = "json")
    write_output(modifyList(read_json(meta_file), list(votes_covered = "none")), "bill_metadata", uuid)
  }
  votes <- bind_rows(floor, committee) |> drop_na(date) |> arrange(date)
  if (nrow(votes) > 0) votes <- votes |> mutate(name = str_c(uuid, "_", format(date, "%Y%m%d"), "_", row_number()))
  pwalk(votes, \(chamber, date, description, yeas, nays, other, roll_call, name) {
    write_output(c(ids, list(chamber = chamber, date = as.character(date), description = description, yeas = yeas, nays = nays, other = other, roll_call = roll_call)), "votes", name)
  })
  stale <- setdiff(path_file(dir_ls(path(OUTPUT_PATH, "votes"), regexp = glue("{uuid}_"))), str_c(votes$name, ".json"))
  if (length(stale) > 0) message("  vote files no longer produced: ", str_c(stale, collapse = ", "))
  with_names <- sum(map_int(votes$roll_call, nrow) > 0)
  log |> mutate(status, sponsors = length(page$sponsor), actions = nrow(actions), votes = nrow(votes), member_votes = with_names,
                floor_votes = nrow(floor), note = if (nrow(undated) > 0) str_c("no firm date, see NM_undated_floor_votes.csv: ", str_c(undated$description, " ", undated$yeas, "-", undated$nays, collapse = "; ")) else NA_character_) |>
    mutate(undated_votes = list(undated_out))
}

results <- pmap(select(bills, uuid, id, chamber, number, year, title, sponsor, type), \(uuid, ...) {
  tryCatch(scrape_bill(uuid, ...), error = \(e) {
    message("  failed: ", conditionMessage(e))
    tibble(uuid, found = NA, note = conditionMessage(e))
  })
}) |>
  list_rbind() |>
  mutate(note = if_else(uuid %in% names(NOTES), str_remove(str_c(coalesce(note, ""), "; ", NOTES[uuid]), "^; "), note))
write_csv(list_rbind(compact(results$undated_votes)), path(OUTPUT_PATH, "NM_undated_floor_votes.csv"), na = "")
write_csv(select(results, -undated_votes), path(OUTPUT_PATH, "NM_scrape_log.csv"), na = "")
message(sum(results$same_bill %in% TRUE), " of ", nrow(results), " bills scraped")
