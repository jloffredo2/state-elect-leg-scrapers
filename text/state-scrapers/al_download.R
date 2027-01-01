##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Download AL Text (2001-2009)
## Date: December 2026
## Author: Joe Loffredo
##################################################

# ALISON's print files (formerly alisondb.legislature.state.al.us) are served at
# alaleg.gov/files/pdf/SearchableInstruments/{year}{session}/PrintFiles/{HB|SB}{n}-{Int|Eng|Enr}.pdf.
# Suffixes are lower case before 2003 (-int) and capitalized after (-Int); either is tried.
# The regular session is tried first, then the special sessions (FS, SS, TS, 4S), keeping the
# first whose introduced text matches the bill number and year and is about elections (SESSION_OVERRIDES names exceptions).
# Text: pdf_free_parse.py al (struck/underlined text marked).
# Usage (repo root): Rscript --no-init-file text/state-scrapers/al_download.R [uuids.csv]

rm(list = ls())
gc()

library(tidyverse)
library(glue)
library(fs)
library(httr)
library(pdftools)

TEXT_OUTPUT_PATH <- "/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/alabama"
LOG_PATH <- "text/state-scrapers/al_download_log.csv"
BASE_URL <- "https://alaleg.gov/files/pdf/SearchableInstruments"
UA <- user_agent("academic research on state election bills")
SESSIONS <- c("RS", "FS", "SS", "TS", "4S")
# The regular session's HB3 (an income tax amendment) passes the election-word check
SESSION_OVERRIDES <- c(AL2003H3 = "SS")
ELECTION_WORDS <- regex("\\b(elect\\w*|vot\\w+|ballot\\w*|candidat\\w*|campaign\\w*|registrar\\w*|polling|primar(y|ies)|precinct\\w*|canvass\\w*|absentee|nominat\\w*|referend\\w*)\\b", ignore_case = TRUE)

# Fetch one print file; NULL if absent
fetch_pdf <- function(url, dest) {
  Sys.sleep(1.2)
  response <- RETRY("GET", url, UA, times = 3, pause_base = 2, quiet = TRUE, terminate_on = c(403, 404))
  if (status_code(response) != 200 || !str_detect(headers(response)$`content-type`, "pdf")) return(NULL)
  dir_create(path_dir(dest))
  writeBin(content(response, "raw"), str_c(dest, ".part"))
  file_move(str_c(dest, ".part"), dest)
  dest
}

# All versions of one bill in one session: Int, Eng, Enr in either case
fetch_session <- function(UUID, year, bill, session, lower_first) {
  fetch_version <- function(v) {
    dest <- glue("{TEXT_OUTPUT_PATH}/{UUID}/{year}{session}_{bill}-{v}.pdf")
    if (file_exists(dest)) return(dest)
    cases <- if (lower_first) c(str_to_lower(v), v) else c(v, str_to_lower(v))
    for (suffix in cases) {
      got <- fetch_pdf(glue("{BASE_URL}/{year}{session}/PrintFiles/{bill}-{suffix}.pdf"), dest)
      if (!is.null(got)) return(got)
    }
    NULL
  }
  # Some bills have no introduced print file (AL2006H100 has only -Eng and -Enr)
  c(fetch_version("Int"), fetch_version("Eng"), fetch_version("Enr"))
}

# Introduced text names the bill ("HB357") and its first reading ("First Read: 22-JAN-2002")
check_text <- function(pdf, bill, year) {
  txt <- pdf_text(pdf) |> str_c(collapse = "\n")
  head <- str_sub(txt, 1, 1500) |> str_squish()
  tibble(
    number_ok = str_detect(head, regex(str_c("\\b", bill, "\\b"), ignore_case = TRUE)),
    year_ok = str_detect(head, str_c("First Read: \\d{2}-[A-Z]{3}-(", year, "|", str_sub(year, 3, 4), ")\\b")) |
      str_detect(head, str_c("PFD: \\d{2}/\\d{2}/(", year, "|", as.integer(year) - 1, ")")),
    election_hits = str_count(txt, ELECTION_WORDS)
  )
}

scrape_text <- function(UUID, year, bill) {
  message(UUID)
  set_aside <- character()
  sessions <- if (UUID %in% names(SESSION_OVERRIDES)) SESSION_OVERRIDES[[UUID]] else SESSIONS
  for (session in sessions) {
    files <- fetch_session(UUID, year, bill, session, lower_first = as.integer(year) < 2003)
    if (is_empty(files)) next
    check <- check_text(files[1], bill, year)
    if (check$number_ok && check$year_ok && check$election_hits >= 3) {
      return(tibble(UUID, session, files = str_c(path_file(files), collapse = ";"), !!!check,
                    set_aside = str_c(set_aside, collapse = ";"), status = "ok"))
    }
    # Same number, other subject: set aside, try the next session
    dir_create(glue("{TEXT_OUTPUT_PATH}/{UUID}/other_sessions"))
    walk(files, \(f) file_move(f, path(path_dir(f), "other_sessions", path_file(f))))
    set_aside <- c(set_aside, str_c(session, ":", check$number_ok, "/", check$year_ok, "/", check$election_hits))
    message(glue("{UUID}: {year}{session} {bill} is not the election bill"))
  }
  tibble(UUID, session = NA_character_, files = NA_character_, set_aside = str_c(set_aside, collapse = ";"),
         status = if_else(is_empty(set_aside), "not_found", "no_election_match"))
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args)) {
  uuids <- read_csv(args[1], show_col_types = FALSE)$UUID
} else {
  uuids <- readRDS("~/Desktop/GitHub/election-roll-call/bills/vrleg_master_file.rds") |>
    filter(STATE == "AL", YEAR %in% 2001:2009) |>
    pull(UUID)
}

master <- tibble(UUID = uuids) |>
  mutate(
    year = str_sub(UUID, 3, 6),
    bill = str_c(str_extract(str_remove(UUID, "^AL\\d{4}"), "^[A-Z]+"), "B", str_extract(UUID, "\\d+$")) |>
      str_replace("^(H|S)JRB", "\\1JR")
  )

done <- if (file_exists(LOG_PATH)) read_csv(LOG_PATH, col_types = cols(.default = "c")) else tibble(UUID = character())
results <- master |>
  filter(!UUID %in% done$UUID) |>
  pmap(\(UUID, year, bill) {
    res <- possibly(scrape_text, tibble(UUID, status = "error"))(UUID, year, bill) |>
      mutate(across(everything(), as.character))
    # Log as we go, so an interrupted run resumes
    bind_rows(done, res) |> write_csv(str_c(LOG_PATH, ".part"))
    file_move(str_c(LOG_PATH, ".part"), LOG_PATH)
    done <<- read_csv(LOG_PATH, col_types = cols(.default = "c"))
    res
  })

# File list for pdf_free_parse.py al
tibble(file_path = dir_ls(TEXT_OUTPUT_PATH, recurse = TRUE, regexp = "\\d{4}(RS|FS|SS|TS|4S)_[HS]B\\d+-(Int|Eng|Enr)\\.pdf$")) |>
  filter(!str_detect(file_path, "/other_sessions/")) |>
  mutate(UUID = path_file(path_dir(file_path))) |>
  select(UUID, file_path) |>
  write_csv("text/state-scrapers/al_bill_text_files.csv")
