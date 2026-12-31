##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Download MT Text (2001-2009)
## Date: December 2026
## Author: Joe Loffredo
##################################################

# archive.legmt.gov/bills/<year>/billpdf was retired; the LAWS document
# service (api.legmt.gov/docs) still serves every version PDF for 1999-2023.
# Usage (from the repo root): Rscript --no-init-file text/state-scrapers/mt_download.R [targets.csv]
# targets.csv needs a UUID column; default is every 2001-2009 MT bill in ERC.

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(glue)
library(fs)

TEXT_OUTPUT_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/montana'
dir_create(TEXT_OUTPUT_PATH)

# Regular sessions only: legislature ordinal and LAWS session id
sessions <- tribble(
  ~year, ~ordinal, ~session_id,
  1999, 56, 19991,
  2001, 57, 20011,
  2003, 58, 20031,
  2005, 59, 20051,
  2007, 60, 20071,
  2009, 61, 20091
)

api_get <- function(url) {
  Sys.sleep(1)
  request(url) |>
    req_user_agent("Mozilla/5.0 (compatible; bill-text-research)") |>
    req_retry(max_tries = 4, backoff = \(i) 5 * i) |>
    req_error(is_error = \(resp) FALSE) |>
    req_perform()
}

# Enrolled (_x) beats the highest numbered reprint
pick_version <- function(file_names) {
  if (any(str_detect(file_names, "_x\\.pdf$"))) return(str_subset(file_names, "_x\\.pdf$")[1])
  file_names[which.max(as.integer(str_extract(file_names, "(?<=_)\\d+(?=\\.pdf$)")))]
}

scrape_text <- function(UUID, ordinal, session_id, bill_type, bill_number) {
  message(UUID)
  resp <- api_get(glue(
    "https://api.legmt.gov/docs/v1/documents/getBillVersions?legislatureOrdinal={ordinal}",
    "&sessionOrdinal={session_id}&billType={bill_type}&billNumber={bill_number}"
  ))
  if (resp_status(resp) != 200) {
    message(glue("No versions for {UUID} - status code: {resp_status(resp)}"))
    return(NA_character_)
  }
  versions <- resp_body_json(resp)
  file_names <- map_chr(versions, "fileName")
  chosen <- versions[[match(pick_version(file_names), file_names)]]
  link <- keep(chosen$attributes, \(a) a$name == "DocumentLink")[[1]]$stringValue

  dir_create(glue("{TEXT_OUTPUT_PATH}/{UUID}"))
  dest <- glue("{TEXT_OUTPUT_PATH}/{UUID}/{chosen$fileName}")
  pdf <- api_get(link)
  if (resp_status(pdf) != 200 || !str_detect(resp_header(pdf, "content-type"), "pdf")) {
    message(glue("Download failed for {UUID}"))
    return(NA_character_)
  }
  tmp <- str_c(dest, ".part")
  writeBin(resp_body_raw(pdf), tmp)
  file_move(tmp, dest)
  as.character(dest)
}

metadata <- readRDS("~/Desktop/GitHub/election-roll-call/bills/final/metadata.rds")
master <- metadata |>
  filter(STATE == "MT", YEAR %in% sessions$year) |>
  mutate(
    year = as.numeric(YEAR),
    bill_type = str_c(str_extract(str_remove(UUID, "^MT\\d{4}"), "^[A-Z]+"), "B"),
    bill_number = as.integer(str_extract(UUID, "\\d+$"))
  ) |>
  inner_join(sessions, by = "year") |>
  select(UUID, ordinal, session_id, bill_type, bill_number) |>
  distinct()

args <- commandArgs(trailingOnly = TRUE)
if (length(args)) master <- master |> filter(UUID %in% read_csv(args[1], show_col_types = FALSE)$UUID)

# LAWS file names; other pulls (LegiScan 2011+) share data/montana
laws_pdf <- "/[HS]B\\d{4}_(x|\\d+)\\.pdf$"

# Skip bills already holding a PDF
have_pdf <- dir_ls(TEXT_OUTPUT_PATH, recurse = TRUE, regexp = laws_pdf) |> dirname() |> basename()
master |>
  filter(!UUID %in% have_pdf) |>
  pmap(possibly(scrape_text, NA_character_))

tibble(file_path = dir_ls(TEXT_OUTPUT_PATH, recurse = TRUE, regexp = laws_pdf)) |>
  mutate(UUID = basename(dirname(file_path))) |>
  select(UUID, file_path) |>
  write_csv("text/state-scrapers/mt_bill_text_files.csv")
