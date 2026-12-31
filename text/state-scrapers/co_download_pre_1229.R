##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Download CO Text (enacted bills, 2001-2009)
## Date: December 2026
## Author: Joe Loffredo
##################################################

# The 2001-2009 bill archive (leg.state.co.us/clics) sits behind a Cloudflare
# challenge, so enacted bills come from the Session Laws chapters that OLLS still
# hosts. Each year's Digest of Bills (State Publications Library) maps bill
# numbers to chapters. Bills that did not become law have no source here.
# Usage (from the repo root): Rscript --no-init-file text/state-scrapers/co_download.R [targets.csv]

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(glue)
library(fs)

TEXT_OUTPUT_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/colorado'
DIGEST_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/co_session_law_digests'
dir_create(DIGEST_PATH)

fetch <- function(url, dest) {
  Sys.sleep(1)
  resp <- request(url) |>
    req_user_agent("Mozilla/5.0 (compatible; bill-text-research)") |>
    req_retry(max_tries = 4, backoff = \(i) 5 * i) |>
    req_error(is_error = \(resp) FALSE) |>
    req_perform()
  if (resp_status(resp) != 200 || !str_detect(resp_header(resp, "content-type"), "pdf")) return(FALSE)
  tmp <- str_c(dest, ".part")
  writeBin(resp_body_raw(resp), tmp)
  file_move(tmp, dest)
  TRUE
}

pdf_text <- function(path) system2("pdftotext", c("-layout", shQuote(path), "-"), stdout = TRUE)

# Bill -> chapter rows from the Digest's tables of enacted House and Senate bills
digest_chapters <- function(year) {
  dest <- glue("{DIGEST_PATH}/digest_{year}.pdf")
  if (!file_exists(dest)) {
    fetch(glue("https://spl.cde.state.co.us/artemis/gaserials/ga61509internet/ga61509{year}internet.pdf"), dest)
  }
  lines <- pdf_text(dest)
  squished <- str_remove_all(str_to_upper(lines), "\\s")
  chamber <- case_when(
    str_detect(squished, "TABLEOFENACTEDHOUSEBILLS") ~ "H",
    str_detect(squished, "TABLEOFENACTEDSENATEBILLS") ~ "S",
    str_detect(squished, "^TABLEOF") ~ "other"
  )
  tibble(line = lines, chamber = chamber) |>
    fill(chamber) |>
    filter(chamber %in% c("H", "S")) |>
    # bill number first; chapter then digest page last on the row
    mutate(
      bill = str_match(line, "^\\s*(\\d{3,4})\\s")[, 2],
      chapter = str_match(line, "\\s(\\d{1,3})\\s+\\d{1,3}\\s*$")[, 2]
    ) |>
    filter(!is.na(bill), !is.na(chapter)) |>
    transmute(year, chamber, bill_number = as.integer(bill), chapter = as.integer(chapter)) |>
    distinct(year, chamber, bill_number, .keep_all = TRUE)
}

sl_url <- function(year, chapter) glue("https://content.leg.colorado.gov/sites/default/files/images/olls/{year}a_sl_{chapter}.pdf")

# "HOUSEBILL05-1149" style label, as printed at the head of each chapter
bill_label <- function(chamber, year, bill_number) {
  glue("{if_else(chamber == 'H', 'HOUSE', 'SENATE')}BILL{str_sub(year, 3, 4)}-{str_pad(bill_number, 3, pad = '0')}")
}

chapter_label <- function(path) {
  pdf_text(path) |> head(60) |> str_c(collapse = " ") |> str_remove_all("\\s") |>
    str_extract("(HOUSE|SENATE)BILL\\d{2}-\\d{3,4}")
}

# Years whose Digest has no conversion table (2001): read chapter heads in order
# until every wanted bill is found or chapters run out; heads are cached
scan_chapters <- function(year, wanted) {
  cache_file <- glue("{DIGEST_PATH}/chapter_heads_{year}.csv")
  heads <- if (file_exists(cache_file)) read_csv(cache_file, show_col_types = FALSE) else tibble(chapter = integer(), label = character())
  chapter <- max(c(0, heads$chapter)) + 1
  misses <- 0
  while (!all(wanted %in% heads$label) && misses < 5) {
    tmp <- file_temp(ext = "pdf")
    if (fetch(sl_url(year, chapter), tmp)) {
      heads <- add_row(heads, chapter = chapter, label = chapter_label(tmp))
      file_delete(tmp)
      misses <- 0
    } else {
      misses <- misses + 1
    }
    chapter <- chapter + 1
  }
  write_csv(heads, cache_file)
  heads
}

scrape_text <- function(UUID, year, chamber, bill_number, chapter) {
  message(UUID)
  dir_create(glue("{TEXT_OUTPUT_PATH}/{UUID}"))
  dest <- glue("{TEXT_OUTPUT_PATH}/{UUID}/{year}a_sl_{chapter}.pdf")
  if (!fetch(sl_url(year, chapter), dest)) {
    message(glue("No session law chapter for {UUID}"))
    return(NA_character_)
  }
  # The chapter must carry this bill's number, e.g. "HOUSE BILL 05-1149"
  label <- bill_label(chamber, year, bill_number)
  if (!identical(chapter_label(dest), as.character(label))) {
    message(glue("Chapter {chapter} is not {label}; moved aside"))
    file_move(dest, str_c(dest, ".mismatch"))
    return(NA_character_)
  }
  as.character(dest)
}

metadata <- readRDS("~/Desktop/GitHub/election-roll-call/bills/final/metadata.rds")
master <- metadata |>
  filter(STATE == "CO", str_detect(BILL_NUM, "^[HS]\\d{2}-\\d+$")) |>
  mutate(
    year = 2000 + as.integer(str_sub(BILL_NUM, 2, 3)),
    chamber = str_sub(BILL_NUM, 1, 1),
    bill_number = as.integer(str_extract(BILL_NUM, "\\d+$"))
  ) |>
  filter(year %in% 2001:2009) |>
  select(UUID, year, chamber, bill_number)

args <- commandArgs(trailingOnly = TRUE)
if (length(args)) master <- master |> filter(UUID %in% read_csv(args[1], show_col_types = FALSE)$UUID)

chapters <- map(unique(master$year), digest_chapters) |> list_rbind()
for (y in setdiff(unique(master$year), chapters$year)) {
  wanted <- master |> filter(year == y) |> mutate(label = bill_label(chamber, year, bill_number))
  scanned <- scan_chapters(y, wanted$label) |>
    inner_join(wanted, by = "label") |>
    select(year, chamber, bill_number, chapter)
  chapters <- bind_rows(chapters, scanned)
}

have_pdf <- dir_ls(TEXT_OUTPUT_PATH, recurse = TRUE, glob = "*.pdf") |> dirname() |> basename()
targets <- master |> inner_join(chapters, by = c("year", "chamber", "bill_number"))
message(nrow(targets), " of ", nrow(master), " bills have a session law chapter")
targets |>
  filter(!UUID %in% have_pdf) |>
  pmap(possibly(scrape_text, NA_character_))

tibble(file_path = dir_ls(TEXT_OUTPUT_PATH, recurse = TRUE, regexp = "a_sl_\\d+\\.pdf$")) |>
  mutate(UUID = basename(dirname(file_path))) |>
  select(UUID, file_path) |>
  write_csv("text/state-scrapers/co_bill_text_files.csv")
