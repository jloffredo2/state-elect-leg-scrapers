##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Download OK Text
## Date: December 2026
## Author: Joe Loffredo
##################################################

# One PDF per bill from oklegislature.gov (BillInfo.aspx versions tab, cf_pdf/<biennium> <VER>/...):
# Enrolled if it exists, else the latest-dated version. LegiScan's OK state_links
# (webserver1.lsb.state.ok.us) are dead, so those bills come from here too.
# Targets: election-roll-call bills with no text (election_bill_text/targets_unr_ok.csv).

rm(list = ls())
gc()

library(tidyverse)
library(rvest)
library(glue)
library(fs)
library(httr)

TEXT_DIR <- "/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text"
TEXT_OUTPUT_PATH <- glue("{TEXT_DIR}/data/oklahoma")
UA <- user_agent("Mozilla/5.0 (compatible; research-bot)")

polite_get <- function(url) {
  Sys.sleep(1.5)
  RETRY("GET", URLencode(url), UA, timeout(60), times = 4, pause_base = 3, quiet = TRUE)
}

bill_code <- function(UUID) {
  parts <- str_match(UUID, "^OK([0-9]{4})([A-Z]+)([0-9]+)$")
  type <- case_match(parts[, 3], "H" ~ "HB", "S" ~ "SB", .default = parts[, 3])
  str_c(type, parts[, 4])
}

session_code <- function(year) str_c(str_pad(year %% 100, 2, pad = "0"), "00")

# Versions tab: link label, PDF URL and date
bill_info <- function(bill, year) {
  url <- glue("https://www.oklegislature.gov/BillInfo.aspx?Bill={bill}&Session={session_code(year)}")
  response <- polite_get(url)
  if (status_code(response) != 200) return(NULL)
  page <- read_html(content(response, "text", encoding = "UTF-8"))
  rows <- page |> html_elements("table[id$='tblVersions'] tr")
  versions <- tibble(
    label = map_chr(rows, \(r) html_element(r, "a") |> html_text2()),
    pdf_url = map_chr(rows, \(r) html_element(r, "a") |> html_attr("href")),
    date = map_chr(rows, \(r) html_elements(r, "td") |> html_text2() |> pluck(2, .default = NA))
  ) |>
    filter(!is.na(pdf_url), str_detect(pdf_url, "(?i)\\.pdf$"), !str_detect(label, "Report")) |>
    mutate(date = mdy(date, quiet = TRUE))
  list(
    display = page |> html_element("#ctl00_ContentPlaceHolder1_lblBillDisplay") |> html_text2(),
    page_title = page |> html_element("#ctl00_ContentPlaceHolder1_txtST") |> html_text2(),
    session_year = year,
    versions = versions
  )
}

pick_version <- function(versions) {
  versions |>
    mutate(
      enrolled = str_detect(label, "Enrolled"),
      stage = case_when(
        enrolled ~ 4,
        str_detect(label, "Engrossed") ~ 3,
        str_detect(label, "Floor|Committee|Substitute") ~ 2,
        str_detect(label, "Introduced") ~ 1,
        TRUE ~ 0
      )
    ) |>
    arrange(desc(enrolled), desc(date), desc(stage)) |>
    slice_head(n = 1)
}

scrape_text <- function(UUID, YEAR, ...) {
  message(UUID)
  bill <- bill_code(UUID)
  # Carried-over bills can sit under the biennium's other session year
  other_year <- if_else(YEAR %% 2 == 1, YEAR + 1, YEAR - 1)
  info <- bill_info(bill, YEAR)
  if (is.null(info) || nrow(info$versions) == 0) info <- bill_info(bill, other_year)
  if (is.null(info) || nrow(info$versions) == 0) {
    return(tibble(UUID, bill, status = "not_found"))
  }

  pick <- pick_version(info$versions)
  stem <- basename(pick$pdf_url) |> str_remove("(?i)\\.pdf$") |> str_replace_all(" ", "-")
  label <- str_remove_all(pick$label, "\\s*\\(final version\\)") |> str_replace_all("[^A-Za-z]+", "-") |>
    str_remove("-$")
  dest_file <- glue("{TEXT_OUTPUT_PATH}/{UUID}/{coalesce(as.character(pick$date), 'nodate')}_{label}_{stem}.pdf")

  out <- tibble(
    UUID, bill, display = info$display, session_year = info$session_year, page_title = info$page_title,
    version = pick$label, version_date = pick$date, n_versions = nrow(info$versions),
    pdf_url = pick$pdf_url, file_path = as.character(dest_file)
  )
  if (file_exists(dest_file)) return(mutate(out, status = "exists"))

  response <- polite_get(pick$pdf_url)
  if (status_code(response) != 200 || !str_detect(headers(response)$`content-type`, "pdf")) {
    return(mutate(out, status = str_c("pdf_http_", status_code(response))))
  }
  dir_create(path_dir(dest_file))
  tmp <- str_c(dest_file, ".tmp")
  writeBin(content(response, "raw"), tmp)
  file_move(tmp, dest_file)
  mutate(out, status = "downloaded")
}

targets <- read_csv(glue("{TEXT_DIR}/targets_unr_ok.csv"), show_col_types = FALSE)

bill_text_files <- targets |>
  select(UUID, YEAR) |>
  pmap(scrape_text) |>
  list_rbind()

tmp <- "text/state-scrapers/ok_bill_text_files.csv.tmp"
write_csv(bill_text_files, tmp, na = "")
file_move(tmp, "text/state-scrapers/ok_bill_text_files.csv")
