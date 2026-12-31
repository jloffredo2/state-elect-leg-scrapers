##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Download GA files
## Date: May 2025
## Author: Joe Loffredo
##################################################

rm(list = ls())
gc()

library(tidyverse)
library(glue)
library(fs)

TEXT_OUTPUT_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/georgia'

ga_bill_links <- read_csv("GA/output/ga_bill_text_links.csv", col_types = cols(.default = "c")) |>
  mutate(text_version = as.integer(text_version))

# Latest full text per bill: floor amendments and AM documents are amendment sheets, not the bill
ga_bill_links <- ga_bill_links |>
  filter(!str_detect(coalesce(description, ""), regex("^AM |floor amend|flr amend|^SCSFA to", ignore_case = TRUE))) |>
  group_by(uuid) |>
  slice_max(order_by = text_version, n = 1, with_ties = FALSE) |>
  ungroup()

download_file <- function(uuid, text_url, text_version, ...){
  dir_create(glue("{TEXT_OUTPUT_PATH}/{uuid}"))
  dest_file_path <- glue("{TEXT_OUTPUT_PATH}/{uuid}/{uuid}_{text_version}.pdf")
  if (file_exists(dest_file_path)) return(dest_file_path)

  message(uuid)
  Sys.sleep(1)
  tryCatch({
    download.file(text_url, str_c(dest_file_path, ".tmp"), quiet = TRUE, mode = "wb")
    file_move(str_c(dest_file_path, ".tmp"), dest_file_path)
  }, error = function(e) {
    message(glue("Error downloading {text_url}: {e$message}"))
  })

  return(dest_file_path)
}

# Bills with no transcript yet: text-layer PDFs go through pdftotext (line numbers dropped); scanned
# ones are left for text/scrape_text_claude.py
extract_text <- function(pdf_path) {
  out <- str_replace(pdf_path, "\\.pdf$", "_html.txt")
  have_txt <- dir_ls(path_dir(pdf_path), glob = "*_html.txt") |> keep(\(f) file_size(f) > 100)
  if (!file_exists(pdf_path) || length(have_txt)) return(invisible())
  txt <- system2("pdftotext", c("-enc", "UTF-8", shQuote(pdf_path), "-"), stdout = TRUE) |>
    str_subset("^\\s*\\d{1,3}\\s*$", negate = TRUE) |>
    str_c(collapse = "\n")
  if (str_count(txt, "[A-Za-z]{2,}") < 60) return(invisible())
  write_file(txt, str_c(out, ".tmp"))
  file_move(str_c(out, ".tmp"), out)
}

ga_bill_links <- ga_bill_links |> mutate(pdf_path = pmap_chr(pick(everything()), download_file))
walk(ga_bill_links$pdf_path, extract_text)

write_csv(ga_bill_links, 'GA/output/ga_bill_text_links.csv.tmp')
file_move('GA/output/ga_bill_text_links.csv.tmp', 'GA/output/ga_bill_text_links.csv')
