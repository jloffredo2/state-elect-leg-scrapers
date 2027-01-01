##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape AZ Bill Text
## Date: May 2025 (deterministic parse, targeted pulls: Dec 2026)
## Author: Joe Loffredo
##################################################

## Usage (from the repo root; --no-init-file skips the renv autoloader):
##   Rscript --no-init-file AZ/code/download_text.R                all bills in AZ/output/bill_metadata
##   Rscript --no-init-file AZ/code/download_text.R fetch <csv>    UUID, bill_number, year[, document_id]
##   Rscript --no-init-file AZ/code/download_text.R refetch <csv>  same, overwriting bills that have text
##   Rscript --no-init-file AZ/code/download_text.R reparse <csv>  UUID: rebuild _html.txt from saved raw .txt
## Raw files saved before Dec 2026 repeat nested <p> text (pre-2000 pages); refetch those, don't reparse.
## _html.txt is parsed here; this replaces the LLM pass (scrape_text_claude.py), which left code,
## fences and unrelated text in some files.

rm(list = ls())
gc()

library(tidyverse)
library(jsonlite)
library(rvest)
library(xml2)
library(glue)
library(fs)
library(pdftools)

TEXT_OUTPUT_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/arizona'
USER_AGENT <- httr::user_agent("Mozilla/5.0 (research bill-text collector)")

get_with_retry <- function(url, tries = 4){
  for (i in seq_len(tries)) {
    resp <- tryCatch(httr::GET(url, USER_AGENT, httr::timeout(90)), error = \(e) NULL)
    if (!is.null(resp) && httr::status_code(resp) == 200) {
      Sys.sleep(1)
      return(resp)
    }
    Sys.sleep(3 * i)
  }
  stop(glue("failed: {url}"))
}

write_atomic <- function(text, path){
  tmp <- str_c(path, ".tmp")
  writeLines(text, tmp)
  file_move(tmp, path)
}

# Parse ----
## Inserted: <added>, span.UP, blue font; deleted: <stricken>, span.O, red font, <s>/<strike>.
## Other tags are dropped; one line per <p>.
html_to_text <- function(page){
  xml_remove(xml_find_all(page, "//span[contains(translate(@style, ' ', ''), 'display:none')]"))
  ins <- xml_find_all(page, "//added | //span[@class='UP'] | //font[translate(@color, 'blue', 'BLUE')='BLUE']")
  del <- xml_find_all(page, "//stricken | //span[@class='O'] | //font[translate(@color, 'red', 'RED')='RED'] | //s | //strike")
  xml_name(ins) <- "insmark"
  xml_name(del) <- "delmark"

  paras <- html_nodes(page, xpath = "//p[not(ancestor::p)]")
  if (length(paras) == 0) paras <- html_nodes(page, "body")
  paras |>
    as.character() |>
    str_replace_all(c(
      "<insmark[^>]*>" = "\uE000", "</insmark>" = "\uE001",
      "<delmark[^>]*>" = "\uE002", "</delmark>" = "\uE003",
      "<br[^>]*>" = " "
    )) |>
    str_remove_all("<[^>]+>") |>
    str_c(collapse = "\uE010") |>
    (\(x) html_text(read_html(str_c("<p>", x, "</p>"))))() |>
    str_split_1("\uE010") |>
    str_squish() |>
    str_replace_all(c(
      "\uE000\\s*\uE001" = "", "\uE002\\s*\uE003" = "",
      "\uE000" = '<u class="amendmentInsertedText">', "\uE001" = "</u>",
      "\uE002" = '<strike class="amendmentDeletedText">', "\uE003" = "</strike>"
    )) |>
    discard(\(x) x == "") |>
    str_c(collapse = "\n")
}

# Links ----
session_ids <- read_json("AZ/code/arizona_session_ids.json", simplifyVector = TRUE) |>
  filter(Code %in% c("1R", "2R")) |>
  mutate(year = str_extract(Name, "^[0-9]{4}"))

lookup_document_id <- function(bill_number, year){
  session_id <- session_ids$SessionId[session_ids$year == year]
  resp <- get_with_retry(glue("https://apps.azleg.gov/api/Bill/?billNumber={bill_number}&sessionId={session_id}"))
  as.character(httr::content(resp, as = "parsed")$BillId %||% NA)
}

retrieve_document_links <- function(document_id){
  document_listing <- httr::content(
    get_with_retry(glue("https://apps.azleg.gov/api/DocType/?billStatusId={document_id}")),
    as = "parsed"
  )
  map_dfr(document_listing, function(group) {
    map_dfr(group$Documents, function(doc) {
      tibble(
        DocumentGroupName = group$DocumentGroupName,
        DocumentName = doc$DocumentName,
        PdfPath = doc$PdfPath %||% NA_character_,
        HtmlPath = doc$HtmlPath %||% NA_character_
      )
    })
  }) |>
    filter(DocumentGroupName == 'Bill Versions') |>
    mutate(DocumentName = str_remove(DocumentName, " Version.*$")) |>
    select(version = DocumentName, link = HtmlPath, pdf = PdfPath)
}

has_text <- function(UUID){
  files <- dir_ls(glue("{TEXT_OUTPUT_PATH}/{UUID}"), regexp = "_html\\.txt$", fail = FALSE)
  any(file_size(files) > 100)
}

scrape_text <- function(UUID, document_id, force = FALSE){
  if (!force && dir_exists(glue("{TEXT_OUTPUT_PATH}/{UUID}")) && has_text(UUID)) return(NULL)
  message(UUID)

  text_links <- tryCatch(
    retrieve_document_links(document_id),
    error = function(e) {
      message(glue("Error retrieving document links for {UUID}: {e$message}"))
      return(NULL)
    })
  if (is.null(text_links) || nrow(text_links) == 0) {
    message(glue("No bill versions for {UUID}"))
    return(NULL)
  }

  dir_create(glue("{TEXT_OUTPUT_PATH}/{UUID}"))
  text_links |>
    pwalk(function(link, version, pdf) {
      if (!is.na(link)) {
        page <- read_html(httr::content(get_with_retry(link), as = "raw"))
        # Old pages nest <p>; all p nodes would repeat the text
        raw <- page |> html_nodes(xpath = "//p[not(ancestor::p)]") |> as.character() |> paste(collapse = "\n") |> str_trim() |> str_squish()
        text <- html_to_text(read_html(raw))
        file_name <- basename(link) |> str_remove("\\.htm.*$")
      } else {
        # No HTML version: text layer of the PDF
        pdf_file <- file_temp(ext = "pdf")
        writeBin(httr::content(get_with_retry(str_c("https://apps.azleg.gov", pdf)), as = "raw"), pdf_file)
        raw <- pdf_text(pdf_file) |> str_c(collapse = "\n")
        text <- str_squish(str_split_1(raw, "\n")) |> discard(\(x) x == "") |> str_c(collapse = "\n")
        file_name <- str_c(str_to_lower(str_remove(UUID, "^AZ[0-9]{4}")), "_", basename(pdf))
      }
      write_atomic(raw, glue("{TEXT_OUTPUT_PATH}/{UUID}/{file_name}_{version}.txt"))
      write_atomic(text, glue("{TEXT_OUTPUT_PATH}/{UUID}/{file_name}_{version}_html.txt"))
    })
}

reparse_text <- function(UUID){
  raw_files <- dir_ls(glue("{TEXT_OUTPUT_PATH}/{UUID}"), regexp = "\\.txt$") |>
    discard(\(f) str_detect(f, "_html\\.txt$"))
  walk(raw_files, function(f) {
    text <- html_to_text(read_html(read_file(f)))
    write_atomic(text, str_replace(f, "\\.txt$", "_html.txt"))
  })
}

# Run ----
args <- commandArgs(trailingOnly = TRUE)

if (length(args) == 2 && args[1] == "wayback") {
  # 1995-96 (42nd Legislature) survives only as Internet Archive copies of azleg.state.az.us;
  # csv: UUID, version, link (web.archive.org/web/<timestamp>id_/<url>)
  links <- read_csv(args[2], col_types = cols(.default = "c"))
  pwalk(links, function(UUID, version, link) {
    file_name <- basename(link) |> str_remove("\\.htm.*$")
    out <- glue("{TEXT_OUTPUT_PATH}/{UUID}/{file_name}_{version}.txt")
    if (file_exists(out)) return(NULL)
    Sys.sleep(4)
    page <- httr::GET(link, USER_AGENT, httr::timeout(120))
    if (httr::status_code(page) %in% c(403, 429)) stop("the archive refused")
    if (httr::status_code(page) != 200) return(message(glue("{UUID} {file_name}: {httr::status_code(page)}")))
    dir_create(path_dir(out))
    writeBin(httr::content(page, as = "raw"), out)
  })
  walk(unique(links$UUID[dir_exists(glue("{TEXT_OUTPUT_PATH}/{links$UUID}"))]), reparse_text)
} else if (length(args) == 2 && args[1] == "reparse") {
  read_csv(args[2], col_types = cols(.default = "c"))$UUID |> walk(reparse_text)
} else if (length(args) == 2 && args[1] %in% c("fetch", "refetch")) {
  targets <- read_csv(args[2], col_types = cols(.default = "c"))
  if (!"document_id" %in% names(targets)) targets$document_id <- NA_character_
  targets |>
    mutate(document_id = pmap_chr(list(document_id, bill_number, year), \(d, b, y) if (is.na(d)) lookup_document_id(b, y) else d)) |>
    filter(!is.na(document_id)) |>
    select(UUID, document_id) |>
    pwalk(scrape_text, force = args[1] == "refetch")
} else {
  bills <- list.files(path = "AZ/output/bill_metadata/", pattern = "*.json", full.names = TRUE) |>
    map_df(~ {
      json <- fromJSON(.x)
      json[map_lgl(json, is.null)] <- NA
      as_tibble(json)
    })

  bills |>
    mutate(document_id = basename(state_url) |> str_remove("\\?SessionId=[0-9]{1,3}$")) |>
    select(UUID = uuid, document_id) |>
    pwalk(scrape_text)
}

data.frame(
  file_path = list.files(path = TEXT_OUTPUT_PATH, pattern = "*.txt", full.names = TRUE, recursive = TRUE)) |>
  mutate(UUID = str_remove(file_path, basename(file_path)) |> basename()) |>
  select(UUID, file_path) |>
  write_csv("AZ/output/az_bill_text_files.csv")
