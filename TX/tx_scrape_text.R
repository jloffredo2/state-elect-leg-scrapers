##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape TX Bill Text
## Date: February 2025
## Author: Joe Loffredo
##################################################

rm(list = ls())
gc()

library(tidyverse)
library(rvest)
library(httr2)
library(furrr)
library(future)
library(glue)
library(fs)
library(googlesheets4)

plan(multisession, workers = 11)
UA <- "Mozilla/5.0 (compatible; research-scraper)"

# Functions
clean_html <- function(html_content) {
  html_content <- str_replace_all(html_content, "<p[^>]*>", " ")
  html_content <- str_replace_all(html_content, "</p>", " ")
  html_content <- str_replace_all(html_content, "<div[^>]*>", " ")
  html_content <- str_replace_all(html_content, "</div>", " ")
  html_content <- str_replace_all(html_content, "<a[^>]*>", " ")
  html_content <- str_replace_all(html_content, "</a>", " ")
  html_content <- str_replace_all(html_content, "<span[^>]*>", " ")
  html_content <- str_replace_all(html_content, "</span>", " ")
  html_content <- str_replace_all(html_content, "<b[^>]*>", " ")
  html_content <- str_replace_all(html_content, "</b>", " ")
  html_content <- str_replace_all(html_content, "<i[^>]*>", " ")
  html_content <- str_replace_all(html_content, "</i>", " ")
  html_content <- str_replace_all(html_content, "<td[^>]*>", " ")
  html_content <- str_replace_all(html_content, "<meta[^>]*>", " ")
  html_content <- str_replace_all(html_content, "</td>", " ")
  html_content <- str_replace_all(html_content, "</tr>", " ")
  html_content <- str_replace_all(html_content, "<tr[^>]*>", " ")
  html_content <- str_replace_all(html_content, "\\s+", " ")
  html_content <- str_replace_all(html_content, "<center[^>]*>", " ")
  html_content <- str_replace_all(html_content, "</center[^>]*>", " ")
  html_content <- str_replace_all(html_content, "<table[^>]*>", " ")
  html_content <- str_replace_all(html_content, "</table[^>]*>", " ")
  html_content <- str_replace_all(html_content, "\\[", " ")
  html_content <- str_replace_all(html_content, "\\]", " ")
  html_content <- str_replace_all(html_content, "</u> <u>", " ")
  html_content <- str_replace_all(html_content, "</u><u>", " ")
  html_content <- str_replace_all(html_content, '<u>', '<u class="amendmentInsertedText">')
  html_content <- str_replace_all(html_content, '<s>', '<strike class="amendmentDeletedText">')
  html_content <- str_replace_all(html_content, '</s>', '</strike>')
  html_content <- str_replace_all(html_content, ' </pre>', ' ')

  html_content <- str_trim(html_content)
  return(html_content)
}
# Use state website to see all text versions
retrieve_file_names <- function(session, bill_id){
  bill_id <- str_replace_all(bill_id, " ", "")
  url <- glue("https://capitol.texas.gov/BillLookup/Text.aspx?LegSess={session}&Bill={bill_id}")
  Sys.sleep(1)
  html <- request(url) |> req_user_agent(UA) |> req_retry(max_tries = 4) |> req_perform() |> resp_body_html()
  # Links are now absolute https URLs
  html |> html_elements("a") |> html_attr("href") |> str_subset("billtext/html") |> url_absolute(url) |> unique()
}

# The FTP route needed the unmaintained threadr package; capitol.texas.gov/tlodocs serves the same files
get_file_path <- function(session, bill_id){
  retrieve_file_names(session, bill_id)
}

# Download html files
download_bill_text <- function(UUID, file_path){
  TEXT_OUTPUT_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/texas'

  dir_create(glue("{TEXT_OUTPUT_PATH}/{UUID}"))
  file_name <- basename(file_path) |> str_remove("(?i)\\.htm$")
  raw_dest_file <- glue("{TEXT_OUTPUT_PATH}/{UUID}/{file_name}_raw.htm")
  tmp <- glue("{raw_dest_file}.tmp")

  Sys.sleep(1)
  request(file_path) |> req_user_agent(UA) |> req_retry(max_tries = 4) |> req_perform(path = tmp)
  file_move(tmp, raw_dest_file)
  message(glue("Downloaded: {file_path}"))

  return(raw_dest_file)
}

process_bill_text <- function(UUID, session, file_path){
  TEXT_OUTPUT_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/texas'
  
  file_name <- basename(file_path) |> str_replace_all(c("_raw.htm$" = "", "_raw.HTM$"=""))
  processed_html_dest_file <- glue("{TEXT_OUTPUT_PATH}/{UUID}/{file_name}_html.txt")
  processed_plain_dest_file <- glue("{TEXT_OUTPUT_PATH}/{UUID}/{file_name}_plain.txt")
  
  # 80R+ files are undeclared Latin-1; current libxml2 reads them as UTF-8 and garbles the non-breaking spaces
  raw_bytes <- readBin(file_path, "raw", file_size(file_path))
  html <- read_html(file_path, encoding = if (validUTF8(rawToChar(raw_bytes))) "UTF-8" else "windows-1252")
  
  # 74R-79R files are a single <pre> block with no layout tables
  if(session %in% c("74R","75R","76R","77R") || length(html_elements(html, "table")) < 2){
    html_format <- html |> html_element("pre") |> as.character() |> str_replace_all(c("\n[0-9]{1,3}-[0-9]{1,3}"=" ","\n [0-9]{1,3}-[0-9]{1,3}"=" ")) |> clean_html() |> str_trim() |> str_squish()
    raw_bill_text <- html |> html_element("pre") |> html_text() |> str_trim() |> str_squish()
  } else{
    html_format <- (html |> html_elements("table"))[2] |> as.character() |> clean_html() |> str_trim() |> str_squish()
    raw_bill_text <- (html |> html_elements("table"))[2] |> html_text() |> str_trim() |> str_squish()
  }
  
  # Write via temp file + rename
  write_atomic <- function(text, dest) {
    tmp <- glue("{dest}.tmp")
    writeLines(text, tmp)
    file_move(tmp, dest)
  }
  message("Writing plain text file: ", processed_plain_dest_file)
  write_atomic(raw_bill_text, processed_plain_dest_file)

  message("Writing HTML format text file: ", processed_html_dest_file)
  write_atomic(html_format, processed_html_dest_file)
}

scrape_text <- function(UUID, session = NA, bill_number = NA){
  year <- str_extract(UUID, "[0-9]{4}")
  
  if(is.na(session)){
    session <- case_match(
      year,
      "2024" ~ "88R",
      "2023" ~ "88R",
      "2022" ~ "87R",
      "2021" ~ "87R",
      "2020" ~ "86R",
      "2019" ~ "86R",
      "2018" ~ "85R",
      "2017" ~ "85R",
      "2016" ~ "84R",
      "2015" ~ "84R",
      "2014" ~ "83R",
      "2013" ~ "83R",
      "2012" ~ "82R",
      "2011" ~ "82R",
      "2010" ~ "81R",
      "2009" ~ "81R",
      "2008" ~ "80R",
      "2007" ~ "80R",
      "2006" ~ "79R",
      "2005" ~ "79R",
      "2004" ~ "78R",
      "2003" ~ "78R",
      "2002" ~ "77R",
      "2001" ~ "77R",
      "2000" ~ "76R",
      "1999" ~ "76R",
      "1998" ~ "75R",
      "1997" ~ "75R",
      "1996" ~ "74R",
      "1995" ~ "74R"
    )
  }
  
  if(is.na(bill_number)){
    bill_number <- str_remove_all(UUID, "^TX[0-9]{4}")
    bill_number <- case_when(
      str_detect(bill_number, "^S[0-9]") ~ glue("SB {str_remove(bill_number, 'S')}"),
      str_detect(bill_number, "^H[0-9]") ~ glue("HB {str_remove(bill_number, 'H')}"),
      TRUE ~ glue("{str_extract(bill_number, '^[A-Z]+')} {str_extract(bill_number, '[0-9]+')}")
    ) 
  }
  
  text_files <- get_file_path(session, bill_number)
  # Download text files
  downloaded_files <- sapply(text_files, function(file){download_bill_text(UUID, file)}) |> as.character()
  
  # Process text files
  processed_files <- lapply(downloaded_files, function(file){process_bill_text(UUID, session, file)})
  
}

# Build list of UUIDs
vrleg_master_file <- readRDS("~/Desktop/GitHub/election-roll-call/bills/vrleg_master_file.rds")
gs_tx_list <- googlesheets4::read_sheet('1k2BT8QfSLm47n_vTf6yDoaoeq0zxDyXQ9ExGTSw7M_c') |> janitor::clean_names()

gs_tx_list <- gs_tx_list |> 
  mutate(
    bill_type = str_extract(bill_number, "^[A-Z]+"),
    bill_number_formatted = str_extract(bill_number, "[0-9]+$"),
    bill_type = case_match(
      bill_type,
      "SB" ~ "S",
      "HB" ~ "H",
      .default = bill_type
    ),
    year = case_match(
      session,
      "74R" ~ "1995",
      "74R" ~ "1996",
      "75R" ~ "1997",
      "75R" ~ "1998",
      "76R" ~ "1999",
      "76R" ~ "2000"
    ),
    UUID = glue("TX{year}{bill_type}{bill_number_formatted}")
  ) |> pull(UUID)

tx_master <- vrleg_master_file |> filter(STATE == 'TX' & YEAR %in% c(1995:2014)) |> pull(UUID)

already_processed <- dir_ls('/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/texas') |> basename()
bills_to_process <- c(gs_tx_list, tx_master) |> unique() |> setdiff(already_processed)

future_map(bills_to_process, scrape_text)
