##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Download MA Text
## Date: June 2025
## Author: Joe Loffredo
##################################################

rm(list = ls())
gc()

library(tidyverse)
library(rvest)
library(glue)
library(fs)
library(polite)
library(httr)
library(furrr)

plan(multisession, workers = 11)

build_url <- function(session, bill_number) {
  glue("https://malegislature.gov/Bills/{session}/{bill_number}")
}

wayback_pdf <- function(url, pdf_file, out_file) {
  avail <- httr::GET("https://archive.org/wayback/available", query = list(url = url)) |> httr::content()
  snap <- avail$archived_snapshots$closest$url
  if (is.null(snap)) return(invisible(NULL))
  snap <- str_replace(snap, "/web/(\\d+)/", "/web/\\1id_/")
  httr::GET(snap, httr::write_disk(pdf_file, overwrite = TRUE), httr::user_agent("academic research on state election bills"))
  text <- system2("pdftotext", c("-enc", "UTF-8", shQuote(pdf_file), "-"), stdout = TRUE)
  if (sum(str_count(text, "[A-Za-z]{2,}")) >= 60) write_lines(text, out_file)
}

scrape_text <- function(UUID, session, bill_number) {
  message(UUID)
  TEXT_OUTPUT_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/massachusetts'
  
  url <- build_url(session, bill_number)
  response <- httr::GET(url, config = httr::config(ssl_verifypeer = FALSE))
  
  if(response$status_code != 200){
    message(url)
    message(glue("Failed to fetch {UUID} - status code: {response$status_code}"))
    return(NULL)
  } else{
    
    page_text <- httr::content(response, "text")
    page <- read_html(page_text)
    
    text_link <- page |> html_nodes("a") |> html_attr("href") |> str_subset("/Text")
    if(!is_empty(text_link)){
      dir_create(glue("{TEXT_OUTPUT_PATH}/{UUID}"))
      text_link <- glue("https://malegislature.gov{text_link}")
      
      text <- read_html(text_link) |> 
        html_nodes("body") |> 
        html_text() |> 
        paste(collapse = "\n") |>
        str_trim() |>
        str_squish()
      
      out_file <- glue("{TEXT_OUTPUT_PATH}/{UUID}/{UUID}_html.txt")
      write_lines(text, out_file)
      # Some 2011-12 texts are a stub pointing to a retired mass.gov PDF; take it from the Wayback Machine
      old_pdf <- str_extract(text, "http://www\\.mass\\.gov/legis/\\S+?\\.pdf")
      if (!is.na(old_pdf)) wayback_pdf(old_pdf, glue("{TEXT_OUTPUT_PATH}/{UUID}/{UUID}.pdf"), out_file)
    }
  }
}

vrleg_master_file <- readRDS("~/Desktop/GitHub/election-roll-call/bills/vrleg_master_file.rds")
master <- vrleg_master_file |> 
  filter(STATE == 'MA' & YEAR %in% c(2009:2014)) |>
  mutate(
    bill_id = str_remove_all(UUID, "MA"),
    year = str_extract(bill_id, "^[0-9]{4}"),
    session = case_match(
      year,
      "2009" ~ "186",
      "2010" ~ "186",
      "2011" ~ "187",
      "2012" ~ "187",
      "2013" ~ "188",
      "2014" ~ "188",
    ), 
    bill_type = str_extract(bill_id, "[A-Z]+"),
    bill_number = str_extract(bill_id, "[0-9]+$"),
    bill_number = glue("{bill_type}{bill_number}")
  ) |>
  select(UUID, session, bill_number)

master |>
  filter(!(UUID %in% list.files(path = "/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/massachusetts"))) |>
  future_pmap(scrape_text)
