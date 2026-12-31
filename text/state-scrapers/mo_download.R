##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Download MO Text
## Date: June 2025
## Author: Joe Loffredo
##################################################

rm(list = ls())
gc()

library(tidyverse)
library(rvest)
library(glue)
library(fs)

# Optional CSV with a UUID column limits the run to those bills
args <- commandArgs(trailingOnly = TRUE)

mo_senate_links <- read_csv("text/state-scrapers/mo_senate_links.csv")

build_url <- function(chamber, session, bill_number){
  if(chamber == "H"){
    glue("https://house.mo.gov/BillContent.aspx?bill={bill_number}&year={session}&code=R&style=new")
  } else {
    session <- str_sub(session, 3, 4)
    
    mo_senate_links |>
      filter(session_id == session, bill_id == bill_number) |>
      pull(url)
  }
}

# Before 2004 the House bill pages list no documents; the PDFs sit at
# billtracking/bills<yy>/billpdf/<stage>/HB<nnnn><stage letter>.PDF (truly agreed, perfected, committee, introduced)
old_house_pdf <- function(UUID, session, bill_number, out_dir){
  yy <- str_sub(session, 3, 4)
  num <- str_pad(str_extract(bill_number, "\\d+"), 4, pad = "0")
  prefix <- str_extract(bill_number, "^[A-Z]+")
  for (stage in c("truly" = "T", "perf" = "P", "commit" = "C", "intro" = "I") |> imap_chr(\(l, d) str_c(d, "/", prefix, num, l))) {
    url <- glue("https://documents.house.mo.gov/billtracking/bills{yy}/billpdf/{stage}.PDF")
    Sys.sleep(1)
    response <- httr::GET(url, config = httr::config(ssl_verifypeer = FALSE))
    # Missing files come back as a 200 HTML error page
    if (response$status_code == 200 && str_detect(httr::headers(response)$`content-type`, "pdf")) {
      dir_create(glue("{out_dir}/{UUID}"))
      dest <- glue("{out_dir}/{UUID}/{basename(stage)}.PDF")
      writeBin(httr::content(response, "raw"), str_c(dest, ".part"))
      file.rename(str_c(dest, ".part"), dest)
      return(dest)
    }
  }
  message(glue("No PDF for {UUID}"))
  NULL
}

# Before 2004 the Senate has no BTS_Web pages; {yy}info/billtext/{bill}.htm lists each version's
# PDF at {yy}info/pdf-bill/{stage}/{bill}.pdf, latest last
old_senate_pdf <- function(UUID, session, bill_number, out_dir){
  yy <- str_sub(session, 3, 4)
  # page names pad the number to three digits (SB028)
  page_name <- str_c(str_extract(bill_number, "^[A-Z]+"), str_pad(str_extract(bill_number, "\\d+"), 3, pad = "0"))
  Sys.sleep(1.2)
  page <- read_html(glue("https://www.senate.mo.gov/{yy}info/billtext/{page_name}.htm"))
  pdfs <- page |> html_nodes("a") |> html_attr("href") |> str_squish() |> str_subset("pdf-bill/.*\\.pdf$")
  if (is_empty(pdfs)) {
    message(glue("No PDF for {UUID}"))
    return(NULL)
  }
  url <- url_absolute(tail(pdfs, 1), "https://www.senate.mo.gov/")
  dir_create(glue("{out_dir}/{UUID}"))
  dest <- glue("{out_dir}/{UUID}/{str_extract(url, '(?<=pdf-bill/)[a-z]+')}_{basename(url)}")
  Sys.sleep(1.2)
  download.file(url, str_c(dest, ".part"), mode = "wb", quiet = TRUE)
  file.rename(str_c(dest, ".part"), dest)
  dest
}

scrape_text <- function(UUID, chamber, session, bill_number){
  message(UUID)
  
  TEXT_OUTPUT_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/missouri'
  if (chamber == "H" && as.integer(session) < 2004) return(old_house_pdf(UUID, session, bill_number, TEXT_OUTPUT_PATH))
  if (chamber == "S" && as.integer(session) < 2004) return(old_senate_pdf(UUID, session, bill_number, TEXT_OUTPUT_PATH))

  url <- build_url(chamber, session, bill_number)
  response <- httr::GET(url, config = httr::config(ssl_verifypeer = FALSE, followlocation = TRUE))
  
  if(response$status_code != 200){
    message(url)
    message(glue("Failed to fetch {UUID} - status code: {response$status_code}"))
    return(NULL)
  } else{
    page_text <- httr::content(response, "text")
    page <- read_html(page_text)
    
    if(chamber == 'H'){
      text_link <- page |> html_nodes("a") |> html_attr("href") |> str_subset("billspdf")
      
      if(!is_empty(text_link)){
        dir_create(glue("{TEXT_OUTPUT_PATH}/{UUID}"))
        text_link <- tail(text_link,1)
        
        file_name <- basename(text_link)
        download.file(text_link, destfile = glue("{TEXT_OUTPUT_PATH}/{UUID}/{file_name}"), mode = "wb")
      }
    } else{
      link <- page |> html_nodes("#hlFullBillText") |> html_attr("href")
      
      text_link <- read_html(link) |> html_nodes("a") |> html_attr("href") |> str_subset("pdf-bill")
      
      if(!is_empty(text_link)){
        dir_create(glue("{TEXT_OUTPUT_PATH}/{UUID}"))
        text_link <- tail(text_link,1)
        
        file_name <- basename(text_link)
        download.file(text_link, destfile = glue("{TEXT_OUTPUT_PATH}/{UUID}/{file_name}"), mode = "wb")
      }
    }
  }
}

vrleg_master_file <- readRDS("~/Desktop/GitHub/election-roll-call/bills/vrleg_master_file.rds")
master <- vrleg_master_file |> 
  filter(STATE == 'MO' & (YEAR %in% c(2001:2010) | YEAR %in% c(2011:2014) & is.na(ls_bill_id))) |>
  mutate(
    bill_id = str_remove_all(UUID, "MO"),
    year = str_extract(bill_id, "^[0-9]{4}"),
    bill_type = str_extract(bill_id, "[A-Z]+"),
    bill_type = case_match(
      bill_type,
      "H" ~ "HB",
      "S" ~ "SB",
      "SJRR" ~ "SJR",
      "HJRR" ~ "HJR",
      .default = bill_type
    ),
    bill_number = str_extract(bill_id, "[0-9]+$"),
    bill_number = glue("{bill_type}{bill_number}"),
    chamber = ifelse(str_detect(bill_type, "H"), "H", "S")
  ) |>
  select(UUID, chamber, session = year, bill_number)

if (length(args)) master <- master |> filter(UUID %in% read_csv(args[1], show_col_types = FALSE)$UUID)

master |>
  filter(!(UUID %in% list.files(path = "/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/missouri"))) |>
  pmap(possibly(scrape_text, NULL))

bill_text_files <- data.frame(
  file_path = list.files(path = "/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/missouri", pattern = "\\.(pdf|PDF)$", full.names = TRUE, recursive = TRUE)) |>
  mutate(
    file_name = basename(file_path),
    UUID = str_remove(file_path, file_name) |> basename()) |>
  select(UUID, file_path) |>
  write_csv("text/state-scrapers/mo_bill_text_files.csv")
