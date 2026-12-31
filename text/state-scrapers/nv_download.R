##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Download NV Text
## Date: June 2025
## Author: Joe Loffredo
##################################################

rm(list = ls())
gc()

library(tidyverse)
library(rvest)
library(glue)
library(fs)

nv_bill_links <- read_csv('text/state-scrapers/nv_bill_ids.csv')
# Optional CSV with a UUID column limits the run to those bills
args <- commandArgs(trailingOnly = TRUE)

scrape_text <- function(UUID, session, bill_number){
  message(UUID)
  
  TEXT_OUTPUT_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/nevada'
  
  url <- nv_bill_links |> filter(session_id == session & bill_id == bill_number) |> pull(link)
  if(!is_empty(url)){
    Sys.sleep(1)
    response <- httr::GET(url, config = httr::config(ssl_verifypeer = FALSE, followlocation = TRUE))
    
    if(response$status_code != 200){
      message(url)
      message(glue("Failed to fetch {UUID} - status code: {response$status_code}"))
      return(NULL)
    } else{
      page_text <- httr::content(response, "text")
      page <- read_html(page_text)
      
      text_links <- page |> 
        html_nodes("a") |> 
        html_attr("href") |> 
        str_subset("Bills|bills") |> 
        # 1999 also has Word-exported HTML that keeps the insert/delete colours
        str_subset(if_else(session == "70th1999", "(pdf|html)$", "pdf$")) |>
        str_subset("Amendments|amendments", negate = TRUE) |>
        unique()
      
      # 1999 links are root-relative without the leading slash
      text_links <- str_c("https://archive.leg.state.nv.us/", str_remove(text_links, "^/"))
      
      if(!is_empty(text_links)){
        dir_create(glue("{TEXT_OUTPUT_PATH}/{UUID}"))
        
        lapply(text_links, function(link) {
          file_name <- basename(link)
          file_path <- glue("{TEXT_OUTPUT_PATH}/{UUID}/{file_name}")
          
          Sys.sleep(1)
          tmp <- str_c(file_path, ".part")
          download.file(link, tmp, mode = "wb", quiet = TRUE)
          file.rename(tmp, file_path)
        })
      }
    }
  }
}


historical <- readRDS("~/Desktop/GitHub/election-roll-call/bills/historical_bill_metadata.rds")
master <- historical |> 
  filter(state == 'NV') |>
  mutate(
    bill_id = str_remove_all(uuid, "NV"),
    year = str_extract(bill_id, "^[0-9]{4}"),
    session = case_when(
      year %in% c("2013", "2014") ~ '77th2013',
      year %in% c("2011", "2012") ~ '76th2011',
      year %in% c("2009", "2010") ~ "75th2009",
      year %in% c("2007", "2008") ~ "74th2007",
      year %in% c("2005", "2006") ~ "73rd2005",
      year %in% c("2003", "2004") ~ "72nd2003",
      year %in% c("2001", "2002") ~ "71st2001",
      year %in% c("1999", "2000") ~ "70th1999",
      TRUE ~ NA_character_
    ),
    bill_type = str_extract(bill_id, "[A-Z]+"),
    bill_type = case_match(
      bill_type,
      "S" ~ "SB",
      "A" ~ "AB",
      "SJRR" ~ "SJR",
      "AJRR" ~ "AJR",
      .default = bill_type
    ),
    bill_number = str_extract(bill_id, "[0-9]+$"),
    bill_number = glue("{bill_type}{bill_number}")
  ) |>
  select(UUID=uuid, session, bill_number) |>
  distinct()

if (length(args)) master <- master |> filter(UUID %in% read_csv(args[1], show_col_types = FALSE)$UUID)

# Skip bills whose folder already holds files (empty folders are retried)
nv_dir <- "/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/nevada"
have_files <- list.files(nv_dir, recursive = TRUE) |> dirname() |> unique()
master |>
  filter(!(UUID %in% have_files)) |>
  pmap(scrape_text)

# precedence 
get_rank <- function(path) {
  case_when(
    str_detect(path, "EN\\.pdf$") ~ 7,
    str_detect(path, "_R5\\.pdf$") ~ 6,
    str_detect(path, "_R4\\.pdf$") ~ 5,
    str_detect(path, "_R3\\.pdf$") ~ 4,
    str_detect(path, "_R2\\.pdf$") ~ 3,
    str_detect(path, "R1\\.pdf$") ~ 2,
    TRUE ~ 1
  )
}

# Latest version per bill; where a 1999 HTML copy exists it is used over the PDF
bill_text_files <- data.frame(
  file_path = list.files(path = nv_dir, pattern = "\\.(pdf|html)$", full.names = TRUE, recursive = TRUE)) |>
  mutate(
    file_name = basename(file_path),
    rank = get_rank(str_replace(file_name, "\\.html$", ".pdf")),
    is_html = str_detect(file_name, "\\.html$"),
    UUID = str_remove(file_path, file_name) |> basename()) |>
  filter(is_html | !any(is_html), .by = UUID) |>
  group_by(UUID) |>
  slice_max(order_by = rank, n = 1) |>
  ungroup() |>
  select(UUID, file_path) |>
  write_csv("text/state-scrapers/nv_bill_text_files.csv")
