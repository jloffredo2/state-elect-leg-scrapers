##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape CA Bill Text
## Date: May 2025
## Author: Joe Loffredo
##################################################

rm(list = ls())
gc()

library(tidyverse)
library(jsonlite)
library(rvest)
library(glue)
library(furrr)
library(fs)

plan(multisession, workers = 11)

# Some leginfo pages print the digest and bill body twice in a row (e.g. SB 37 2007-08 enrolled);
# drop a run of 3+ lines that repeats the run just before it.
drop_repeated_blocks <- function(text) {
  lines <- str_split_1(text, "\n")
  key <- str_squish(lines)
  i <- 1
  while (i <= length(lines)) {
    max_p <- (length(lines) - i + 1) %/% 2
    hit <- FALSE
    for (p in rev(seq_len(max_p))) {
      if (p >= 3 && all(key[i:(i + p - 1)] == key[(i + p):(i + 2 * p - 1)]) && any(key[i:(i + p - 1)] != "")) {
        lines <- lines[-((i + p):(i + 2 * p - 1))]
        key <- key[-((i + p):(i + 2 * p - 1))]
        hit <- TRUE
        break
      }
    }
    if (!hit) i <- i + 1
  }
  str_flatten(lines, "\n")
}

scrape_text <- function(UUID, session, url){
  TEXT_OUTPUT_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/california'
  
  dir_create(glue("{TEXT_OUTPUT_PATH}/{UUID}"))
  
  page <- read_html(url)
  
  text_links <- page |>
    html_elements("a") |>
    html_attr("href") |>
    str_subset("_bill_(?!.*(status|history)).*\\.htm[l]?$")
  
  text_links <- glue("http://leginfo.ca.gov{text_links}")
  
  lapply(text_links, function(link) {
    page <- read_html(link)
    text <- page |> html_element("pre") |> html_text2() |> drop_repeated_blocks() |> str_trim() |> str_squish()
    
    file_name <- basename(link) |> str_remove(".html")
    dest_file_path <- glue("{TEXT_OUTPUT_PATH}/{UUID}/{file_name}.txt")
    
    writeLines(text, dest_file_path)
  })
}

bills <- list.files(path = "CA/output/bill_metadata/", pattern = "*.json", full.names = TRUE) |>
  map_df(~ {
    json <- fromJSON(.x)
    # Remove NULL elements or replace with NA
    json[map_lgl(json, is.null)] <- NA
    as_tibble(json)
  })

bills |> 
  select(UUID = uuid, session, url = state_url) |>
  future_pmap(scrape_text, .progress = TRUE)
