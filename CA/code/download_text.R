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

# The listing page comes from the bill's own type: some saved records of resolutions are the AB or SB with that number
build_url <- function(UUID, session) {
  type <- str_match(UUID, "^CA\\d{4}([A-Z]+?)\\d+")[, 2] |> case_match("A" ~ "ab", "S" ~ "sb", .default = str_to_lower(str_match(UUID, "^CA\\d{4}([A-Z]+?)\\d+")[, 2]))
  glue("https://leginfo.ca.gov/cgi-bin/postquery?bill_number={type}_{str_extract(UUID, '\\\\d+$')}&sess={str_sub(session, 3, 4)}{str_sub(session, -2)}")
}

scrape_text <- function(UUID, session){
  TEXT_OUTPUT_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/california'
  
  dir_create(glue("{TEXT_OUTPUT_PATH}/{UUID}"))
  
  page <- read_html(build_url(UUID, session))
  
  text_links <- page |>
    html_elements("a") |>
    html_attr("href") |>
    str_subset("_bill_(?!.*(status|history)).*\\.htm[l]?$")
  
  text_links <- glue("https://leginfo.ca.gov{text_links}")
  
  lapply(text_links, function(link) {
    Sys.sleep(1)
    page <- read_html(link)
    # Amended versions print new words in <em> and struck words in <strike>; both are kept as the project's tags
    text <- page |>
      html_element("pre") |>
      as.character() |>
      str_replace_all(c("<em>" = "@INS@", "<strike>" = "@DEL@", "</em>" = "@/INS@", "</strike>" = "@/DEL@")) |>
      read_html() |>
      html_element("pre") |>
      html_text2() |>
      drop_repeated_blocks() |>
      str_squish() |>
      str_replace_all(c("@INS@" = "<u class=\"amendmentInsertedText\">", "@DEL@" = "<strike class=\"amendmentDeletedText\">", "@/INS@" = "</u>", "@/DEL@" = "</strike>"))
    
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

# Optional CSV with a UUID column: just those bills, one at a time
args <- commandArgs(trailingOnly = TRUE)
bills <- bills |> select(UUID = uuid, session)
if (length(args)) {
  bills |>
    filter(UUID %in% read_csv(args[1], show_col_types = FALSE)$UUID) |>
    pwalk(scrape_text)
} else {
  plan(multisession, workers = 11)
  bills |> future_pwalk(scrape_text, .progress = TRUE)
}
