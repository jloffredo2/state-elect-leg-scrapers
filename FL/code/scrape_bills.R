##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape FL
## Date: April 2025
## Author: Joe Loffredo
##################################################

library(tidyverse)
library(jsonlite)
library(glue)
library(httr)
library(xml2)
library(rvest)
library(pdftools)
library(tesseract)
library(janitor)
library(fs)
library(furrr)

rm(list = ls())
gc()


OUTPUT_PATH <- 'FL/output'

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
  html_content <- str_replace_all(html_content, '<u class=\"Insert\">', '<u class="amendmentInsertedText">')
  html_content <- str_replace_all(html_content, '<s>', '<strike class="amendmentDeletedText">')
  html_content <- str_replace_all(html_content, '<s class="Remove">', '<strike class="amendmentDeletedText">')
  html_content <- str_replace_all(html_content, '</s>', '</strike>')
  html_content <- str_replace_all(html_content, '</pre>', ' ')
  html_content <- str_replace_all(html_content, "</font>","")
  html_content <- str_replace_all(html_content, "<font[^>]*>", "")
  html_content <- str_replace_all(html_content, "</page>", "")
  html_content <- str_replace_all(html_content, "<strike>", '<strike class="amendmentDeletedText">')
  html_content <- str_replace_all(html_content, "<br[^>]*>|</?right>|</?DIV[^>]*>", " ")
  
  html_content <- str_trim(html_content)
  return(html_content)
}

write_atomic <- function(text, path){
  tmp <- str_c(path, ".tmp")
  writeLines(text, tmp)
  file_move(tmp, path)
}

build_url <- function(session, bill_number){
  message('building url')
  # Pull just number
  bill_number <- str_extract(bill_number, "\\d+")
  glue("https://www.flsenate.gov/Session/Bill/{session}/{bill_number}")
}


get_bill_metadata <- function(UUID, session, bill_number, state_url, state_html){
  message('getting bill metadata')
  OUTPUT_PATH <- 'FL/output'
  
  title <- state_html |> html_nodes("h2") |> html_text() |> str_squish() |> tail(1)
  description <- state_html |> html_nodes(".width80") |> html_text() |> str_squish()
  status <- state_html |> 
    html_nodes(".pad-left0") |> 
    html_text() |> 
    str_extract("Last Action:[^|]+") |> 
    str_trim() |>
    str_squish() |>
    str_replace_all("Last Action: [0-9]{1,2}/[0-9]{1,2}/[0-9]{2,4}", "") |>
    str_replace_all("Bill Text: Web Page", "") |>
    str_trim()
  
  status <- ifelse(str_detect(status, "Chapter"), glue("Enacted - {status}"), status)
  
  tibble(
    uuid = UUID, 
    state = 'FL', 
    session = session, 
    state_bill_id = bill_number, 
    title = title,
    description = description,
    status = status,
    state_url = state_url
  ) |> as.list() |> toJSON(auto_unbox = T, pretty = T) |> writeLines(glue("{OUTPUT_PATH}/bill_metadata/{UUID}.json"))
}

get_sponsors <- function(UUID, session, bill_number, state_html){
  message('getting sponsors')
  OUTPUT_PATH <- 'FL/output'
  
  sponsors_list <- state_html |> html_node("h2+ p") |> html_text() |> str_trim() |> str_squish()
  sponsors_list <- str_split(sponsors_list, ";")[[1]]
  sponsors_list <- str_trim(sponsors_list)
  cosponsor_index <- which(str_detect(sponsors_list, "\\(CO-INTRODUCERS\\)"))
  
  if(!is_empty(cosponsor_index)){
    sponsors <- sponsors_list[1:(cosponsor_index - 1)] |>
      str_replace_all(c("GENERAL BILL by "="","LOCAL BILL by"="","JOINT RESOLUTION by"="")) |>
      str_trim()
    sponsors_df <- data.frame(sponsor_name = c(sponsors), sponsor_type = "sponsor")
    cosponsors <- sponsors_list[(cosponsor_index + 1):length(sponsors_list)] |>
      str_replace_all("\\(CO-INTRODUCERS\\)", "") |>
      str_trim()
    cosponsors_df <- data.frame(sponsor_name = c(cosponsors), sponsor_type = "cosponsor")
    
    sponsors_df <- bind_rows(sponsors_df, cosponsors_df)
  } else{
    sponsors <- sponsors_list |>
      str_replace_all(c("GENERAL BILL by "="","LOCAL BILL by"="","JOINT RESOLUTION by"="")) |>
      str_trim()
    sponsors_df <- data.frame(sponsor_name = c(sponsors), sponsor_type = "sponsor")
  }
  
  sponsors_df <- sponsors_df |> filter(!is.na(sponsor_name))
  
  tibble(
    uuid = UUID, 
    state = 'FL', 
    session = session, 
    state_bill_id = bill_number, 
    sponsor_name = sponsors_df$sponsor_name,
    sponsor_type = sponsors_df$sponsor_type
  ) |> 
    group_by(uuid, state, session, state_bill_id) |>
    nest(sponsors = c(sponsor_name, sponsor_type)) |>
    ungroup() |>
    as.list() |>
    toJSON(pretty = T,auto_unbox = T) |> 
    writeLines(glue("{OUTPUT_PATH}/sponsors/{UUID}.json"))
}

get_bill_history <- function(UUID, session, bill_number, state_html){
  message('getting bill history')
  OUTPUT_PATH <- 'FL/output'
  
  history_df <- state_html |>
    html_node("#tabBodyBillHistory") |>
    html_table(fill = T) |>
    separate_rows(Action, sep = "\\r\\n") |>
    mutate(
      date = as_date(Date, format = "%m/%d/%Y"),
      Action = str_remove_all(Action, "• ") |> str_trim() |> str_squish(),
      action = glue("{Chamber} - {Action}"),
      action = str_replace_all(action, c("^Senate - "="S - ","House - "="H - ")),
      action = str_remove_all(action, "^ - ")
    ) |>
    select(date, action)
  
  tibble(
    uuid = UUID, 
    state = 'FL', 
    session = session, 
    state_bill_id = bill_number, 
    date = history_df$date,
    action = history_df$action
  ) |> 
    group_by(uuid, state, session, state_bill_id) |>
    nest(history = c(date, action)) |>
    ungroup() |>
    as.list() |>
    toJSON(pretty = T,auto_unbox = T) |> 
    writeLines(glue("{OUTPUT_PATH}/bill_history/{UUID}.json"))
}

get_votes <- function(UUID, session, bill_number, state_html){
  message('getting votes')
  OUTPUT_PATH <- 'FL/output'
  # Check to see if any votes
  if(is_empty(state_html |> html_node("h4#Votes + table.tbl"))){
    return(NULL)
  } else{
    votes_df <- state_html |> html_node("h4#Votes + table.tbl") |> html_table(fill = TRUE)
    votes_df$rollcall_url <- state_html |> html_nodes("#Votes+ .tbl a") |> html_attr("href")
    votes_df$rollcall_url <- glue("https://www.flsenate.gov{votes_df$rollcall_url}")
    
    parse_rollcall <- function(file_url){
      if(str_detect(file_url, "html$|HTML$")){
        rollcall_html <- read_html(file_url) |> html_nodes("pre") |> html_text()
        if(is_empty(rollcall_html)){
          rollcall_html <- read_html(file_url)
          vote_data <- rollcall_html |> html_nodes("body > table:nth-child(5)") |> html_text()
          vote_pattern <- "(Y|N|-|EX|CH)\\s+([A-Za-z,\\.\\-]+)"
          vote_data <- (str_extract_all(vote_data, vote_pattern))[[1]]
          rollcall_html <- html_text(rollcall_html)
        } else{
          vote_pattern <- "(Y|N|-|EX|CH)\\s+([A-Za-z,\\.\\-]+)"
          vote_data <- (str_extract_all(rollcall_html, vote_pattern))[[1]]
        }
        # Get roll call responses
        
        vote_data <- data.frame(raw = vote_data) |>
          mutate(
            response = str_extract(raw, "^[A-Z\\-]{1,2}") |> str_trim() |>
              case_match(
                "Y" ~ "Yea",
                "N" ~ "Nay",
                "EX" ~ "Absent",
                .default = "NV"
              ),
            name = str_extract(raw, " [A-Za-z,\\.]+$") |> str_trim() |>
              str_remove_all("[0-9\\-]+$")
          ) |>
          select(name, response) |>
          filter(!(name %in% c("THE", "YES", "The", "Yes")) & !is.na(name))
        
        # Get question
        description <- case_when(
          str_detect(rollcall_html, "PASSAGE") & str_detect(rollcall_html, "R3") ~ "Third Reading Passage",
          str_detect(rollcall_html, "Reading Number .: 3") ~ "Third Reading Passage",
          str_detect(rollcall_html, "PASSAGE") & str_detect(rollcall_html, "R2") ~ "Second Reading Passage",
          str_detect(rollcall_html, "PASSAGE") & str_detect(rollcall_html, "R2") ~ "Second Reading Passage",
          str_detect(rollcall_html, "Floor Actions ..: Passage") ~ "Passage",
          str_detect(rollcall_html, "PASSAGE") ~ "Passage",
          TRUE ~ NA_character_
        ) 
        
        counts <- vote_data |> 
          summarise(
            yeas = sum(response == "Yea", na.rm = TRUE),
            nays = sum(response == "Nay", na.rm = TRUE),
            other = sum(!(response %in% c('Yea','Nay')), na.rm = TRUE)
          )
        
        return(list(description = description, vote_data = vote_data, counts = counts))
        
      } else if(str_detect(file_url, "pdf$|PDF$")){
        file_name <- basename(file_url)
        download_path <- glue("FL/output/scratch_files/{file_name}")
        download.file(file_url, download_path, mode = "wb")
        
        raw_pdf_text <- pdf_text(download_path)
        
        # Get question
        description_pattern <- "(?:SB|SJR|HB|HJR)\\s+\\d+\\s+([A-Za-z\\s]+)"
        description <- str_match(raw_pdf_text, description_pattern)
        description <- description |> 
          str_trim() |>
          str_remove_all("^(SB|SJR|HB|HJR)\\s+\\d+\\s*") |>
          str_remove_all("Yeas|Nays|Not Voting") |>
          str_squish() |>
          unique()
        
        # Get roll call responses
        vote_pattern <- "(Y|EX|N)\\s+([A-Za-z\\-]+(?:\\s+[A-Za-z\\-]+)*)(?:\\-\\d+)"
        vote_data <- (str_extract_all(raw_pdf_text, vote_pattern))[[1]]
        vote_data <- data.frame(raw = vote_data) |>
          mutate(
            response = str_extract(raw, "^[A-Z]{1,2}") |> str_trim() |>
              case_match(
                "Y" ~ "Yea",
                "N" ~ "Nay",
                "EX" ~ "Absent",
                .default = "NV"
              ),
            name = str_extract(raw, " [A-Za-z0-9\\-\\s]+$") |> str_trim() |>
              str_remove_all("[0-9\\-]+$") |>
              str_remove_all("^President ")
          ) |>
          select(name, response) |>
          filter(!(name %in% c("THE", "YES", "The", "Yes")) & !is.na(name))
        
        counts <- vote_data |> 
          summarise(
            yeas = sum(response == "Yea", na.rm = TRUE),
            nays = sum(response == "Nay", na.rm = TRUE),
            other = sum(!(response %in% c('Yea','Nay')), na.rm = TRUE)
          )
        
        return(list(description = description, vote_data = vote_data, counts = counts))
      }
    }
    
    votes_df$roll_call <- map(votes_df$rollcall_url, parse_rollcall)
    votes_df <- unnest_wider(votes_df, 'roll_call') |>
      unnest_wider('counts') |>
      mutate(
        uuid = UUID,
        state = 'FL',
        session = session,
        state_bill_id = bill_number,
        chamber = case_match(
          Chamber,
          "Senate" ~ "S",
          "House" ~ "H",
          .default = NA_character_),
        date = mdy_hm(Date) |> format("%Y-%m-%d")) |>
      select(uuid, state, session, state_bill_id, chamber, date, description, yeas, nays, other, roll_call = vote_data)
    
    for(i in 1:nrow(votes_df)){
      votes_df |>
        slice(i) |>
        as.list() |>
        toJSON(pretty = T, auto_unbox = T) |>
        writeLines(glue("{OUTPUT_PATH}/votes/{UUID}_{i}.json"))
    }
  }
}

get_bill_text <- function(UUID, state_html){
  message("getting bill text")
  OUTPUT_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/florida'
  
  # One row per version; some versions (e.g. 2013-14 House) are PDF only
  version_rows <- state_html |> html_nodes(xpath = "//*[@id='tabBodyBillText']//tr[td]")
  bill_text_info <- tibble(
    UUID = UUID,
    version = version_rows |> html_node("td") |> html_text() |> str_squish(),
    posted = version_rows |> html_node("td:nth-child(2)") |> html_text() |> mdy_hm() |> format("%Y-%m-%d"),
    html_url = version_rows |> html_node(".lnk_BillTextHTML") |> html_attr("href"),
    pdf_url = version_rows |> html_node(".lnk_BillTextPDF") |> html_attr("href")
  ) |>
    filter(!is.na(html_url) | !is.na(pdf_url))
  
  if (nrow(bill_text_info) > 0) {
    process_text <- function(UUID, version, posted, html_url, pdf_url){
      dir_create(glue("{OUTPUT_PATH}/{UUID}"))
      
      download_path <- glue("{OUTPUT_PATH}/{UUID}")
      raw_file_name <- str_c(version, posted, sep = "_") |> 
        str_replace_all(c("-"="_"," "="")) |> 
        str_c("_plain",".txt")
      html_file_name <- str_c(version, posted, sep = "_") |> 
        str_replace_all(c("-"="_"," "="")) |> 
        str_c("_html",".txt")
      
      if (is.na(html_url)) {
        # PDF text layer: drop line numbers, coding note and page footers; no insert/delete markup.
        # The PDF is kept next to the text for legiscan_pdf_transcribe.py, which adds the markup.
        tmp_file <- str_c(download_path, "/", str_remove(html_file_name, "_html\\.txt$"), ".pdf")
        download.file(glue("https://www.flsenate.gov{pdf_url}"), tmp_file, mode = "wb", quiet = TRUE)
        Sys.sleep(1)
        raw_text <- pdf_text(tmp_file) |>
          str_split("\n") |>
          unlist() |>
          str_remove("^\\s*[0-9]{1,3}(\\s+|$)") |>
          discard(\(x) str_detect(x, "^\\s*(CODING: Words|Page [0-9]+ of [0-9]+|[hs][a-z]{0,2}[0-9]{3,4}(-[0-9]{2})+[a-z0-9]*\\s*$)")) |>
          str_c(collapse = " ") |>
          str_squish()
        html_format <- raw_text
      } else {
        tmp_file <- file_temp(ext = "html")
        download.file(glue("https://www.flsenate.gov{html_url}"), tmp_file, mode = "wb", quiet = TRUE)
        Sys.sleep(1)
      
        text_html <- read_html(tmp_file)
        # 2001-03 versions tag line numbers as <ns>n</ns>
        xml_remove(html_nodes(text_html, "ns"))

        # Older versions (pre-2011) are tables with a line-number cell per row, not <pre>
        text_nodes <- html_nodes(text_html, "pre")
        if (length(text_nodes) == 0) {
          text_nodes <- html_nodes(text_html, xpath = "//td[not(.//table)][not(@width and translate(normalize-space(.), '0123456789', '') = '')]")
        }
        # Some 2008 versions: one <p> per line, line numbers in their own <p>, markup as span styles
        if (length(text_nodes) == 0) {
          struck <- html_nodes(text_html, xpath = "//span[contains(@style, 'line-through')]")
          underlined <- html_nodes(text_html, xpath = "//span[contains(@style, 'underline')]")
          xml_set_attr(struck, "style", NULL)
          xml_set_attr(underlined, "style", NULL)
          xml_name(struck) <- "s"
          xml_name(underlined) <- "u"
          text_nodes <- html_nodes(text_html, xpath = "//body//p[translate(normalize-space(.), '0123456789', '') != '']")
        }
      
        raw_text <- text_nodes |> 
          html_text() |> 
          str_c(collapse = " ") |> 
          str_remove_all("\r\n\r\n[0-9\\s]{1,3}") |>
          str_remove_all("CODING: Words stricken are deletions; words underlined are additions.") |>
          str_trim() |> 
          str_squish()
      
        html_format <- text_nodes |> 
          as.character() |> 
          str_c(collapse = " ") |> 
          str_remove_all("</?td[^>]*>") |> 
          str_remove_all("<a name=\"Page[0-9]{1,3}Line\\d+\"></a>\\s*\\d+\\s*") |>
          str_remove_all("\r\n\r\n[0-9\\s]{1,3}") |>
          clean_html() |>
          str_remove_all("CODING: Words <strike class=\"amendmentDeletedText\">stricken</strike> are deletions; words <u class=\"amendmentInsertedText\">underlined</u> are additions.") |>
          str_trim() |> 
          str_squish()
      }
      
      # Empty parse would leave a 0-byte file
      if (str_count(html_format, "\\w+") < 40) {
        message(glue("No text parsed for {UUID} {version}"))
        return(NULL)
      }
      write_atomic(raw_text, glue("{download_path}/{raw_file_name}"))
      write_atomic(html_format, glue("{download_path}/{html_file_name}"))
    }
    
    pmap(bill_text_info, process_text)
  }
  
}

scrape_bill <- function(UUID, session = NA, bill_number = NA){
  message(UUID)
  state_url <- build_url(session, bill_number)
  state_html <- read_html(state_url)
  
  get_bill_metadata(UUID, session, bill_number, state_url, state_html)
  get_sponsors(UUID, session, bill_number, state_html)
  get_bill_history(UUID, session, bill_number, state_html)
  get_votes(UUID, session, bill_number, state_html)
  get_bill_text(UUID, state_html)
}


# Refetch missing text ----------------------------------------------------
## Rscript FL/code/scrape_bills.R <csv of UUID,session,bill_number>: text only, sequential;
## skips bills that already have a non-empty _html.txt
refetch_text <- function(UUID, session, bill_number){
  text_dir <- glue("/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/florida/{UUID}")
  have_text <- dir_exists(text_dir) &&
    any(file_size(dir_ls(text_dir, regexp = "_html\\.txt$")) > 100)
  if (have_text) return(NULL)
  message(UUID)
  state_html <- read_html(build_url(session, bill_number))
  Sys.sleep(1)
  tryCatch(get_bill_text(UUID, state_html), error = \(e) message(glue("{UUID}: {conditionMessage(e)}")))
}

text_targets <- commandArgs(trailingOnly = TRUE)
if (length(text_targets) == 1) {
  read_csv(text_targets, col_types = cols(.default = "c")) |>
    select(UUID, session, bill_number) |>
    pwalk(refetch_text)
  quit(save = "no")
}

# Build list to scrape ----------------------------------------------------
vrleg_master_file <- readRDS("~/Desktop/GitHub/election-roll-call/bills/vrleg_master_file.rds")

gs_list <- googlesheets4::read_sheet('1Tn69X6lErLUX3xNOZiXKerhAEuBWR4J0wth-SFHJ7Us') |> janitor::clean_names()
gs_list <- gs_list |> 
  mutate(
    session = as.character(session),
    bill_type = str_extract(bill_number, "^[A-Z]+"),
    bill_type_uuid = bill_type,
    bill_number = str_extract(bill_number, "[0-9]+$"),
    bill_type = case_match(
      bill_type,
      "S" ~ "SB",
      "H" ~ "HB",
      .default = bill_type
    ),
    UUID = case_when(
      str_detect(session, "A") ~ glue("FL{session}{bill_type_uuid}{bill_number}-A"),
      str_detect(session, "B") ~ glue("FL{session}{bill_type_uuid}{bill_number}-B"),
      TRUE ~ glue("FL{session}{bill_type_uuid}{bill_number}")
    ),
    bill_number = glue("{bill_type}{bill_number}")
  ) |>
  select(UUID, session, bill_number)

fl_master_file <- vrleg_master_file |> 
  filter(STATE == 'FL' & YEAR %in% c(2003:2014)) |>
  mutate(
    bill_id = str_remove_all(UUID, "FL"),
    session = str_extract(bill_id, "^[0-9]{4}"),
    bill_type = str_extract(bill_id, "[A-Z]+"),
    bill_type = case_match(
      bill_type,
      "H" ~ "HB",
      "S" ~ "SB",
      .default = bill_type
    ),
    session = case_when(
      str_detect(bill_id, "-A") ~ glue("{session}A"),
      str_detect(bill_id, "-B") ~ glue("{session}B"),
      TRUE ~ session
    ),
    bill_number = str_remove_all(bill_id, "-[A-Z]$"),
    bill_number = str_extract(bill_number, "[0-9]+$"),
    bill_number = glue("{bill_type}{bill_number}")
  ) |>
  filter(!is.na(bill_type)) |>
  select(UUID, session, bill_number)

bills_to_process <- bind_rows(fl_master_file, gs_list)

plan(multisession, workers = 11)
bills_to_process |>
  future_pmap(scrape_bill, .progress = TRUE, .options = furrr_options(seed = TRUE))
