##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Retrieve IL Text
## Date: May 2025
## Author: Joe Loffredo
##################################################

rm(list=ls())
gc()

library(tidyverse)
library(rvest)
library(glue)
library(fs)

clean_html <- function(html_content) {
  html_content <- str_replace_all(html_content, "<p[^>]*>", " ")
  html_content <- str_replace_all(html_content, "</p>", " ")
  html_content <- str_replace_all(html_content, "<div[^>]*>", " ")
  html_content <- str_replace_all(html_content, "</div>", " ")
  html_content <- str_replace_all(html_content, "<a[^>]*>", " ")
  html_content <- str_replace_all(html_content, "</a>", " ")
  html_content <- str_replace_all(html_content, '<u>', '<u class="amendmentInsertedText">')
  html_content <- str_replace_all(html_content, '<s>', '<strike class="amendmentDeletedText">')
  html_content <- str_replace_all(html_content, '</s>', '</strike>')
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
  html_content <- str_replace_all(html_content, ' </pre>', ' ')
  html_content <- str_replace_all(html_content, '<font[^>]*>', '')
  html_content <- str_replace_all(html_content, '</font>', '')
  html_content <- str_replace_all(html_content, '<!-- field: [A-Za-z]+ -->', '')
  html_content <- str_replace_all(html_content, '<!-- field: -->', '')
  html_content <- str_replace_all(html_content, '</body>', '')
  html_content <- str_replace_all(html_content, '</?(tbody|body)[^>]*>', ' ')
  html_content <- str_replace_all(html_content, '<strong>', '')
  html_content <- str_replace_all(html_content, '</strong>', '')
  html_content <- str_replace_all(html_content, '<code>', '')
  html_content <- str_replace_all(html_content, '</code>', '')
  html_content <- str_replace_all(html_content, '<colgroup[^>]*>', '')
  html_content <- str_replace_all(html_content, '</colgroup>', '')
  html_content <- str_replace_all(html_content, '</u> [0-9]{1,2} <u class="amendmentInsertedText">', '')
  
  html_content <- str_trim(html_content)
  return(html_content)
}

# ILGA's 2025 redesign dropped the 93rd-98th GA status pages; their bill text
# stays in the FTP archive as <GA>00<type><number>[eng|enr].htm
ftp_listing <- memoise::memoise(function(session, bill_type){
  Sys.sleep(1)
  read_html(glue("https://www.ilga.gov/ftp/legislation/{session}/{bill_type}/")) |>
    html_nodes("a") |>
    html_attr("href") |>
    str_subset("\\.htm$")
})

build_url <- function(session, bill_number){
  bill_type <- str_extract(bill_number, "^[A-Z]+")
  bill_number <- str_extract(bill_number, "\\d+")
  bill_number <- str_pad(bill_number, 4, pad = "0")
  
  if(session %in% c('91', '92')){
    url <- glue("https://ilga.gov/legislation/legisnet{session}/status/{session}0{bill_type}{bill_number}.html")
  } else{
    # Latest printed version: enrolled, then engrossed, then introduced (amendments skipped).
    # Resolution files use short codes (HJRCA -> HC, HJR -> HJ).
    file_type <- recode(bill_type, HJRCA = "HC", SJRCA = "SC", HJR = "HJ", SJR = "SJ")
    files <- ftp_listing(session, bill_type) |>
      str_subset(glue("/{str_pad(session, 3, pad = '0')}00{file_type}{bill_number}(eng|enr)?\\.htm$"))
    rank <- case_when(str_detect(files, "enr\\.htm$") ~ 3, str_detect(files, "eng\\.htm$") ~ 2, TRUE ~ 1)
    url <- glue("https://www.ilga.gov{files[which.max(rank)]}")
  }
  
  return(url)
}

retrieve_bill_text_link <- function(session, url){
  if(session %in% c('91', '92')){
    text_link <- url |> read_html() |>  html_nodes("a") |> html_attr("href") |> str_subset("groups") |> unique()
    return(glue("https://ilga.gov{text_link}"))
  } else{
    return(url)
  }
}

get_text <- function(UUID, session, url){
  TEXT_OUTPUT_PATH <- '/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/illinois'
  dir_create(glue("{TEXT_OUTPUT_PATH}/{UUID}"))
  dest_file_path <- glue("{TEXT_OUTPUT_PATH}/{UUID}/{UUID}.txt")
  
  # Legisnet copies hold the bill in <pre>; FTP prints put only the header there and the bill in
  # line-numbered tables (td.number), so those use the whole body minus the line numbers
  Sys.sleep(1)
  page <- read_html(url)
  node <- page |> html_element('pre')
  if (is.na(node) || nchar(html_text(node)) < 200 || length(html_elements(page, "td.number")) > 0) {
    xml2::xml_remove(html_elements(page, "style, td.number, td.junk"))
    node <- page |> html_element('body')
  }
  text <- node |> as.character() |> clean_html() |> str_trim() |> str_squish()
  
  tmp <- str_c(dest_file_path, ".part")
  writeLines(text, tmp)
  file.rename(tmp, dest_file_path)
  
  return(dest_file_path)
  
}

save_bill_text <- function(UUID, session, bill_number){
  message(UUID)
  url <- build_url(session, bill_number)
  if(is_empty(url)){
    message(glue("No URL found for {UUID}"))
    return(NULL)
  } else{
    text_link <- retrieve_bill_text_link(session, url)
    bill_text <- get_text(UUID, session, text_link)
  }
  return(bill_text)
}

# Bills with a non-empty text file are skipped; an optional CSV with a UUID column limits the run,
# and a second argument "refetch" redoes those bills
args <- commandArgs(trailingOnly = TRUE)
il_files <- dir_ls('/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text/data/illinois', recurse = TRUE, glob = "*.txt")
already_processed <- il_files[file_size(il_files) > 100] |> dirname() |> basename()
if (length(args) > 1 && args[2] == "refetch") already_processed <- character()
bills_to_process <- read_csv("IL/output/il_bills_to_process.csv") |> distinct() |> filter(!(UUID %in% already_processed))
if (length(args)) bills_to_process <- bills_to_process |> filter(UUID %in% read_csv(args[1], show_col_types = FALSE)$UUID)

bills_to_process |> mutate(
  session = as.character(session),
  text_path = pmap(list(UUID, session, bill_number), possibly(save_bill_text, NA_character_)))
