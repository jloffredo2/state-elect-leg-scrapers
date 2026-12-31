##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Retrieve NV Bill IDs
## Date: June 2025
## Author: Joe Loffredo
##################################################

library(tidyverse)
library(glue)
library(rvest)

rm(list = ls())

doc_types <- c(1:9)
sessions <- c('70th1999', '71st2001','72nd2003','73rd2005', '74th2007',
              '75th2009', '76th2011', '77th2013')
# Sessions already in the lookup are not refetched
lookup_file <- 'text/state-scrapers/nv_bill_ids.csv'
session_lookup <- if (file.exists(lookup_file)) read_csv(lookup_file, show_col_types = FALSE) |> as.data.frame() else data.frame()
for(s in setdiff(sessions, session_lookup$session_id)){
  message(s)
  for(i in doc_types){
    message(i)
    
    # 1999 lists use Doctype= rather than DoctypeID=
    doctype_param <- if_else(s == '70th1999', 'Doctype', 'DoctypeID')
    url <- glue("https://archive.leg.state.nv.us/Session/{s}/Reports/HistListBills@{doctype_param}={i}.html")
    
    html <- tryCatch({
      read_html(url)
    }, error = function(e) {
      message(glue("Error in reading HTML for {s} DoctypeID={i}: {e$message}"))
      NULL
    })
    
    if(is.null(html)) next
    
    element <- case_match(
      s,
      '77th2013' ~ "#ScrollMe a",
      '76th2011' ~ "#ScrollMe a",
      "75th2009" ~ "#ScrollMe a",
      "74th2007" ~ "table+ table a",
      "73rd2005" ~ "table+ table a",
      "72nd2003" ~ "table+ table a",
      "71st2001" ~ "p+ table a",
      "70th1999" ~ "li a[href*='history@ID']"
    )
    
    bill_links <- html |> html_elements(element) |> html_attr('href')
    bill_names <- html |> html_elements(element) |> html_text()
    
    if(!is_empty(bill_links)){
      bill_links <- glue("https://archive.leg.state.nv.us/Session/{s}/Reports/{bill_links}")
      
      session_lookup <- rbind(
        session_lookup,
        data.frame(session_id = s, bill_id = bill_names, link = bill_links))
    }
  }
}

tmp <- tempfile(tmpdir = dirname(lookup_file), fileext = ".csv")
write_csv(session_lookup, tmp)
file.rename(tmp, lookup_file)
