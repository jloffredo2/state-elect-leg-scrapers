##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape WV bills (metadata, history, sponsors, votes), 2001-2009
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Sources, all at www.wvlegislature.gov: bill history pages, House roll-call PDFs (2007 on), and the daily journals
# of both chambers (2003 on). House journals print only the Nays and absences, so the Yeas are the rest of the
# official roster; they are kept only when the roster and every printed count agree.
# Downloads are cached in WV/intermediate, so a rerun only fetches what is missing. Needs pdftotext.
# Usage (from the repo root): Rscript --no-init-file WV/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

BASE <- "https://www.wvlegislature.gov"
CACHE_PATH <- "WV/intermediate"
OUTPUT_PATH <- "WV/output"
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(path(CACHE_PATH, c("bills", "pdf", "journals", "rosters")))

# Bills of a special session: the regular-session page of the same number is another bill
SPECIAL <- c(WV2005S4002 = "4X", WV2005S4003 = "4X", WV2005S4009 = "4X")

# Downloads ---------------------------------------------------------------
fetch_file <- function(url, file, check) {
  if (!file_exists(file)) {
    body <- request(url) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 1) |>
      req_timeout(120) |>
      req_retry(max_tries = 4, retry_on_failure = TRUE) |>
      req_perform() |>
      resp_body_raw()
    temp <- str_c(file, ".tmp")
    write_file(body, temp)
    if (!check(temp)) stop("unexpected page: ", url)
    file_move(temp, file)
  }
  file
}
has_text <- function(pattern) \(file) str_detect(read_file(file), pattern)
clean <- function(x) x |> str_replace_all("[\u00a0\\s]+", " ") |> str_squish()

fetch_bill <- function(number, year, session) {
  file <- path(CACHE_PATH, "bills", glue("{year}_{session}_{number}.html"))
  fetch_file(glue("{BASE}/Bill_Status/bills_history.cfm?input={number}&year={year}&sessiontype={session}&btype=bill"), file, has_text("bhistcontent"))
  read_html(file)
}

# House members by session year, from the sponsor menu of the bill status page. "C. White" becomes "White, C".
# Two Thompsons sat in 2001-2006: R. M. is Ron (he sponsored the Raleigh County bills, his district), R. is Rick
turn_name <- function(x) {
  x <- clean(x)
  if (str_detect(x, "^(R\\. M\\.|Ron) Thompson$|^Thompson, Ron$")) return("Thompson, Ron")
  if (str_detect(x, "^(R\\.|Rick) Thompson$|^Thompson, Rick$")) return("Thompson, Rick")
  x <- x |> str_replace("^(Mr\\. Speaker,? \\(?Mr\\. |Speaker )([^)]+)\\)?$", "\\2") |> str_remove("\\s*\\(Mr\\. President\\)")
  x <- str_replace(x, "^((?:[A-Z]\\.\\s?)+)(?=[A-Z][a-z'])(.+)$", "\\2, \\1")
  x |> str_replace("^([^,]+), ((?:[A-Z]\\.?\\s?)+)$", \(m) str_c(str_extract(m, "^[^,]+"), ", ", str_extract_all(str_extract(m, ",.*$"), "[A-Z]")[[1]] |> str_c(collapse = " "))) |> str_squish()
}
roster_cache <- list()
house_roster <- function(year) {
  key <- as.character(year)
  if (is.null(roster_cache[[key]])) {
    file <- fetch_file(glue("{BASE}/Bill_Status/Bills_Sponsors.cfm?year={year}&sessiontype=RS&btype=bill"), path(CACHE_PATH, "rosters", glue("{year}.html")), has_text("Select Delegate"))
    options <- read_html(file) |> html_elements("option") |> html_text() |> clean()
    from <- which(options == "Select Delegate")[1]
    to <- which(options == "Select Senator")[1]
    roster_cache[[key]] <<- map_chr(options[(from + 1):(to - 1)], turn_name)
  }
  roster_cache[[key]]
}

# Journals ----------------------------------------------------------------
journal_index <- function(year, chamber, session) {
  body <- if (chamber == "H") "house" else "senate"
  file <- fetch_file(
    glue("{BASE}/Bulletin_Board/{body}_journal.cfm?ses_year={year}&sesstype={session}&headtype=jour&houseorig={str_to_lower(chamber)}"),
    path(CACHE_PATH, "journals", glue("index_{chamber}_{year}_{session}.html")), has_text("wrapper")
  )
  read_file(file) |> str_extract_all("[hs]dj=[^&\"]+") |> pluck(1) |> unique() |> str_remove("^[hs]dj=")
}

# House files are named by date; Senate files by day of the session, counted from the House's opening day
journal_files <- function(date, chamber, session) {
  year <- year(date)
  house <- journal_index(year, "H", session)
  if (chamber == "H") return(str_subset(house, fixed(as.character(date))))
  dates <- ymd(str_match(house, "hdj(\\d{4}-\\d{2}-\\d{2})-0?(\\d+)")[, 2], quiet = TRUE)
  days <- as.integer(str_match(house, "hdj(\\d{4}-\\d{2}-\\d{2})-(\\d+)")[, 3])
  opening <- median(dates[days > 1] - days[days > 1] + 1, na.rm = TRUE)
  day <- as.integer(date - as_date(opening)) + 1
  senate <- journal_index(year, "S", session)
  senate[as.integer(str_match(senate, "^sdj-0*(\\d+)")[, 2]) %in% day]
}

journal_cache <- new.env()
journal_text <- function(date, chamber, session) {
  key <- str_c(chamber, date, session)
  if (is.null(journal_cache[[key]])) {
    body <- if (chamber == "H") "house" else "senate"
    texts <- map_chr(journal_files(date, chamber, session), \(name) {
      url <- glue("{BASE}/Bulletin_Board/{body}_journal.cfm?{str_to_lower(chamber)}dj={URLencode(name)}&ses_year={year(date)}&sesstype={session}&headtype=jour&houseorig={str_to_lower(chamber)}")
      file <- path(CACHE_PATH, "journals", str_c(chamber, year(date), session, "_", str_replace_all(name, "[^A-Za-z0-9.-]+", "_"), "l"))
      fetch_file(url, file, has_text("(?i)<html|<body"))
      page <- read_html(file)
      xml2::xml_remove(html_elements(page, "script, style"))
      clean(html_text(page))
    })
    journal_cache[[key]] <- str_c(texts, collapse = " ||| ")
  }
  journal_cache[[key]]
}

count_of <- function(x) if_else(str_detect(str_to_lower(x), "none"), 0L, suppressWarnings(as.integer(x)))
split_names <- function(x) {
  if (is.na(x)) return(character())
  x <- clean(x) |> str_remove("\\.$") |> str_replace_all("Thompson, (Rick\\b|Ron\\b|R\\. ?M\\.|R\\.)", "\\1 Thompson") |> str_replace_all("Mr\\. Speaker, Mr\\. ", "Speaker ")
  if (x == "" || str_detect(x, "^None")) return(character())
  # "Miller, C." keeps its initial
  x |> str_split_1(",\\s+and\\s+|\\s+and\\s+|,(?!\\s*(?:[A-Z]\\.\\s?)+(?:,|\\s*and\\b|$))") |> str_squish() |> discard(\(n) n == "") |> map_chr(turn_name)
}
bill_pattern <- function(chamber, number) {
  short <- if (chamber == "H") "H\\.\\s?B\\." else "S\\.\\s?B\\."
  long <- if (chamber == "H") "House Bill" else "Senate Bill"
  glue("(?:{short}|{long})\\s?(?:No\\.)?\\s?{number}(?!\\d)")
}

# A consent calendar is voted on once: the journal prints one roll number for the batch, while each bill's history
# gets its own number from there on. The batch is the one whose declared list names the bill
find_batch <- function(text, roll, bill_chamber, number, kind) {
  declared <- str_locate_all(text, "declared the bills?\\s*\\([^)]*\\)\\s*(?:passed|take)")[[1]]
  rolls <- str_locate_all(text, "taken\\s*\\(Roll Nos?\\.\\s?\\d+[^)]*\\)")[[1]]
  if (nrow(declared) == 0) return(rolls[0, , drop = FALSE])
  lists <- str_sub(text, declared[, 1], declared[, 2])
  size <- str_count(lists, "B\\.\\s?\\d+")
  found <- map(which(str_detect(lists, bill_pattern(bill_chamber, number)) & size > 1 & str_detect(lists, "passed$")), \(i) {
    before <- which(rolls[, 1] < declared[i, 1])
    # the suspension of the three-day rule is the roll call just before the batch's passage
    pick <- if (kind == "rule") length(before) - 1 else length(before)
    if (pick < 1 || !kind %in% c("rule", "passage")) return(NULL)
    if (kind == "rule" && !str_detect(str_sub(text, rolls[before[pick], 1] - 300, rolls[before[pick], 1]), "constitutional rule requiring the bills")) return(NULL)
    first_roll <- as.integer(str_extract(str_sub(text, rolls[before[pick], 1], rolls[before[pick], 2]), "\\d+"))
    if (roll < first_roll || roll > first_roll + size[i] + 2) NULL else rolls[before[pick], , drop = FALSE]
  }) |> compact()
  if (length(found) == 1) found[[1]] else rolls[0, , drop = FALSE]
}

# Otherwise a House roll call is found by its number, and must sit beside the bill's own number
house_journal_vote <- function(roll, date, bill_chamber, number, kind, session) {
  text <- journal_text(date, "H", session)
  if (length(text) == 0 || nchar(text) == 0) return(NULL)
  hits <- str_locate_all(text, glue("taken\\s*\\(Roll Nos?\\.\\s?{roll}\\)"))[[1]]
  batch <- nrow(hits) == 0
  if (batch) hits <- find_batch(text, roll, bill_chamber, number, kind)
  if (nrow(hits) != 1) return(NULL)
  after <- str_sub(text, hits[1, 2] + 1, hits[1, 2] + 6000)
  tally <- str_match(after, "^\\s*,?\\s*and there were\\s?[-\u2013\u2014]+\\s?yeas (\\d+|none),? nays (\\d+|none),?(?: and)? absent and not voting (\\d+|none)")
  if (is.na(tally[1])) return(NULL)
  after <- str_sub(after, nchar(tally[1]) + 1)
  end <- str_locate(after, "So, |The Speaker (?:then )?declared|Ordered|Roll No")[1, 1]
  detail <- if (is.na(end)) "" else str_sub(after, 1, end - 1)
  near <- str_c(str_sub(text, max(1, hits[1, 1] - 5000), hits[1, 1]), str_sub(after, 1, 3000))
  # A long amendment can separate the vote from the bill's heading, so the last heading before it also counts
  heading <- last(str_extract_all(str_sub(text, 1, hits[1, 1]), "[HS]\\. ?B\\. ?\\d+ ?, ?[A-Z][a-z]")[[1]])
  if (!batch && !str_detect(str_c(near, " ", heading), bill_pattern(bill_chamber, number))) return(NULL)
  # When the Yeas are the shorter side the journal prints them instead, and the Nays are the rest
  printed <- if (str_detect(detail, "Yeas:")) "Yea" else "Nay"
  named <- split_names(str_match(detail, "(?:Nays|Yeas):\\s*(.*?)(?:\\.\\s*Absent And Not|\\.\\s*$|$)")[, 2])
  absent <- split_names(str_match(detail, regex("Absent and Not Voting:\\s*(.*?)\\.?\\s*$", ignore_case = TRUE))[, 2])
  counts <- count_of(tally[2:4])
  roster <- house_roster(year(date))
  listed <- c(named, absent)
  ok <- !(str_detect(detail, "Yeas:") && str_detect(detail, "Nays:")) && length(named) == counts[if (printed == "Yea") 1 else 2] && length(absent) == counts[3] && all(listed %in% roster) && !anyDuplicated(listed) && !anyDuplicated(roster) && length(roster) == sum(counts)
  rest <- setdiff(roster, listed)
  list(
    yeas = counts[1], nays = counts[2], other = counts[3], source = "House Journal", ok = ok,
    members = if (ok) tibble(name = c(rest, named, absent), response = rep(c(if (printed == "Yea") "Nay" else "Yea", printed, "Absent"), c(length(rest), length(named), length(absent)))) else NULL
  )
}

# House roll-call PDF: columns of names under YEAS, NAYS and NOT VOTING
house_pdf_vote <- function(href, date, bill_chamber, number) {
  file <- path(CACHE_PATH, "pdf", str_replace_all(str_remove(href, "^/legisdocs/"), "/", "_"))
  fetch_file(str_c(BASE, href), file, \(f) identical(readBin(f, "raw", 4), charToRaw("%PDF")))
  lines <- system2("pdftotext", c("-layout", shQuote(file), "-"), stdout = TRUE)
  text <- str_c(lines, collapse = "\n")
  tally <- str_match(text, "YEAS:\\s*(\\d+)\\s+NAYS:\\s*(\\d+)\\s+(?:NOT VOTING|ABSENT[^:]*):\\s*(\\d+)")
  printed_date <- mdy(str_extract(text, "\\d{1,2}/\\d{1,2}/\\d{4}"), quiet = TRUE)
  right_bill <- str_detect(text, glue("\\b{bill_chamber}B\\s*0*{number}\\b"))
  if (is.na(tally[1]) || !right_bill || !identical(as.character(printed_date), as.character(date))) return(NULL)
  heads <- which(str_detect(lines, "^\\s*(YEAS|NAYS|NOT VOTING|PAIRED|EXCUSED|ABSENT[A-Z ]*):\\s*\\d+\\s*$"))
  label <- str_match(lines[heads], "^\\s*([A-Z ]+):")[, 2]
  count <- as.integer(str_extract(lines[heads], "\\d+"))
  blocks <- map2(heads + 1, c(heads[-1] - 1, length(lines)), \(a, b) {
    if (a > b) return(character())
    lines[a:b] |> str_replace_all("\f", "") |> str_split("\\s{2,}") |> unlist() |> str_squish() |> discard(\(n) n == "") |> map_chr(turn_name)
  })
  members <- pmap(list(label, blocks), \(l, n) tibble(name = n, response = rep(c(YEAS = "Yea", NAYS = "Nay")[l] |> unname() |> replace_na("NV"), length(n)))) |> list_rbind()
  ok <- length(heads) >= 3 && all(lengths(blocks) == count) && count[1] == tally[2] && count[2] == tally[3] && !anyDuplicated(members$name)
  list(yeas = as.integer(tally[2]), nays = as.integer(tally[3]), other = as.integer(tally[4]), source = "roll-call PDF", ok = ok, members = if (ok) members else NULL)
}

# Every Senate roll call of a day, with the bill and the question it was on
senate_cache <- new.env()
senate_day <- function(date, session) {
  key <- str_c(date, session)
  if (!is.null(senate_cache[[key]])) return(senate_cache[[key]])
  text <- journal_text(date, "S", session)
  spots <- if (length(text) == 0 || nchar(text) == 0) matrix(nrow = 0, ncol = 2) else str_locate_all(text, "the yeas were:")[[1]]
  blocks <- map(seq_len(nrow(spots)), \(i) {
    after <- str_sub(text, spots[i, 2] + 1, spots[i, 2] + 3000)
    part <- str_match(after, "^\\s*(.*?)(?:\\s?[-\u2013\u2014]+\\s?(\\d+))?\\.\\s*The nays were:\\s*(.*?)(?:\\s?[-\u2013\u2014]+\\s?(\\d+))?\\.\\s*Absent:\\s*(None|.*?[-\u2013\u2014]+\\s?\\d+)\\.")
    if (is.na(part[1])) return(NULL)
    absent_count <- str_match(part[6], "[-\u2013\u2014]+\\s?(\\d+)$")[, 2]
    yea <- split_names(part[2])
    nay <- split_names(part[4])
    absent <- split_names(str_remove(part[6], "\\s?[-\u2013\u2014]+\\s?\\d+$"))
    counts <- c(as.integer(part[3]), as.integer(part[5]), as.integer(absent_count)) |> replace_na(0L)
    before <- str_sub(text, max(1, spots[i, 1] - 700), spots[i, 1] - 1)
    rest <- str_sub(after, nchar(part[1]) + 1, nchar(part[1]) + 500) |> str_remove("the yeas were.*$")
    declared <- str_match(rest, "^\\s*So,?.{0,200}?declared the bill\\s*\\(([^)]*)\\)\\s*(passed|rejected|takes effect)")
    question <- str_sub(str_extract(before, "[^.]*(?:\\.\\s*On [^.]*)?$"), -250)
    tibble(
      position = i, yeas = counts[1], nays = counts[2], other = counts[3],
      bill = if (!is.na(declared[1])) declared[2] else last(str_extract_all(before, "(?:House|Senate) Bill No\\. \\d+|[HS]\\. ?B\\. ?(?:No\\. ?)?\\d+")[[1]]) %||% NA,
      kind = case_when(
        declared[3] == "takes effect" ~ "effect", !is.na(declared[1]) ~ "passage",
        str_detect(str_sub(before, -300), "constitutional rule") ~ "rule", .default = "other"
      ),
      question = str_squish(question), sum_ok = length(yea) == counts[1] && length(nay) == counts[2] && length(absent) == counts[3] && !anyDuplicated(c(yea, nay, absent)) && sum(counts) %in% 33:34,
      members = list(tibble(name = c(yea, nay, absent), response = rep(c("Yea", "Nay", "Absent"), c(length(yea), length(nay), length(absent)))))
    )
  }) |>
    list_rbind()
  senate_cache[[key]] <- blocks
  blocks
}

# Parsing a bill page -----------------------------------------------------
parse_bill <- function(page) {
  rows <- page |> html_elements("#bhistcontent table.bstat tr")
  if (length(rows) == 0) return(NULL)
  cells <- map(rows, \(r) html_elements(r, "td"))
  label <- map_chr(cells, \(x) clean(html_text(x[[1]])))
  cell <- \(name) { i <- which(str_starts(label, fixed(name))); if (length(i) == 0) NULL else cells[[i[1]]][[2]] }
  value <- \(name) { x <- cell(name); if (is.null(x)) NA_character_ else clean(html_text(x)) }
  people <- \(name) { x <- cell(name); if (is.null(x)) character() else html_elements(x, "a") |> html_text() |> clean() |> discard(\(n) n == "") }
  actions <- page |> html_elements("tr.actionrows")
  history <- map(actions, \(r) {
    td <- html_elements(r, "td")
    link <- td[[2]] |> html_elements("a") |> html_attr("href") |> str_subset("/votes/")
    tibble(chamber = clean(html_text(td[[1]])), action = clean(html_text(td[[2]])), date = mdy(clean(html_text(td[[3]])), quiet = TRUE), pdf = if (length(link) > 0) link[1] else NA_character_)
  }) |>
    list_rbind()
  if (nrow(history) > 0) history <- history[rev(seq_len(nrow(history))), ]
  list(summary = value("SUMMARY"), lead = people("LEAD SPONSOR"), others = people("SPONSORS"), last = value("LAST ACTION"), history = history)
}

write_output <- function(x, folder, name) write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
words <- function(x) unique(str_sub(str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{4,}")[[1]], 1, 6))
letters_only <- function(x) str_remove_all(str_to_lower(x), "[^a-z]")

scrape_bill <- function(uuid, year, sponsor, text_start) {
  message(uuid)
  chamber <- str_sub(uuid, 7, 7)
  number <- as.integer(str_sub(uuid, 8))
  year <- as.integer(year)
  session <- if (uuid %in% names(SPECIAL)) SPECIAL[[uuid]] else "RS"
  bill <- parse_bill(fetch_bill(number, year, session))
  if (is.null(bill) || nrow(bill$history) == 0) return(tibble(uuid, found = FALSE))

  # Bills can carry over from the odd to the even year under the same number; the other year's page is added only if
  # its summary is the same
  other <- if (session == "RS") parse_bill(fetch_bill(number, if (year %% 2 == 1) year + 1 else year - 1, "RS")) else NULL
  carried <- !is.null(other) && identical(other$summary, bill$summary) && identical(other$lead, bill$lead)
  history <- bill$history
  if (carried) history <- if (year %% 2 == 1) bind_rows(history, other$history) else bind_rows(other$history, history)
  history <- distinct(history)

  # Same-bill check: our text names its sponsors and dates
  sponsors <- tibble(
    sponsor_name = map_chr(c(bill$lead, bill$others), turn_name),
    sponsor_type = rep(c("sponsor", "cosponsor"), c(length(bill$lead), length(bill$others)))
  ) |>
    distinct(sponsor_name, .keep_all = TRUE)
  has_number <- str_detect(str_sub(text_start, 1, 250), regex(str_glue("(?:H\\.|S\\.|House|Senate)\\s*(?:B\\.|Bill)\\s*(?:No\\.)?\\s*{number}\\b") |> as.character(), ignore_case = TRUE))
  text_sponsors <- str_match(str_sub(text_start, 1, 700), "\\((By [^)]*(?:\\([^)]*\\)[^)]*)*)\\)?")[, 2]
  surnames <- str_extract(sponsors$sponsor_name, "^[^,]+")
  named <- if (is.na(text_sponsors) || length(surnames) == 0) NA else mean(str_detect(text_sponsors, fixed(surnames)))
  overlap <- length(intersect(words(bill$summary), words(str_remove_all(text_start, "<[^>]+>")))) / max(1, length(words(bill$summary)))
  sponsor_match <- any(str_starts(letters_only(str_extract(sponsor, "^[^,]+")), letters_only(surnames)))
  evidence <- c(if (has_number) "number in text", if (named %in% 1 || (!is.na(named) && named >= .5)) "sponsors in text", if (sponsor_match) "SLES sponsor", if (overlap >= .4) "wording")
  same_bill <- has_number && length(evidence) >= 2
  checked <- tibble(uuid, found = TRUE, same_bill = if (same_bill) TRUE else NA, page_title = bill$summary, overlap = round(overlap, 2))
  if (!same_bill) return(checked |> mutate(note = str_c("page could not be confirmed as our bill; matched on: ", str_c(evidence, collapse = ", "))))

  # Votes: every action with a roll-call number
  rolls <- history |>
    mutate(roll = as.integer(str_match(action, "Roll Nos?\\.\\s*(\\d+)")[, 2])) |>
    filter(!is.na(roll) | !is.na(pdf)) |>
    mutate(
      roll = coalesce(roll, as.integer(str_match(pdf, "(\\d+)\\.pdf")[, 2])),
      kind = case_when(
        str_detect(action, regex("effective|effect from", ignore_case = TRUE)) ~ "effect",
        str_detect(action, regex("constitutional rule", ignore_case = TRUE)) ~ "rule",
        str_detect(action, regex("passed|concurred|reject.*bill|receded", ignore_case = TRUE)) ~ "passage", .default = "other"
      )
    )
  votes <- list()
  notes <- character()
  lost_passage <- 0
  for (i in seq_len(nrow(rolls))) {
    r <- rolls[i, ]
    vote <- NULL
    if (r$chamber == "H") {
      vote <- if (!is.na(r$pdf)) house_pdf_vote(r$pdf, r$date, chamber, number)
      if (is.null(vote) || !vote$ok) {
        from_journal <- if (year(r$date) >= 2003) house_journal_vote(r$roll, r$date, chamber, number, r$kind, session)
        if (is.null(vote) || (!is.null(from_journal) && from_journal$ok)) vote <- from_journal
      }
    } else if (year(r$date) >= 2003) {
      day <- senate_day(r$date, session)
      # Same bill, same day, same question, taken in order; the counts on both sides must agree
      mine <- if (nrow(day) == 0) day else day |> filter(str_detect(coalesce(bill, ""), bill_pattern(chamber, number)), kind == r$kind)
      wanted <- rolls |> mutate(n = row_number()) |> filter(chamber == "S", date == r$date, kind == r$kind)
      if (nrow(mine) == nrow(wanted) && nrow(mine) > 0) {
        m <- mine[which(wanted$n == i), ]
        vote <- list(yeas = m$yeas, nays = m$nays, other = m$other, source = "Senate Journal", ok = m$sum_ok, members = m$members[[1]])
      }
    }
    if (is.null(vote)) {
      lost_passage <- lost_passage + (r$kind != "rule")
      notes <- c(notes, str_c("no vote found: ", r$chamber, " ", r$date, " ", r$action))
      next
    }
    if (!vote$ok) notes <- c(notes, str_c("tally only: ", r$chamber, " ", r$date, " ", r$action))
    votes[[length(votes) + 1]] <- c(list(chamber = r$chamber, date = r$date, action = r$action), vote)
  }

  # From 2003 the source shows every recorded vote; before that it shows that one was taken, not how members voted.
  # A missing vote on a suspension of the three-day rule alone does not change this
  shown <- min(year(history$date), na.rm = TRUE) >= 2003
  votes_covered <- if (!shown || lost_passage > 0) "none" else "member"
  if (!shown && nrow(rolls) == 0) notes <- c(notes, "history shows no roll call")

  all_text <- str_c(history$action, collapse = " | ")
  final <- history |> slice_tail(n = 1)
  status <- case_when(
    str_detect(all_text, regex("Chapter \\d+, Acts|Approved by Governor|became law|without (the )?governor'?s? (signature|approval)", ignore_case = TRUE)) ~ "Enacted",
    str_detect(all_text, regex("veto", ignore_case = TRUE)) ~ "Vetoed",
    .default = str_c(if_else(final$chamber == "H", "House: ", "Senate: "), final$action)
  )
  ids <- list(uuid = uuid, state = "WV", session = if (session == "RS") str_c(year, " Regular Session") else str_c(year, " Special Session ", session), state_bill_id = str_c(chamber, "B", number))
  url <- glue("{BASE}/Bill_Status/bills_history.cfm?input={number}&year={year}&sessiontype={session}&btype=bill")
  write_output(c(ids, list(title = bill$summary, description = bill$summary, status = status, state_url = as.character(url), votes_covered = votes_covered)), "bill_metadata", uuid)
  write_output(c(ids, list(history = history |> transmute(date = as.character(date), action = str_c(case_when(chamber == "H" ~ "House: ", chamber == "S" ~ "Senate: ", .default = ""), action)))), "bill_history", uuid)
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)
  written <- character()
  for (i in seq_along(votes)) {
    v <- votes[[i]]
    name <- str_c(uuid, "_", format(v$date, "%Y%m%d"), "_", i)
    write_output(c(ids, list(chamber = v$chamber, date = as.character(v$date), description = v$action, yeas = v$yeas, nays = v$nays, other = v$other,
                             roll_call = if (v$ok) v$members else list(), vote_source = v$source)), "votes", name)
    written <- c(written, name)
  }
  stale <- setdiff(path_ext_remove(path_file(dir_ls(path(OUTPUT_PATH, "votes"), regexp = glue("{uuid}_")))), written)
  if (length(stale) > 0) message("  vote files no longer produced: ", str_c(stale, collapse = ", "))
  members_kept <- sum(map_lgl(votes, "ok"))
  checked |> mutate(status, sponsors = nrow(sponsors), actions = nrow(history), votes = length(written), member_votes = members_kept,
                    note = str_c(c(str_c("matched on ", str_c(evidence, collapse = ", ")), if (carried) "two years joined", notes), collapse = "; "))
}

# Bills to scrape ---------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "WV_bills_to_process.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
if (!is.na(only <- commandArgs(trailingOnly = TRUE)[1])) bills <- bills |> filter(str_detect(uuid, only))

results <- pmap(bills |> select(uuid, year, sponsor, text_start), \(uuid, year, sponsor, text_start) {
  tryCatch(scrape_bill(uuid, year, sponsor, text_start), error = \(e) {
    message("  failed: ", uuid, " ", conditionMessage(e))
    tibble(uuid, found = NA, note = str_c("failed: ", conditionMessage(e)))
  })
}) |>
  list_rbind() |>
  select(any_of(c("uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "overlap", "note")))
if (is.na(only)) write_csv(results, path(OUTPUT_PATH, "WV_scrape_log.csv"))
message(sum(results$found %in% TRUE), " of ", nrow(results), " bills found; ", sum(results$votes, na.rm = TRUE), " votes")
if (!is.na(only)) print(as.data.frame(results |> select(any_of(c("uuid", "found", "same_bill", "status", "sponsors", "votes", "member_votes", "overlap", "note")))))
