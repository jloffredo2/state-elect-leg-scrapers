##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build CO bill records (metadata, history, sponsors, votes), 2001-2009
## Date: December 2026
## Author: Joe Loffredo
##################################################

# The Legislature's own pages for these years sit behind a bot check. Sources used instead:
# - outcome and dates: the annual Digest of Bills Enacted at the Colorado State Library, which lists every bill that
#   became law or was vetoed
# - history and floor votes: the scanned House and Senate Journals at the University of Colorado Law School, downloaded
#   in a browser and turned into text (pdftotext -layout) as intermediate/journals/CO_<H|S><year>.txt.gz
# - sponsors: our saved bill texts (session laws, or a version of a bill that failed), else the journal
# Usage (from the repo root): Rscript --no-init-file CO/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(jsonlite)
library(glue)
library(fs)

LIBRARY <- "https://spl.cde.state.co.us/artemis/gaserials/ga61509internet"
CACHE_PATH <- "CO/intermediate"
JOURNAL_PATH <- path(CACHE_PATH, "journals")
# BILL_FOLDER=CO/output_missing runs the bill list in that folder and writes there
OUTPUT_PATH <- Sys.getenv("BILL_FOLDER", "CO/output")
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(CACHE_PATH)

# Digests -----------------------------------------------------------------
fetch_digest <- function(year) {
  file <- path(CACHE_PATH, glue("digest_{year}.pdf"))
  if (!file_exists(file)) {
    response <- request(glue("{LIBRARY}/ga61509{year}internet.pdf")) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 0.95) |>
      req_timeout(180) |>
      req_retry(max_tries = 4, retry_on_failure = TRUE) |>
      req_perform()
    if (resp_content_type(response) != "application/pdf") stop("not a PDF: ", year)
    temp <- str_c(file, ".part")
    writeBin(resp_body_raw(response), temp)
    file_move(temp, file)
  }
  system2("pdftotext", c("-layout", shQuote(file), "-"), stdout = TRUE)
}

# The table of bills: number, prime sponsors, title, outcome, date, effective date, chapter. House numbers start at 1001.
# The 2001 Digest has no table; there each summary ends with the governor's action
OUTCOME <- "(?i)(Approved|Vetoed|Became Law|Became|Signed)"
read_digest <- function(year) {
  lines <- fetch_digest(year)
  parts <- str_match(lines, str_c("^\\s*(\\d{1,4})\\*?\\s+(\\S.*?)\\s{2,}(\\S.*?)\\s+", OUTCOME, "(?:\\s+(\\d{1,2}/\\d{1,2}/\\d{2,4}))?(\\s{2,}.*)?$"))
  table <- tibble(number = as.integer(parts[, 2]), sponsors = parts[, 3], title = str_squish(parts[, 4]), outcome = str_to_upper(parts[, 5]), date = mdy(parts[, 6], quiet = TRUE), rest = parts[, 7]) |>
    drop_na(number) |>
    mutate(chapter = str_match(rest, "\\s{2,}(\\d{1,3})\\s+\\d{1,3}\\s*$")[, 2])
  if (nrow(table) < 100) {
    heads <- str_match(lines, "^\\s*[HS]\\.B\\. \\d{2}-(\\d+) [A-Z]")[, 2]
    actions <- str_match(lines, str_c("^\\s*", OUTCOME, "(?: by Governor)?\\s+([A-Z][a-z]+ \\d{1,2}, \\d{4})"))
    table <- tibble(number = as.integer(heads), outcome = str_to_upper(actions[, 2]), date = mdy(actions[, 3], quiet = TRUE)) |>
      fill(number) |>
      drop_na() |>
      mutate(sponsors = NA_character_, title = NA_character_, chapter = NA_character_)
  }
  mentioned <- str_match_all(str_c(lines, collapse = "\n"), "[HS]\\.B\\. \\d{2}-(\\d+)")[[1]][, 2] |> as.integer() |> unique()
  message(year, ": ", n_distinct(table$number), " bills with an outcome; bills named only elsewhere in the Digest: ", str_c(setdiff(mentioned, table$number), collapse = ", "))
  table |>
    mutate(year = as.character(year), chamber = if_else(number >= 1001, "H", "S")) |>
    distinct(chamber, number, .keep_all = TRUE) |>
    select(year, chamber, number, sponsors, title, outcome, date, chapter)
}

# Saved bill texts --------------------------------------------------------
split_names <- function(x, chamber) {
  names <- x |>
    str_replace_all("\\s+and\\s+", ", ") |>
    str_split_1(",") |>
    str_squish() |>
    discard(\(n) n %in% c("", "and", "(None)", "None")) |>
    str_replace("^(.+?) ([A-Z])\\.$", "\\1, \\2")
  tibble(sponsor_name = names, sponsor_chamber = rep(chamber, length(names)))
}

NAMES <- "((?:[A-Z][A-Za-z'.-]*|and|\\(None\\)|,|\\s)+?)"
parse_text <- function(file) {
  if (is.na(file) || !file_exists(file)) return(NULL)
  text <- read_file(file) |> str_squish()
  law <- str_match(text, "BY (REPRESENTATIVE|SENATOR)\\(S\\)\\s+(.*?)(?:;\\s*also\\s*,?\\s*(REPRESENTATIVE|SENATOR)\\(S\\)\\s+(.*?))?\\.?\\s*(?=AN ACT|CONCERNING)")
  sponsors <- NULL
  if (!is.na(law[, 1])) {
    side <- \(x) if (x == "SENATOR") "S" else "H"
    sponsors <- split_names(str_remove(law[, 3], "\\.$"), side(law[, 2]))
    if (!is.na(law[, 5])) sponsors <- bind_rows(sponsors, split_names(law[, 5], side(law[, 4])))
  } else {
    lists <- str_match_all(text, str_c("(HOUSE|SENATE) SPONSORSHIP\\s*", NAMES, "\\s*(?=HOUSE SPONSORSHIP|SENATE SPONSORSHIP|House Committees|Senate Committees|Be it enacted|SECTION 1|A BILL FOR|$)"))[[1]]
    if (nrow(lists) > 0) sponsors <- map(seq_len(nrow(lists)), \(i) split_names(lists[i, 3], if (lists[i, 2] == "HOUSE") "H" else "S")) |> list_rbind()
  }
  list(
    number = str_match(text, "(HOUSE|SENATE) BILL (\\d{2})-\\s?(\\d+)"),
    concerning = str_squish(str_match(text, "(CONCERNING .*?)\\s*(?:\\.|Be it enacted|Bill Summary)")[, 2]),
    sponsors = sponsors,
    is_law = !is.na(law[, 1])
  )
}

# Journals ----------------------------------------------------------------
MONTHS <- str_c(month.name, collapse = "|")
squeeze <- function(x) str_remove_all(x, "\\s+")

row_number_in <- function(page) ave(seq_along(page), page, FUN = seq_along)

# One row per line: page, date of the page (from its header), text without the printed line number
read_journal <- function(chamber, year) {
  file <- path(JOURNAL_PATH, glue("CO_{chamber}{year}.txt.gz"))
  lines <- read_lines(file, progress = FALSE)
  page <- cumsum(str_count(lines, "\f")) + 1L
  lines <- str_remove_all(lines, "\f")
  if (chamber == "S") lines <- str_remove(lines, "(?<=\\s)\\d{1,2}\\s*$")
  tight <- squeeze(lines)
  header <- str_match(tight, str_c("(?i)Jou.{1,4}al.{0,14}?D.?[ao]y.{0,4}?(", MONTHS, ")(\\d{1,2})[,.]?", year))
  is_header <- !is.na(header[, 1])
  # a header with another year or none ("59th Day - March 6, 2008" in the 2009 volume) counts when its legislative day, a count
  # of calendar days, gives the same date as in the other headers; `dates` then checks it against the pages around it
  loose <- str_match(tight, str_c("(?i)Jou.{1,4}al.{0,2}?(\\d{1,3})(?:st|nd|rd|th)D.?[ao]y.{0,4}?(", MONTHS, ")(\\d{1,2})(?!\\d)"))
  start <- make_date(year, match(str_to_title(loose[, 3]), month.name), as.integer(loose[, 4])) - as.integer(loose[, 2])
  first_day <- names(which.max(table(start[is_header])))
  fits <- !is_header & as.character(start) %in% first_day & row_number_in(page) <= 15
  header[fits, 1:3] <- loose[fits, c(1, 3, 4)]
  is_header <- is_header | fits
  # the first page of a day has a title block instead: "Third Legislative Day    Friday, January 12, 2001"
  opening <- str_match(tight, str_c("(?i)(?:mon|tues|wednes|thurs|fri|satur|sun)day.{0,2}(", MONTHS, ")(\\d{1,2})[,.]?", year, ".{0,3}$"))
  header <- if_else(is_header, header, opening)
  is_header <- is_header | (!is.na(opening[, 1]) & row_number_in(page) <= 25)
  dates <- tibble(page, is_header, date = make_date(year, match(str_to_title(header[, 2]), month.name), as.integer(header[, 3]))) |> filter(is_header) |> drop_na() |> distinct(page, .keep_all = TRUE) |> select(-is_header)
  # a header date out of order is a scan error
  keep <- rep(TRUE, nrow(dates))
  d <- as.integer(dates$date)
  for (i in seq_along(d)) {
    near <- d[setdiff(max(1, i - 4):min(length(d), i + 4), i)]
    before <- d[seq_len(length(d)) < i & seq_len(length(d)) >= i - 4]
    after <- d[seq_len(length(d)) > i & seq_len(length(d)) <= i + 4]
    keep[i] <- sum(before > d[i]) + sum(after < d[i]) < 3
  }
  dates <- dates[keep, ]
  body <- tibble(page = seq_len(max(page))) |> left_join(dates, by = "page") |> mutate(last = max(which(!is.na(date))))
  if (chamber == "S") {
    # the last day runs on undated until the index, whose pages list one bill after another
    listed <- tibble(page, hit = str_detect(tight, "^\\W{0,2}[HS]B\\d\\d-\\d{2,4}")) |> summarise(n = sum(hit), .by = page) |> filter(n >= 8)
    body$last <- min(c(listed$page[listed$page > body$last[1]] - 1L, body$last[1] + 120L, nrow(body)))
  }
  body <- filter(body, page <= last)
  if (chamber == "H") {
    # a page without a readable header is dated only when the pages around it agree
    body <- body |> mutate(next_date = date) |> fill(date, .direction = "down") |> fill(next_date, .direction = "up") |> mutate(date = if_else(date == next_date, date, as.Date(NA)))
  } else {
    # the Senate prints the date on the first page of each day only; a first page we cannot date leaves its day undated
    first_page <- unique(page[str_detect(tight, "(?i)^S.?ENATEJ.?OU.?RN.?A.?L.{0,2}$|^Six.{2,12}GeneralAssembly.{0,2}$") & row_number_in(page) <= 12])
    body <- body |> mutate(day = cumsum(page %in% first_page | !is.na(date))) |> group_by(day) |> fill(date, .direction = "downup") |> ungroup()
  }
  tibble(line = seq_along(lines), page, raw = lines, tight, is_header, seats = if (chamber == "H") 65L else 35L, year = as.integer(.env$year)) |>
    inner_join(select(body, page, date), by = "page") |>
    mutate(text = if_else(is_header, "", str_remove(raw, "^\\s{0,8}\\d(\\s?\\d)?(?=\\s|$)")), tight = if_else(is_header, "", tight))
}

# "HB01-1274by Representative(s)" starts an item; resolutions and memorials count too, so that their votes stay theirs
find_headings <- function(journal) {
  m <- str_match(journal$tight, "^\\W{0,2}\\d{0,2}([HS5])\\W?(B|JR|JM|CR|R|M)([0OQ]?[\\dOIlQi]{1,2})[-—–~.‘']{0,2}([\\dOIlQSi]{2,4})\\W{0,2}b[yv]\\W?(?:the)?(?:R|S|C)")
  loose <- str_detect(journal$tight, "^.{5,16}b[yv](Representative|Senator|R.{0,2}epresent|S.{0,2}enator)") & str_detect(journal$tight, "^\\W{0,2}\\d{0,2}\\W?[HSI5]")
  digits <- \(x) str_replace_all(x, c("[OQ]" = "0", "[Ili]" = "1", "S" = "5"))
  # a bill number alone on its line: a heading whose "by Senator ..." is lost, or the running head of a page within the same bill
  bare <- str_match(journal$tight, "^([HS])(B)(0\\d)-(\\d{2,4})$")
  m[!is.na(bare[, 1]), 1:5] <- cbind(bare[, 1:3], bare[, 4:5])[!is.na(bare[, 1]), ]
  tibble(line = journal$line, chamber = if_else(m[, 2] == "H", "H", "S"), kind = m[, 3], number = as.integer(digits(m[, 5])), loose, bare = !is.na(bare[, 1])) |>
    filter(!is.na(number) | loose) |>
    filter(!(bare & number == lag(number, default = 0L) & chamber == lag(chamber, default = ""))) |>
    mutate(end = lead(line, default = max(journal$line) + 1L) - 1L)
}

# Vote tallies and the member grid under each. The grid is read as one string of names and marks, which survives
# columns that wrap or run together
GRID <- "([A-Z][\\p{L}.,'’` -]*?)[\\s_]+[^\\w\\s]?\\s?([YNEAVTXJ])\\W?(?=\\s{1,}|$)"
# V, T, X and J standing alone are badly scanned Ys (the printed count checks this); a lone underscore is a dash, absent
# Members sharing a surname are printed with an initial ("Kerr J.", "Dyer, E."): joined to the name so it is not read as a mark
SHARED <- "\\b(?:Williams[.,]{0,2} {1,2}[ST]|Carroll[.,]{0,2} {1,2}[MT]|Gardner[.,]{0,2} {1,2}[BCR]|Ke(?:rr|n)[.,]{0,2} {1,2}[AJ]|D[yv]er[.,]{0,2} {1,2}[EF])\\b[.,]{0,2}(?=\\s)"
RESPELL <- c("\\bKen\\b-?" = "Kerr", "\\b[PFp]e(m|ni|nr|rm|rn|nt|nl|ut)y\\b" = "Penry", "\\bW(m|in)de[l1]s\\b" = "Windels", "\\bNu(fi|ri|n|ii)ez\\b" = "Nunez", "\\bPhi[lI1]{1,2}[iI1l]?[pD]{1,2}[sS]\\b" = "Phillips")
join_initials <- function(x) {
  x |>
    str_replace_all(RESPELL) |>
    str_replace_all("(?<=\\s)([YNEAVTXJ]) ?[lI1|](?=\\s)", "\\1") |>
    str_replace_all(SHARED, \(m) str_c(str_remove_all(m, "[^A-Za-z]"), " "))
}
letters_only <- function(x) x |> str_replace_all("(?<=\\s)[VTXJ]{1,2}(?=\\s|$)", "Y") |> str_replace_all("[_—–-]{2,}", " ") |> str_replace_all("(?<=\\s)[_—–](?=\\s)", "-") |> str_remove_all("[^\\p{L}-]") |> str_replace_all("M[a-z]{0,3}-?S[pn]ea[kl]er|S[pn]ea[kl]er", "Speaker") |> str_replace_all("M[a-z]{0,3}-?President", "President")
TALLY <- "[YTV]E[S5](.{0,3}?)(?:N[O0]|HO|M|W)(.{0,3}?)EX?CU?.?SE.?D(.{0,3}?)(?:VACANCY.{1,2}?)?A.?B.?S.?EN.?T(.{0,3})"
# a count line with a figure or word lost: the vote is known to stand here, its count has to come from the page image
TALLY_LOST <- "^.{0,3}[YT]E[S5].{0,14}EX?CU?S?ED?.{0,4}ABS?ENT|^.{0,8}N[O0].{0,6}EXCUSED.{0,4}ABSENT"
TALLY_SHORT <- "YES(.{1,2})NO(.{1,2})EXCUSED(.{1,2})"

# In 2001 the last row of the Senate grid is underlined, which spoils its names: always Epps, Linkhart and Reeves
LAST_ROW <- "^\\W*\\S+?[\\s_]+[^A-Z]*([YNEAVXTJ])[A-Z]?\\b.{0,6}?L[a-z]+[\\s_]+[^A-Z]*([YNEAVXTJ])[A-Z]?\\b.{0,6}?R[a-z]+[\\s_]+[^A-Z]*([YNEAVXTJ])"

find_votes <- function(journal) {
  clean <- str_to_upper(journal$text) |> str_remove_all("[\\s_.,:;*'’\"•■—–-]")
  count <- str_match(clean, TALLY)
  short <- str_match(clean, TALLY_SHORT)
  count[is.na(count[, 1]), 1:4] <- short[is.na(count[, 1]), ]
  number <- \(x) {
    x <- str_replace_all(x, c("O" = "0", "[IL]" = "1"))
    suppressWarnings(as.integer(if_else(str_detect(x, "^\\d{1,2}$"), x, NA_character_)))
  }
  lost <- is.na(count[, 1]) & str_detect(clean, TALLY_LOST)
  at <- which(!is.na(count[, 1]) | lost)
  count <- matrix(number(count[, 2:5]), ncol = 4)
  # a figure still missing is looked for by itself, right after its own word
  line <- str_to_upper(journal$text)
  alone <- cbind(
    str_match(line, "[YT]E[S5][^\\dE]{0,12}?(\\d{1,2})(?!\\d)")[, 2], str_match(line, "\\bN[O0][^\\dE]{0,12}?(\\d{1,2})(?!\\d)")[, 2],
    str_match(line, "CUSED[^\\dA]{0,8}?(\\d{1,2})(?!\\d)")[, 2], str_match(line, "ABSENT[^\\d]{0,8}?(\\d{1,2})(?!\\d)")[, 2]
  )
  count[is.na(count)] <- as.integer(alone[is.na(count)])
  map(at, \(i) {
    rows <- integer()
    misses <- 0
    after <- NA
    last_row <- NA
    for (j in seq(i + 1, min(i + 60, nrow(journal)))) {
      if (journal$tight[j] == "" || journal$is_header[j]) next
      if (j %in% at || str_detect(journal$tight[j], "^\\W{0,2}\\d{0,2}[HS](B|J|C|R|M)R?[0O]\\d-?\\d{2,4}")) break
      if (!is.na(after)) {
        underlined <- str_match(journal$text[j], LAST_ROW)
        if (!is.na(underlined[1]) && journal$year[1] == 2001) last_row <- str_c("Epps  ", underlined[2], "  Linkhart  ", underlined[3], "  Reeves  ", underlined[4], "  ")
        if (!str_detect(journal$text[j], "^\\s*[A-Z][a-z]+[\\s_]+[^\\w\\s]?\\s?[YNEAVTXJ]\\W?(\\s|$)") || !is.na(last_row)) break
      }
      good <- str_detect(journal$text[j], GRID) || str_detect(journal$text[j], "[A-Z][a-z]+.*\\s{3,}[A-Z][a-z]+")
      if (!good) {
        misses <- misses + 1
        if (misses > 2) break
      } else {
        misses <- 0
      }
      rows <- c(rows, j)
      # the Senate's first column runs one row past the President's
      if (!is.na(after)) break
      if (str_detect(journal$tight[j], "(?i)s[pn]ea[kl]er|president")) {
        if (journal$seats[1] == 65) break
        after <- j
      }
    }
    tibble(line = journal$line[i], date = journal$date[i], yeas = count[i, 1], nays = count[i, 2], excused = count[i, 3], absent = count[i, 4],
           last = max(c(rows, i)), rows = list(join_initials(c(journal$text[rows], if (!is.na(last_row)) last_row))))
  }) |>
    list_rbind()
}

# Every spelling the grids use, tied to the nearest member of that chamber and year. Shared surnames need the initial
# the journal prints; a spelling equally near two members is not used
scan_form <- function(x) str_to_lower(x) |> str_remove_all("[^a-z]") |> str_replace_all(c("rri" = "m", "rn" = "m", "v" = "y", "ii" = "u", "li" = "h"))
member_forms <- function(members) {
  members |>
    mutate(
      surname = str_to_title(last), shared = n() > 1,
      initials = pmap(list(last, first, name), \(l, f, n) if (l == "DYER") str_match(n, " ([A-Z])\\. DYER")[, 2] else unique(c(str_sub(f, 1, 1), if (f %in% c("ROBERT", "WILLIAM")) "B"))),
      .by = last
    ) |>
    unnest(initials) |>
    mutate(label = if_else(shared, str_c(surname, ", ", initials), surname)) |>
    mutate(label = first(label), .by = name) |>
    reframe(form = unique(c(str_c(surname, initials)[shared], surname[!shared | plain])), .by = c(name, surname, initials, label)) |>
    distinct(form, label)
}

session_names <- function(votes, members, presiding) {
  forms <- bind_rows(member_forms(members), tibble(form = c("Speaker", "President"), label = presiding))
  reads <- str_match_all(unlist(votes$rows), GRID) |> map(\(x) letters_only(x[, 2])) |> list_c() |> str_remove_all("^-|-$")
  reads <- tibble(read = reads) |> count(read, sort = TRUE) |> filter(nchar(read) >= 3)
  gap <- adist(scan_form(reads$read), scan_form(forms$form))
  found <- map(seq_len(nrow(reads)), \(i) {
    best <- min(gap[i, ])
    labels <- unique(forms$label[gap[i, ] == best])
    # a capital at either end may be a stray mark, so such a spelling must be exact
    glued <- str_detect(reads$read[i], "^-?[YNEAVTXJ]{1,2}-?[A-Z]|[YNEAVTXJ-]$")
    limit <- if (glued) 0 else min(3, max(1, nchar(reads$read[i]) %/% 4))
    if (best <= limit && length(labels) == 1) tibble(read = reads$read[i], name = labels, n = reads$n[i]) else tibble(read = reads$read[i], name = NA_character_, n = reads$n[i])
  }) |> list_rbind()
  strangers <- found |> filter(is.na(name), n >= .05 * nrow(votes))
  if (nrow(strangers) > 0) message("  printed names that fit no member: ", str_c(strangers$read, " (", strangers$n, ")", collapse = ", "))
  bind_rows(drop_na(found, name), tibble(read = letters_only(forms$form), name = forms$label)) |>
    distinct(read, .keep_all = TRUE) |>
    mutate(pattern = str_replace_all(read, "-", "-?")) |>
    arrange(desc(nchar(read)))
}

# "STAN MATSUNAKA, President" in the front matter
find_presiding <- function(journal_lines, chamber, members) {
  title <- if (chamber == "H") "Speaker" else "President"
  line <- str_subset(head(journal_lines, 400), str_c("^\\s*[A-Z][A-Z. -]+, ", title, "\\s*([^a-z]|$)"))[1]
  if (is.na(line)) return(NA_character_)
  # the surname ends the line: compare it with the same number of closing letters
  gap <- map_int(scan_form(members$last), \(l) drop(adist(l, str_sub(scan_form(str_remove(line, ",.*")), -nchar(l)))))
  if (min(gap) > 1) return(NA_character_)
  str_to_title(members$last[which.min(gap)])
}

# Marks follow their name; where a column has slipped, two names are followed by two marks, used only if the marks agree
read_grid <- function(rows, names) {
  text <- str_c(letters_only(rows), collapse = "")
  tokens <- str_match_all(text, str_c("(", str_c(names$pattern, collapse = "|"), ")|([YNEA-])(?=[A-Z-]|$)|[A-Za-z]"))[[1]]
  tokens <- tibble(name = names$name[match(str_remove_all(tokens[, 2], "-"), str_remove_all(names$read, "-"))], mark = tokens[, 3]) |>
    filter(!is.na(name) | !is.na(mark)) |>
    mutate(run = cumsum(!is.na(name) & is.na(lag(name, default = NA))))
  tokens |>
    filter(run > 0) |>
    group_by(run) |>
    group_modify(\(x, ...) {
      who <- x$name[!is.na(x$name)]
      mark <- x$mark[!is.na(x$mark)]
      if (length(mark) > length(who)) mark <- c(mark[mark != "-"], mark[mark == "-"])[seq_along(who)]
      if (length(mark) == 0) return(tibble(name = character(), mark = character()))
      if (length(mark) < length(who)) return(if (length(mark) == 1) tibble(name = last(who), mark) else tibble(name = character(), mark = character()))
      if (n_distinct(mark) > 1) tibble(name = character(), mark = character()) else tibble(name = who, mark)
    }) |>
    ungroup() |>
    select(name, mark)
}

# The grid must agree with every count that can be read. A count that cannot be read is accepted only from a full grid
grid_matches <- function(grid, yeas, nays, excused, absent, seats) {
  got <- c(sum(grid$mark == "Y"), sum(grid$mark == "N"), sum(grid$mark %in% c("E", "A", "-")))
  printed <- c(yeas, nays, if (is.na(excused) || is.na(absent)) NA else excused + absent)
  if (anyDuplicated(grid$name) || any(got != printed, na.rm = TRUE) || is.na(yeas) && is.na(nays)) return(FALSE)
  !anyNA(printed) || sum(got) == seats
}

# One bill's items --------------------------------------------------------
letters_of <- function(x) str_remove_all(str_to_lower(x), "[^a-z]")
# how much of our title's opening is found in the journal's entry, allowing scan errors
title_match <- function(ours, theirs) {
  n <- min(nchar(ours), 60)
  if (n < 10) return(0)
  1 - drop(adist(str_sub(ours, 1, n), theirs, partial = TRUE)) / n
}

bill_items <- function(journal, headings, chamber, number, title, sponsor) {
  near <- headings |> filter(loose | (kind == "B" & .data$chamber == .env$chamber))
  near <- near |> mutate(
    exact = kind %in% "B" & .data$chamber == .env$chamber & .data$number == .env$number,
    close = exact | is.na(number) | drop(adist(as.character(number), as.character(.env$number))) <= 1
  ) |> filter(close)
  if (nrow(near) == 0) return(near)
  near$block <- map2_chr(near$line, near$end, \(a, b) str_c(journal$text[journal$line >= a & journal$line <= min(b, a + 14)], collapse = " "))
  near |> mutate(
    opening = letters_of(block),
    titled = map_dbl(opening, \(x) title_match(letters_of(title), str_sub(x, 1, 400))),
    sponsored = map_lgl(opening, \(x) agrepl(letters_of(str_remove(sponsor, ",.*")), str_sub(x, 1, 200), max.distance = 2)),
    # a heading with our exact number whose title is lost in the scan: hardly any text before the vote
    garbled = exact & nchar(str_remove(opening, "(thequestion|ye?s).*")) < 80 & !str_detect(opening, "represent|senator"),
    accepted = garbled | (exact & (titled >= .5 | sponsored)) | (!exact & titled >= .8 & sponsored)
  )
}

# What a recorded vote was on, from the words between the entry and the count
VOTE_KINDS <- c(
  "amend(the)?rep.{0,2}rtofthe.?ommittee" = "Amendment to Committee of the Whole report",
  "adoptionof(the)?committeeofthewhole|adoptionof(the)?reportofthecommitteeofthewhole" = "Committee of the Whole report adopted",
  "shallthebill,?asamended,?pass.*repassed|asamended,?wasdeclaredrepassed|declaredrepassed" = "Repassed as amended",
  "shallthebill" = "Third reading, final passage",
  "conferencecommitteereport.{0,40}adopted|adopt.{0,40}conferencecommittee" = "Conference committee report adopted",
  "adheretoits|adhere" = "Adhere to position",
  "notconcur" = "Not concur in other chamber's amendments",
  "concur" = "Concur in other chamber's amendments",
  "conferencecommittee" = "Conference committee request",
  "reconsider" = "Reconsideration",
  "re-?refer|referredto|bereferred|refer[hs]b.{0,12}tothecommittee" = "Referral to committee",
  "requestedarollcallvote" = "Second reading",
  "laidover" = "Laid over",
  "postponedindefinitely" = "Postpone indefinitely",
  "permission|leave" = "Permission to offer third reading amendment",
  "amendment" = "Amendment"
)
vote_kind <- function(words) {
  tight <- str_to_lower(squeeze(words))
  hit <- which(str_detect(tight, names(VOTE_KINDS)))
  if (length(hit) == 0) NA_character_ else unname(VOTE_KINDS[hit[1]])
}

# Bills named in a run such as "HB01-1236,1239,1252 amended, SB01-130". In a motion to amend, which may quote sums of money,
# a bare number counts only when it follows a bill number directly
bills_named <- function(text, year, motion = FALSE) {
  text <- str_replace_all(squeeze(text), "(?<=[HSl1-])O|B[OQ]", \(x) str_replace(x, "[OQ]", "0"))
  bill <- str_c("([HS])B0?", as.integer(str_sub(year, 3, 4)), "-?")
  if (motion) {
    lists <- str_match_all(text, str_c(bill, "(\\d{2,4}(?!\\d)(?:(?:asamended)?(?:[,;&]|and){1,2}\\d{2,4}(?!\\d)(?!,\\d{3}))*)"))[[1]]
    numbers <- str_extract_all(lists[, 3], "\\d+")
    return(tibble(chamber = rep(lists[, 2], lengths(numbers)), number = as.integer(unlist(numbers))))
  }
  tokens <- str_match_all(text, str_c(bill, "(\\d{2,4})(?!\\d)|(?<=[,&d])(\\d{2,4})(?!\\d)"))[[1]]
  tibble(chamber = tokens[, 2], number = as.integer(coalesce(tokens[, 3], tokens[, 4]))) |> fill(chamber) |> drop_na()
}

# Another bill's title, or "laid over until", between the heading and the vote: a heading was lost in the scan, and the
# vote belongs to some other bill
find_strays <- function(lines, votes) {
  earlier <- lag(votes$line, default = 0L)
  from <- pmax(lag(votes$last, default = 0L), votes$entry - 1L)
  between <- map2_chr(from, votes$line, \(a, b) str_to_lower(squeeze(str_c(lines$text[lines$line > a & lines$line < b], collapse = ""))))
  titles <- str_count(between, "[-\u2014\u2013~][-\u2014\u2013~]?conce(rn|m|n)ing")
  titles > (earlier < votes$entry) | str_detect(between, "laidoveruntil|retainingitsplaceonthecalendar")
}

load_journal <- function(chamber, year) {
  message("Journal ", chamber, " ", year)
  lines <- read_journal(chamber, year)
  # a misnamed volume would give votes to the wrong year
  printed <- str_match_all(str_c(lines$tight, collapse = " "), "[HS]B(0\\d)-\\d")[[1]][, 2] |> table() |> sort(decreasing = TRUE) |> names() |> first()
  if (!identical(printed, str_sub(year, 3, 4))) {
    message("  not used: the bill numbers in this file are from 20", printed)
    return(NULL)
  }
  votes <- find_votes(lines)
  members <- MEMBERS |> filter(.data$chamber == .env$chamber, .data$year == as.integer(.env$year))
  front <- read_lines(path(JOURNAL_PATH, glue("CO_{chamber}{year}.txt.gz")), n_max = 400, progress = FALSE)
  presiding <- find_presiding(front, chamber, members)
  names <- session_names(votes, members, presiding)
  # votes of the Committee of the Whole belong to the bills its motion names, not to the entry printed above
  votes$from <- lag(votes$last, default = 0L)
  entry <- find_headings(lines)
  votes$entry <- map_int(votes$line, \(l) max(c(0L, entry$line[entry$line <= l])))
  votes$words <- pmap_chr(list(pmax(votes$from, votes$entry), votes$line), \(a, b) str_c(tail(lines$text[lines$line > a & lines$line < b], 90), collapse = " "))
  votes$kind <- map_chr(votes$words, vote_kind)
  votes$whole <- str_detect(str_to_lower(squeeze(votes$words)), "committeeofthewhole") & str_detect(coalesce(votes$kind, ""), "Committee of the Whole")
  votes$stray <- !votes$whole & find_strays(lines, votes)
  # the sentence after the grid says what was decided, and names the vote where the question itself is lost in the scan
  votes$after <- map2_chr(votes$last, votes$entry, \(l, e) {
    stop <- min(c(l + 14, entry$line[entry$line > l] - 1))
    str_to_lower(squeeze(str_c(lines$text[lines$line > l & lines$line <= stop], collapse = "")))
  })
  votes$kind <- case_when(
    !is.na(votes$kind) ~ votes$kind,
    str_detect(votes$after, "^.{0,140}declaredrepassed") ~ "Repassed as amended",
    str_detect(votes$after, "^.{0,140}bill.{0,16}declared(passed|lost)") ~ "Third reading, final passage"
  )
  # members seated at the time: the commonest total around each vote
  votes$total <- votes$yeas + votes$nays + votes$excused + votes$absent
  votes$seated <- map_int(seq_len(nrow(votes)), \(i) {
    near <- votes$total[max(1, i - 15):min(nrow(votes), i + 15)] |> discard(is.na)
    if (length(near) == 0) NA_integer_ else as.integer(names(sort(table(near), decreasing = TRUE))[1])
  })
  votes$page <- lines$page[match(votes$line, lines$line)]
  votes$end_page <- lines$page[match(votes$last, lines$line)]
  list(lines = lines, entries = entry, votes = votes, names = names, members = members, presiding = presiding, seats = if (chamber == "H") 65L else 35L)
}

journal_votes <- function(journal, items, chamber, number, year) {
  own <- map(seq_len(nrow(items)), \(i) journal$votes |> filter(!whole, !stray, line > items$line[i], line <= items$end[i])) |> list_rbind()
  whole <- journal$votes |> filter(whole)
  if (nrow(whole) > 0) {
    named <- map_lgl(whole$words, \(w) {
      tight <- squeeze(w)
      motion <- str_detect(tight, "(?i)amendthe.?Rep")
      part <- if (motion) str_extract(tight, "(?i)(?:toshow|showthat|reverse).*") else str_extract(tight, "(?i)P.?assed(?:on)?SecondReading.*?(?=Laidover|Lost|Postponed|Referred|TheChairman|TheadoptionOn|Asshown|$)")
      if (is.na(part)) return(FALSE)
      listed <- bills_named(part, year, motion)
      any(listed$chamber == chamber & listed$number == number)
    })
    own <- bind_rows(own, whole[named, ])
  }
  own |> arrange(line)
}

CUES <- c(
  "postponedindefinitely" = "Postponed indefinitely",
  "ordered(re)?(engrossed|revised)" = "Passed second reading",
  "laidover|layover" = "Laid over",
  "(re-?)?referredtothecommittee" = "Referred to committee",
  "committeeon|finance|judiciary|appropriations|localgovernment|veterans|businessaffairs|education|healthandhuman|health,environment|agriculture|transportation|informationandtech|information&tech" = "Introduced and assigned to committee"
)
journal_history <- function(journal, items, chamber, number, year, house) {
  body <- if (house == "H") "House: " else "Senate: "
  entries <- map(seq_len(nrow(items)), \(i) {
    text <- str_to_lower(squeeze(str_c(journal$lines$text[journal$lines$line >= items$line[i] & journal$lines$line <= items$end[i]], collapse = "")))
    if (any(journal$votes$line > items$line[i] & journal$votes$line <= items$end[i] & !journal$votes$whole)) return(NULL)
    hit <- which(str_detect(text, names(CUES)))
    if (length(hit) == 0) return(NULL)
    label <- unname(CUES[hit[1]])
    if (label == "Passed second reading" && str_detect(text, "asamended,?ordered")) label <- "Passed second reading as amended"
    tibble(line = items$line[i], action = label)
  }) |> list_rbind()
  # a bill is introduced once per chamber, in a short entry; the same words later on are part of a longer text
  if (nrow(entries) > 0) {
    first_entry <- entries$line == min(items$line)
    intro <- entries$action %in% c("Introduced and assigned to committee", "Referred to committee")
    entries <- entries |>
      mutate(action = if_else(first_entry & intro, "Introduced and assigned to committee", action)) |>
      filter(action != "Introduced and assigned to committee" | first_entry)
  }
  # committee reports name the bill at the start of the sentence: "HB01-1307 be referred favorably to ..."
  tight <- str_replace_all(journal$lines$tight, c("(?<=B)[OQ]" = "0", "1(\\d) (\\d)" = "1\\1\\2"))
  spot <- str_c(chamber, "B0?", as.integer(str_sub(year, 3, 4)), "-?0*", number, "(?!\\d).{0,2}be(?=am|re|po|\\d|$)")
  reports <- map(which(str_detect(tight, spot)), \(i) {
    text <- str_to_lower(str_c(str_remove_all(journal$lines$text[i:min(i + 6, nrow(journal$lines))], "\\s"), collapse = ""))
    text <- str_sub(text, str_locate(text, str_to_lower(str_remove(spot, fixed("(?=am|re|po|\\d|$)"))))[, 1], -1) |> str_sub(1, 260)
    # the committee's name runs down the left margin of a Senate report: "be 3 Government postponed indefinitely"
    action <- case_when(
      str_detect(text, "^.{0,16}be.{0,14}postponedindef") ~ "Committee report: postpone indefinitely",
      str_detect(text, "referred") & str_detect(text, "appropriations") ~ "Committee report: refer to Appropriations",
      str_detect(text, "referred|recommend") & str_detect(text, "whole") ~ "Committee report: refer to the Committee of the Whole",
      str_detect(text, "referred") ~ "Committee report: refer to another committee"
    )
    if (is.na(action)) NULL else tibble(line = journal$lines$line[i], action = if_else(str_detect(text, "^.{0,16}be.?amended"), str_c(action, ", as amended"), action))
  }) |> list_rbind()
  found <- bind_rows(entries, reports)
  if (nrow(found) == 0) return(found)
  found <- found |> mutate(action = str_c(body, action), date = journal$lines$date[match(line, journal$lines$line)]) |> arrange(line)
  for (i in which(is.na(found$date))) found$date[i] <- page_date(str_c(house, year), journal$lines$page[match(found$line[i], journal$lines$line)])
  # undated lines after the last dated one are the volume's index
  filter(found, line <= max(journal$lines$line[!is.na(journal$lines$date)]))
}

# Second reading ----------------------------------------------------------
# A vote whose grid does not agree with its count is read again from the page image with tesseract, after removing the
# ruled lines around the grid. Images: journal_pages/<volume>-<page>.png, or cut from journal_pages/<volume>.pdf
PAGES_PATH <- path(CACHE_PATH, "journal_pages")
Sys.setenv(OMP_THREAD_LIMIT = 1)
ENGINE <- tesseract::tesseract("eng", options = list(tessedit_pageseg_mode = 6, preserve_interword_spaces = 1))

remove_rules <- function(image) {
  dark <- image < .6
  long_runs <- \(x, n) {
    total <- cbind(0, t(apply(x, 1, cumsum)))
    hit <- total[, (n + 1):ncol(total)] - total[, 1:(ncol(total) - n)] >= .97 * n
    starts <- matrix(0, nrow(x), ncol(x) + 1)
    starts[, seq_len(ncol(hit))] <- hit
    ends <- matrix(0, nrow(x), ncol(x) + 1)
    ends[, seq_len(ncol(hit)) + n] <- hit
    t(apply(starts - ends, 1, cumsum))[, seq_len(ncol(x))] > 0
  }
  rules <- dark & long_runs(dark, 110)
  # ends and ragged edges of a rule: shorter runs within six rows of it
  near <- rules
  for (k in 1:6) near <- near | rbind(rules[-seq_len(k), ], matrix(FALSE, k, ncol(rules))) | rbind(matrix(FALSE, k, ncol(rules)), rules[seq_len(nrow(rules) - k), ])
  near <- long_runs(near, 30) | near
  image[rules | (near & dark & long_runs(dark, 32)) | (dark & t(long_runs(t(dark), 130)))] <- 1
  image
}

# The page's text three times: from the cleaned image, from it enlarged, and from the image as it is
read_image <- function(volume, page) {
  cached <- path(PAGES_PATH, glue("{volume}-{page}.txt"))
  if (file_exists(cached)) return(str_split_1(read_file(cached), "\f"))
  image <- path(PAGES_PATH, glue("{volume}-{page}.png"))
  pdf <- path(PAGES_PATH, glue("{volume}.pdf"))
  if (!file_exists(image) && file_exists(pdf)) system2("pdftoppm", c("-r", 300, "-gray", "-png", "-singlefile", "-f", page, "-l", page, shQuote(pdf), shQuote(path_ext_remove(image))))
  padded <- path(PAGES_PATH, glue("{volume}-{str_pad(page, 4, pad = '0')}.png"))
  if (!file_exists(image)) image <- padded
  if (!file_exists(image)) return(character())
  pixels <- png::readPNG(image)
  if (length(dim(pixels)) == 3) pixels <- pixels[, , 1]
  cleaned <- file_temp(ext = "png")
  pixels <- remove_rules(pixels)
  png::writePNG(pixels, cleaned)
  larger <- file_temp(ext = "png")
  rows <- seq(1, nrow(pixels), by = 2 / 3)
  columns <- seq(1, ncol(pixels), by = 2 / 3)
  blend <- \(x, at) x[floor(at), ] * (1 - at %% 1) + x[pmin(floor(at) + 1, nrow(x)), ] * (at %% 1)
  png::writePNG(t(blend(t(blend(pixels, rows)), columns)), larger)
  read <- map_chr(c(cleaned, larger, image), \(x) tesseract::ocr(x, ENGINE))
  write_file(str_c(read, collapse = "\f"), cached)
  read
}

# Spellings and stray marks particular to tesseract
TIDY <- c(
  "[\u00a5]" = "Y", "(?<=\\s|^)[\\\\|{\\[j]?[I1]?s[gec]ar\\b" = "Isgar", "\\bPen?(?=\\s{2,})" = "Penry", "[|!_/()\\[\\]{}~=\u00ab\u00bb*:;.'\"\u2018\u2019\u201c\u201d\u00b0\u00a2\\\\]" = " ",
  "\\bHBO{1,2}(?=\\d)" = "HB0", "(?<![A-Z])[$5]B[O0]{1,2}(?=\\d)" = "SB0", "\\bHB00(?=\\d)" = "HB0", "\\bGrofit\\b" = "Groff", "\\bKeelller\\b|\\bKeeler\\b" = "Keller", "\\bMa(?=\\s)" = "May",
  "(?<=\\s)[\u2014\u2013-]+ ?[sS]?(?=\\s*[YNEA]\\W?\\s)" = " ", "(?<=\\s)[sSLilrj1I]?([YNEA])(oo?|[esYNlI1ij])?[,)]?(?=\\s|$)" = "\\1", "(?<=\\s)([YNE])[i1lIL]?(?=(Isgar|Mr|Linkhart)\\b)" = "\\1 ", "(?<=\\s)y(?=\\s|$)" = "Y", "(?<=\\s)[a-z\u00e9](?=\\s)" = " "
)

# the date in the page's own header, for a page the library's text left undated
page_date <- function(volume, page) {
  top <- squeeze(str_c(head(str_split_1(c(read_image(volume, page), "")[1], "\n"), 5), collapse = " "))
  found <- str_match(top, str_c("(?i)Jou.{1,40}Day.{0,4}?(", MONTHS, ")(\\d{1,2})[,.]?", str_sub(volume, 2)))
  make_date(as.integer(str_sub(volume, 2)), match(str_to_title(found[2]), month.name), as.integer(found[3]))
}

read_again <- function(vote, journal, volume, number, chamber) {
  first <- journal$lines |> filter(line == vote$line)
  on_page <- journal$votes$page == vote$page
  starts_here <- vote$entry %in% journal$lines$line[journal$lines$page == vote$page]
  texts <- read_image(volume, vote$page)
  # the grid of the last vote on a page may run over
  more <- if (vote$line == max(journal$votes$line[on_page])) read_image(volume, vote$page + 1L) else character()
  readings <- map(seq_along(texts), \(k) {
    raw <- str_split_1(str_c(texts[k], if (length(more) >= k) more[k] else "", sep = "\n"), "\n") |> str_replace_all(TIDY)
    # the Senate's line numbers, but not a count right after ABSENT
    if (str_detect(volume, "^S")) raw <- if_else(str_detect(raw, "ABSENT\\W*[\\dOo]{1,2}\\W*$"), raw, str_remove(raw, "(?<=\\s)\\W*[\\dOoaegilsS]{1,2}\\W*$"))
    page <- tibble(line = seq_along(raw), page = vote$page, raw, text = str_remove(raw, "^\\s{0,8}\\d(\\s?\\d)?(?=\\s|$)"), tight = squeeze(raw), is_header = FALSE, date = vote$date, seats = first$seats, year = first$year)
    votes <- find_votes(page)
    if (nrow(votes) == 0) return(NULL)
    entry <- find_headings(page)
    votes$entry <- map_int(votes$line, \(l) max(c(0L, entry$line[entry$line <= l])))
    page_end <- length(str_split_1(texts[k], "\n"))
    # which vote on the page: by place under our bill's own heading; a Committee of the Whole vote by place on the page
    if (vote$whole) {
      votes <- filter(votes, line <= page_end)
      if (nrow(votes) != sum(on_page)) return(NULL)
      votes <- votes[sum(journal$votes$line[on_page] <= vote$line), ]
    } else {
      place <- sum(on_page & journal$votes$entry == vote$entry & journal$votes$line <= vote$line)
      ours <- if (starts_here) entry$line[entry$chamber == chamber & entry$number %in% number] else c(0L, entry$line[entry$chamber == chamber & entry$number %in% number & entry$line <= 4])
      # our bill may have two entries on the page
      same <- journal$entries$line[journal$entries$chamber == chamber & journal$entries$number %in% number & journal$entries$line %in% journal$lines$line[journal$lines$page == vote$page]]
      if (starts_here && length(same) == length(ours)) ours <- ours[same == vote$entry]
      votes <- filter(votes, entry %in% ours, line <= page_end, !find_strays(page, votes))
      if (place == 0 || nrow(votes) != sum(on_page & journal$votes$entry == vote$entry)) return(NULL)
      votes <- votes[place, ]
    }
    # this reading has its own misspellings
    names <- suppressMessages(session_names(votes, journal$members, journal$presiding)) |> bind_rows(journal$names) |> distinct(read, .keep_all = TRUE) |> arrange(desc(nchar(read)))
    # words all in small letters are specks from the ruled cells
    rows <- str_remove_all(votes$rows[[1]], "(?<=\\s|^)[a-z\u00e9]{1,6}(?=\\s|$)")
    votes$grid <- list(read_grid(rows, names))
    votes
  }) |> compact()
  if (length(readings) == 0) return(NULL)
  counts <- bind_rows(list_rbind(readings) |> select(yeas, nays, excused, absent), vote |> select(yeas, nays, excused, absent)) |>
    filter(is.na(yeas) + is.na(nays) + is.na(excused) + is.na(absent) <= 1)
  # each reading's grid alone, then all of them together, where a member read two ways is left out
  grids <- map(readings, \(x) x$grid[[1]])
  together <- list_rbind(c(grids, list(vote$grid[[1]]))) |> distinct() |>
    filter(mark != "-" | all(mark == "-"), .by = name) |> filter(n() == 1, .by = name)
  for (grid in c(grids, list(together))) {
    agrees <- pmap_lgl(counts, \(yeas, nays, excused, absent) grid_matches(grid, yeas, nays, excused, absent, journal$seats))
    if (!any(agrees)) next
    # marks that could be read the first time have to agree
    both <- inner_join(grid, distinct(vote$grid[[1]], name, .keep_all = TRUE), by = "name")
    if (nrow(both) >= 8 && mean(both$mark.x == both$mark.y) < .85) next
    return(list(grid = grid))
  }
  # no complete grid: a count that two readings of the image agree on and that covers every seat
  count <- list_rbind(readings) |> count(yeas, nays, excused, absent) |> filter(n >= 2, yeas + nays + excused + absent == journal$seats)
  if (nrow(count) == 1) list(count = count) else NULL
}

# Everything the two journals hold on one bill
search_journals <- function(chamber, number, year, title, sponsor) {
  map(c("H", "S"), \(house) {
    journal <- JOURNALS[[str_c(house, year)]]
    if (is.null(journal)) return(NULL)
    items <- bill_items(journal$lines, journal$entries, chamber, number, title, sponsor)
    if (nrow(items) > 0) items <- filter(items, accepted)
    if (nrow(items) == 0) items <- tibble(line = integer(), end = integer(), block = character())
    votes <- journal_votes(journal, items, chamber, number, year)
    if (nrow(votes) > 0) {
      # passage straight after a concurrence or conference report is repassage
      settled <- coalesce(lag(votes$kind), "") %in% c("Concur in other chamber's amendments", "Conference committee report adopted") & votes$date == coalesce(lag(votes$date), as.Date("1900-01-01"))
      votes$kind <- if_else(settled & votes$kind %in% "Third reading, final passage", "Repassed as amended", votes$kind)
      votes <- votes |> mutate(
        house = house, grid = map(rows, read_grid, names = journal$names),
        ok = pmap_lgl(list(grid, yeas, nays, excused, absent), grid_matches, seats = journal$seats)
      )
      for (i in which(is.na(votes$date))) votes$date[i] <- page_date(str_c(house, year), votes$page[i])
      again <- map(seq_len(nrow(votes)), \(i) if (votes$ok[i]) NULL else read_again(votes[i, ], journal, str_c(house, year), number, chamber))
      votes <- votes |> mutate(
        reread = map_lgl(again, \(x) !is.null(x$grid)), grid = map2(again, grid, \(x, g) x$grid %||% g), ok = ok | reread,
        across(c(yeas, nays, excused, absent), \(old) map2_int(again, old, \(x, o) x$count[[cur_column()]] %||% o)),
        # an unreadable count is taken from a full, matching grid
        yeas = if_else(ok, map_int(grid, \(g) sum(g$mark == "Y")), yeas), nays = if_else(ok, map_int(grid, \(g) sum(g$mark == "N")), nays),
        other = if_else(ok, map_int(grid, \(g) sum(g$mark %in% c("E", "A", "-"))), excused + coalesce(absent, 0L))
      )
    }
    list(house = house, items = items, votes = votes, history = journal_history(journal, items, chamber, number, year, house))
  }) |> compact()
}

# One bill ----------------------------------------------------------------
write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}
# "by Representative(s) Clapp; also Senator(s) Hernandez-Concerning": members only
entry_sponsors <- function(block, year) {
  parts <- str_match_all(str_squish(block), "(R ?ep|S ?en)[^)]{0,24}\\)?s?\\)? (.*?)(?=; ?also|[-—–]+ ?C ?on|Concern|$)")[[1]]
  found <- map(seq_len(nrow(parts)), \(i) {
    house <- if (str_detect(parts[i, 2], "^R")) "H" else "S"
    forms <- member_forms(filter(MEMBERS, chamber == house, .data$year == as.integer(.env$year)))
    gap <- adist(scan_form(str_split_1(parts[i, 3], ",\\s*")), scan_form(forms$form))
    hit <- apply(gap, 1, \(g) if (min(g) <= 1) forms$label[which.min(g)] else NA_character_)
    tibble(sponsor_name = hit, sponsor_chamber = house)
  }) |> list_rbind()
  found <- drop_na(found)
  if (nrow(found) == 0) NULL else found
}
surname <- function(x) str_remove_all(str_to_lower(str_remove(x, "[ ,].*")), "[^a-z]")

scrape_bill <- function(uuid, year, title, sponsor, text_file) {
  message(uuid)
  chamber <- str_sub(uuid, 7, 7)
  number <- as.integer(str_sub(uuid, 8))
  listed <- DIGEST |> filter(.data$year == .env$year, .data$chamber == .env$chamber, .data$number == .env$number)
  text <- parse_text(text_file)
  if (!is.null(text) && !is.na(text$number[, 1]) && (as.integer(text$number[, 4]) != number || text$number[, 3] != str_sub(year, 3, 4))) text <- NULL
  in_digest <- nrow(listed) == 1
  wording <- coalesce(text$concerning %||% NA, title) |> str_remove("^CONCERNING ")
  journals <- search_journals(chamber, number, year, wording, sponsor)
  items <- map(journals, "items") |> list_rbind()
  if (!in_digest && is.null(text)) {
    # no text and no Digest entry: the journal has to confirm number, sponsor and subject
    stems <- str_extract_all(str_to_lower(title), "[a-z]{4,}")[[1]] |> str_sub(1, 5) |> unique()
    shared <- if (nrow(items) > 0) max(map_dbl(letters_of(items$block), \(b) mean(str_detect(b, fixed(stems))))) else 0
    if (nrow(items) == 0 || !any(items$sponsored) || shared < .5) {
      return(tibble(uuid, found = NA, note = "not in the Digest, so it did not become law; no text, and not confirmed in the journals we have"))
    }
  }
  same <- if (!in_digest && is.null(text)) TRUE else if (in_digest && !is.na(listed$sponsors)) str_detect(str_remove_all(str_to_lower(listed$sponsors), "[^a-z]"), fixed(surname(sponsor))) else surname(sponsor) %in% surname(text$sponsors$sponsor_name) || is.null(text$sponsors)
  entry_title <- if (nrow(items) > 0) str_squish(items$block[1]) |> str_sub(1, 400) else NA_character_
  page_title <- coalesce(listed$title[1], text$concerning %||% NA, entry_title)
  log <- tibble(uuid, found = TRUE, same_bill = same, page_title)
  if (!same) return(mutate(log, same_bill = NA, note = str_c("sponsor differs: ", coalesce(listed$sponsors[1], str_c(text$sponsors$sponsor_name, collapse = "; ")))))

  votes <- map(journals, "votes") |> compact() |> list_rbind()
  if (nrow(votes) > 0) votes <- votes |> mutate(lost = str_detect(after, "^.{0,140}(declaredlost|lessthana|wasnotadopted)"), passed = str_detect(after, "^.{0,140}declared(re)?passed")) |>
    # final passage takes a majority of all members elected
    mutate(lost = lost | (!passed & yeas <= if_else(house == "H", 32L, 17L)))
  events <- map(journals, "history") |> compact() |> list_rbind()
  if (nrow(events) == 0) events <- tibble(line = integer(), date = as.Date(character()), action = character())
  complete <- length(journals) == 2 && !str_c(chamber, number, "-", year) %in% GAP_BILLS
  status <- if (in_digest) {
    if (listed$outcome == "VETOED") "Vetoed" else "Enacted"
  } else {
    final <- if (nrow(votes) > 0) filter(votes, kind %in% c("Third reading, final passage", "Repassed as amended"), lost) else votes
    killed <- filter(events, str_detect(action, "(?i)postponed? indefinitely"))
    if (nrow(killed) > 0) str_c("Postponed Indefinitely (", str_extract(last(killed$action), "^\\w+"), ")") else if (nrow(final) > 0) str_c("Lost on Third Reading (", if (last(final$house) == "H") "House" else "Senate", ")") else "Did not become law"
  }
  ids <- list(uuid = uuid, state = "CO", session = str_c(year, " Regular Session"), state_bill_id = str_c(chamber, "B", str_sub(year, 3, 4), "-", str_pad(number, if (chamber == "H") 4 else 3, pad = "0")))
  url <- glue("{LIBRARY}/ga61509{year}internet.pdf")
  write_output(c(ids, list(title = if (in_digest) coalesce(listed$title, title) else title, description = coalesce(text$concerning %||% NA, page_title), status = status, state_url = as.character(url), votes_covered = if (complete) "member" else "none")), "bill_metadata", uuid)
  history <- if (in_digest) {
    tibble(date = as.character(listed$date), action = str_c(c(APPROVED = "Approved by Governor", SIGNED = "Signed by Governor", VETOED = "Vetoed by Governor", `BECAME LAW` = "Became law without Governor's signature", BECAME = "Became law without Governor's signature")[[listed$outcome]],
                                                                                       if (is.na(listed$chapter)) "" else str_c(", chapter ", listed$chapter)))
  } else {
    tibble(date = character(), action = character())
  }
  # without a matching member list, the printed count must add up to the members then seated
  dated <- if (nrow(votes) > 0) filter(votes, !is.na(date), !is.na(yeas), !is.na(nays), ok | (yeas + nays + excused + absent == seated) %in% TRUE) |> arrange(date, house, line) |> distinct(house, line, .keep_all = TRUE) else votes
  if (nrow(votes) > 0) {
    result <- if_else(!str_c(votes$house, votes$line) %in% str_c(dated$house, dated$line), "unreadable", case_when(votes$reread ~ "members, second reading", votes$ok ~ "members", TRUE ~ "tally only"))
    VOTE_PAGES <<- bind_rows(VOTE_PAGES, tibble(uuid, volume = str_c(votes$house, year), pdf_page = votes$page, end_page = votes$end_page, text_line = votes$line, date = votes$date, vote = votes$kind, result))
  }
  if (nrow(dated) > 0) {
    dated <- dated |> mutate(
      kind = coalesce(kind, "Motion"), name = str_c(uuid, "_", format(date, "%Y%m%d"), "_", row_number()),
      detail = if_else(whole, str_extract(str_squish(words), "(?i)(?:to show|showthat|Passed (?:on )?Second Reading).{0,200}") |> coalesce(""), "")
    )
    unread <- votes |> filter(!str_c(house, line) %in% str_c(dated$house, dated$line), !is.na(kind))
    events <- bind_rows(events, unread |> transmute(date, line, action = str_c(if_else(house == "H", "House: ", "Senate: "), kind, if_else(passed, " (declared passed; count unreadable in the scan)", " (count unreadable in the scan)"))))
    events <- bind_rows(events, dated |> transmute(date, line, action = str_c(if_else(house == "H", "House: ", "Senate: "), kind, " ", yeas, "-", nays)))
    pwalk(dated, \(house, date, kind, detail, yeas, nays, other, grid, ok, name, ...) {
      write_output(c(ids, list(
        chamber = house, date = as.character(date), description = str_squish(str_c(kind, if (detail == "") "" else str_c(": ", detail))), yeas = yeas, nays = nays, other = other,
        roll_call = if (ok) transmute(grid, name = str_to_upper(name), response = unname(c(Y = "Yea", N = "Nay", E = "Excused", A = "Absent", `-` = "Absent")[mark])) else tibble(name = character(), response = character())
      )), "votes", name)
    })
  }
  stale <- setdiff(path_file(dir_ls(path(OUTPUT_PATH, "votes"), regexp = glue("{uuid}_"))), if (nrow(dated) > 0) str_c(dated$name, ".json") else character())
  if (length(stale) > 0) message("  vote files no longer produced: ", str_c(stale, collapse = ", "))
  # an undated action keeps its place among its own journal's actions
  events <- events |>
    mutate(body = str_extract(action, "^\\w+")) |>
    arrange(body, line) |>
    mutate(place = date) |>
    group_by(body) |>
    fill(place, .direction = "downup") |>
    ungroup() |>
    arrange(place, body, line)
  history <- bind_rows(events |> transmute(date = as.character(date), action), history)
  write_output(c(ids, list(history = history)), "bill_history", uuid)
  # without a text, the Digest's prime sponsors are all we have
  sponsors <- text$sponsors
  if (is.null(sponsors) && in_digest) {
    primes <- str_split_1(listed$sponsors, ",\\s*") |> str_to_title()
    sponsors <- tibble(sponsor_name = primes, sponsor_chamber = if (length(primes) == 2) c(chamber, setdiff(c("H", "S"), chamber)) else NA_character_)
  }
  if (is.null(sponsors) && is.null(text) && nrow(items) > 0) sponsors <- entry_sponsors(items$block[nrow(items)], year)
  note <- c(
    if (is.null(sponsors)) "text has no sponsor list; sponsor from our record",
    if (length(journals) < 2) str_c("journals searched: ", if (length(journals) == 0) "none" else map_chr(journals, "house")),
    if (!complete && length(journals) == 2) "House Journal 2002 lacks pages 1572-1811, which hold this bill's concurrence and repassage",
    if (nrow(votes) > nrow(dated)) str_c(nrow(votes) - nrow(dated), " vote(s) with an unreadable date or count, left out (chamber and text line): ", str_c(setdiff(str_c(votes$house, votes$line), str_c(dated$house, dated$line)), collapse = ", "))
  ) |> str_c(collapse = "; ")
  if (length(note) == 0 || note == "") note <- NA_character_
  sponsors <- sponsors %||% tibble(sponsor_name = str_to_title(sponsor), sponsor_chamber = chamber)
  sponsors <- sponsors |> mutate(sponsor_type = if_else(row_number() == 1, "sponsor", "cosponsor"), .after = sponsor_name)
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)
  vote_count <- nrow(dated)
  named_count <- if (vote_count > 0) sum(dated$ok) else 0L
  log |> mutate(status, sponsors = nrow(sponsors), actions = nrow(history), votes = vote_count, member_votes = named_count, note)
}

# Resolutions -------------------------------------------------------------
# Resolutions and constitutional amendments (output_missing), read by hand from the journals. A roll call is read from the
# journal lines given; `chief` is the member printed as Speaker or Mr. President
SVMA <- "State, Veterans, and Military Affairs"
RESOLUTIONS <- list(
  CO2004SJRR10 = list(
    number = "SJR04-010", status = "Adopted by both chambers", sponsors = c("Keller" = "S", "Jahn" = "H"),
    history = c(
      "2004-02-04" = str_glue("Senate: Introduced, referred to {SVMA}"), "2004-03-05" = str_glue("Senate: {SVMA}: amend and refer for final action"),
      "2004-04-29" = "Senate: Adopted as amended 35-0", "2004-04-30" = str_glue("House: Introduced, referred to {SVMA}"),
      "2004-05-04" = str_glue("House: {SVMA}: referred out for final action"), "2004-05-05" = "House: Adopted 59-6"
    ),
    votes = tribble(
      ~chamber, ~date, ~description, ~from, ~to, ~chief,
      "S", "2004-04-29", "Resolution as amended adopted", 71135, 71149, "ANDREWS",
      "H", "2004-05-05", "Resolution adopted", 105420, 105455, "SPRADLEY"
    )
  ),
  CO2006HCR1009 = list(
    number = "HCR06-1009", status = "Postponed Indefinitely (House)",
    sponsors = c(set_names(rep("H", 28), c(
      "Schultheis", "Gardner", "Penry", "Balmer", "Berens", "Cadman", "Clapp", "Cloer", "Crane", "Decker", "Harvey", "Hefley", "Hoppe", "Kerr, J", "King",
      "Knoedler", "Larson", "Liston", "Lundberg", "Massey", "May, M", "McCluskey", "Rose", "Stengel", "Sullivan", "Welker", "White", "Witwer"
    )), "McElhany" = "S"),
    history = c("2006-04-20" = str_glue("House: Introduced, referred to {SVMA}"), "2006-04-26" = str_glue("House: {SVMA}: postponed indefinitely"))
  ),
  CO2008HCR1001 = list(
    number = "HCR08-1001", status = "Lost on Second Reading (House)", sponsors = c("Weissmann" = "H"),
    history = c(
      "2008-02-19" = str_glue("House: Introduced, referred to {SVMA}"), "2008-03-07" = str_glue("House: {SVMA}: referred to the Committee of the Whole"),
      "2008-04-02" = "House: Lost on Second Reading (no count printed)"
    )
  ),
  CO2008HR1006 = list(
    number = "HR08-1006", status = "Adopted by the House", sponsors = c("Balmer" = "H"),
    history = c(
      "2008-01-30" = str_glue("House: Introduced, referred to {SVMA}"), "2008-03-07" = str_glue("House: {SVMA}: amend and refer out for final action"),
      "2008-03-20" = "House: Adopted as amended 39-26"
    ),
    votes = tribble(
      ~chamber, ~date, ~description, ~from, ~to, ~chief,
      "H", "2008-03-20", "Resolution as amended adopted", 50708, 50738, "ROMANOFF"
    )
  )
)
# misprints in these three grids, and the names our other Colorado lists use
RESOLUTION_NAMES <- c("Lambom" = "LAMBORN", "Hagedom" = "HAGEDORN", "W indels" = "WINDELS", "Garza-Hicks" = "HICKS")

read_resolution_vote <- function(chamber, year, from, to, chief) {
  lines <- read_lines(path(JOURNAL_PATH, glue("CO_{chamber}{year}.txt.gz")), progress = FALSE)[from:to]
  at <- str_which(lines, "YES[ _]*\\d")[1]
  printed <- as.integer(str_match(lines[at], "YES[ _]*(\\d+)\\s+NO[ _]*(\\d+)")[2:3])
  rows <- lines[(at + 1):(str_which(lines, "Co-sponsors")[1] - 1)] |> str_remove("^\\s*\\d{1,2}\\s") |> str_replace_all("_", " ")
  found <- str_match_all(rows, "([A-Z][A-Za-z.'\\- ]+?)\\s+([YN])(?=\\s|$)") |> do.call(what = rbind)
  name <- str_squish(found[, 2])
  name <- case_when(
    name %in% c("Speaker", "Sneaker", "Mr. P resident") ~ chief,
    name %in% names(RESOLUTION_NAMES) ~ unname(RESOLUTION_NAMES[name]),
    name == "McFadyen" & year == 2008 ~ "MCFAYDEN",
    TRUE ~ str_to_upper(str_replace(name, " ([A-Z])\\.?$", ", \\1"))
  )
  roll <- tibble(name, response = unname(c(Y = "Yea", N = "Nay")[found[, 3]]))
  stopifnot(c(sum(roll$response == "Yea"), sum(roll$response == "Nay")) == printed, !duplicated(roll$name))
  roll
}

write_resolution <- function(uuid, year, title) {
  bill <- RESOLUTIONS[[uuid]]
  ids <- list(uuid = uuid, state = "CO", session = str_c(year, " Regular Session"), state_bill_id = bill$number)
  write_output(c(ids, list(title = title, description = title, status = bill$status, state_url = NA, votes_covered = "member")), "bill_metadata", uuid)
  write_output(c(ids, list(history = tibble(date = names(bill$history), action = unname(bill$history)))), "bill_history", uuid)
  sponsors <- tibble(sponsor_name = names(bill$sponsors), sponsor_type = if_else(seq_along(bill$sponsors) == 1, "sponsor", "cosponsor"), sponsor_chamber = unname(bill$sponsors))
  write_output(c(ids, list(sponsors = sponsors)), "sponsors", uuid)
  for (i in seq_len(NROW(bill$votes))) {
    vote <- bill$votes[i, ]
    roll <- read_resolution_vote(vote$chamber, year, vote$from, vote$to, vote$chief)
    tally <- list(yeas = sum(roll$response == "Yea"), nays = sum(roll$response == "Nay"), other = 0L)
    write_output(c(ids, as.list(select(vote, chamber, date, description)), tally, list(roll_call = roll)), "votes", str_c(uuid, "_", str_remove_all(vote$date, "-"), "_", i))
  }
  tibble(
    uuid, found = TRUE, same_bill = TRUE, page_title = title, status = bill$status, sponsors = nrow(sponsors), actions = length(bill$history),
    votes = NROW(bill$votes), member_votes = NROW(bill$votes), note = "read by hand from the House and Senate Journals"
  )
}

# Run ---------------------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "CO_bills_to_process.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
by_hand <- filter(bills, uuid %in% names(RESOLUTIONS))
bills <- filter(bills, !uuid %in% names(RESOLUTIONS))
DIGEST <- map(sort(unique(bills$year)), read_digest) |> list_rbind()
# Members by chamber and year, from the election-roll-call legislator panel, corrected from the journals:
# `plain`: the member printed without an initial while the other had no seat yet (James Kerr, until March 2006)
# Isgar had taken Jim E. Dyer's seat, and Entz that of Dennis, before the 2002 session;
# Robert Witwer held John Witwer's seat from June 2005; Andrew Kerr was sworn in on 2006-03-24 after Betty Boyd resigned
MEMBERS <- read_csv("CO/output/CO_members.csv", show_col_types = FALSE, na = "") |>
  filter(!(year == 2005 & name == "ANDREW KERR"), !(year == 2006 & name == "JOHN P. WITWER"), !(year == 2002 & name %in% c("JIM E. DYER", "GINETTE DENNIS"))) |>
  add_row(chamber = "H", year = 2006, last = "BOYD", first = "BETTY", name = "BETTY ANN BOYD") |>
  mutate(plain = year == 2006 & name == "JAMES KERR")
# House Journal 2002 skips from page 1571 to 1812; its index puts this bill's concurrence on page 1746
GAP_BILLS <- "H1307-2002"
wanted <- expand_grid(chamber = c("H", "S"), year = sort(unique(bills$year))) |> filter(file_exists(path(JOURNAL_PATH, glue("CO_{chamber}{year}.txt.gz"))))
JOURNALS <- parallel::mcmapply(load_journal, wanted$chamber, wanted$year, mc.cores = 3, mc.preschedule = FALSE, SIMPLIFY = FALSE) |> set_names(str_c(wanted$chamber, wanted$year))
VOTE_PAGES <- tibble()
resolutions <- pmap(select(by_hand, uuid, year, title), write_resolution) |> list_rbind()
results <- pmap(select(bills, uuid, year, title, sponsor, text_file), \(uuid, ...) {
  tryCatch(scrape_bill(uuid, ...), error = \(e) {
    message("  failed: ", conditionMessage(e))
    tibble(uuid, found = NA, note = conditionMessage(e))
  })
}) |>
  list_rbind() |>
  bind_rows(resolutions)
write_csv(results, path(OUTPUT_PATH, "CO_scrape_log.csv"), na = "")
# where in the journal scans each vote stands, so that any vote can be checked against its page
if (nrow(VOTE_PAGES) > 0) write_csv(VOTE_PAGES, path(CACHE_PATH, "vote_pages.csv"), na = "")
message(sum(results$same_bill %in% TRUE), " of ", nrow(results), " bills written")
message(sum(results$votes, na.rm = TRUE), " votes, ", sum(results$member_votes, na.rm = TRUE), " with members")
