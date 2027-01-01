##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape SC bills (metadata, history, sponsors, votes), 2001-2010
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Bill pages give status, sponsors and history; votes come from the House and Senate journals the history links to.
# Pages are cached in SC/intermediate/{bills,journals}, so a rerun only fetches what is missing.
# Usage (from the repo root): Rscript --no-init-file SC/code/scrape_bills.R

rm(list = ls())

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(glue)
library(fs)

SITE <- "https://www.scstatehouse.gov"
CACHE_PATH <- "SC/intermediate"
# BILL_FOLDER=SC/output_missing runs the bill list in that folder and writes there
OUTPUT_PATH <- Sys.getenv("BILL_FOLDER", "SC/output")
SESSIONS <- c("2001_2002" = 114, "2003_2004" = 115, "2005_2006" = 116, "2007_2008" = 117, "2009_2010" = 118)
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(path(CACHE_PATH, c("bills", "journals")))

# Functions ---------------------------------------------------------------
# NULL when the site has no such page; any other failure is an error
fetch_page <- function(url, file) {
  if (!file_exists(file)) {
    response <- request(url) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 1) |>
      req_timeout(120) |>
      req_retry(max_tries = 5) |>
      req_error(is_error = \(r) resp_status(r) != 404 && resp_status(r) >= 400) |>
      req_perform()
    if (resp_status(response) == 404) return(NULL)
    body <- resp_body_raw(response)
    if (!str_detect(from_latin(body), "General Assembly")) stop("unexpected page: ", url)
    temp <- path_ext_set(file, "part")
    writeBin(body, temp)
    file_move(temp, file)
  }
  from_latin(readBin(file, "raw", file_size(file)))
}

from_latin <- function(bytes) {
  text <- rawToChar(bytes[bytes != as.raw(0)])
  str_remove_all(coalesce(iconv(text, "UTF-8", "UTF-8"), iconv(text, "CP1252", "UTF-8", sub = " ")), "\r")
}

plain <- function(html) {
  html |>
    str_remove_all("<[^>]*>") |>
    str_replace_all(c("&nbsp;" = " ", "&quot;" = "\"", "&lt;" = "<", "&gt;" = ">", "&#39;|&#146;" = "'", "&amp;" = "&"))
}

# "J.R. Smith", "J. Verne Smith" -> "Smith, J.R.", "Smith, J. Verne"; "Smith, W.D." stays
surname_first <- function(name) {
  name <- str_squish(str_remove_all(name, "[*+]")) |> str_remove("[,.;]$") |> str_squish()
  name <- if_else(str_detect(name, ", ?([A-Z]\\.? ?)*[A-Z]$"), str_c(name, "."), name)
  parts <- str_match(name, "^((?:[A-Z]\\. ?)+(?:[A-Z][a-z]+ )?)([A-Z][^,]+)$")
  if_else(is.na(parts[, 1]), name, str_c(parts[, 3], ", ", str_squish(parts[, 2])))
}

# 2001-2002: tagged fields, history newest first, committee and member names in their own columns
parse_history_old <- function(page) {
  lines <- page |> str_match(regex('name="hist">.*?____________\\n(.*?)<a name="vers">', dotall = TRUE)) |> pluck(2) |> plain() |> str_split_1("\\n")
  lines <- lines[str_squish(lines) != ""]
  starts <- str_detect(lines, "^(House|Senate|------|Journal)\\s+\\d{8}")
  tibble(line = lines, entry = cumsum(starts)) |>
    filter(entry > 0) |>
    summarise(
      chamber = str_extract(line[1], "^\\S+"),
      date = ymd(str_extract(line[1], "\\d{8}")),
      action = str_squish(str_c(str_sub(line, 19, 57), collapse = " ")),
      names = str_squish(str_c(str_squish(str_sub(line, 66)) |> discard(\(x) x == ""), collapse = ", ")),
      .by = entry
    ) |>
    mutate(action = if_else(names == "", action, str_c(action, " ", names))) |>
    arrange(desc(entry)) |>
    select(chamber, date, action)
}

# 2003 on: one fixed-width list, oldest first
parse_history_new <- function(page) {
  lines <- page |> str_match(regex("HISTORY OF LEGISLATIVE ACTIONS.*?-{20,}\\n(.*?)</pre>", dotall = TRUE)) |> pluck(2) |> plain() |> str_split_1("\\n")
  lines <- lines[str_squish(lines) != ""]
  starts <- str_detect(lines, "^\\s*\\d{1,2}/\\d{1,2}/\\d{4}")
  tibble(line = lines, entry = cumsum(starts)) |>
    filter(entry > 0) |>
    summarise(text = str_squish(str_c(line, collapse = " ")), .by = entry) |>
    transmute(
      chamber = coalesce(str_match(text, "^\\S+ (House|Senate) ")[, 2], "------"),
      date = mdy(str_extract(text, "^\\S+")),
      action = text |> str_remove("^\\S+ ((House|Senate) )?") |> str_remove("\\s*[HS]J(-\\d+)?$")
    )
}

parse_bill <- function(page) {
  old <- str_detect(page, "<BIX>")
  field <- \(tag) str_squish(plain(str_match(page, regex(str_c("<", tag, ">(.*?)</", tag, ">"), dotall = TRUE))[, 2]))
  if (old) {
    origin <- str_sub(field("INB"), 1, 1)
    sponsors <- field("SPO")
    title <- field("SU1")
    actions <- parse_history_old(page)
  } else {
    top <- plain(str_match(page, regex("STATUS INFORMATION</b>(.*?)HISTORY OF LEG", dotall = TRUE))[, 2])
    origin <- coalesce(str_match(page, "<b>\\s*([HS])\\. ?\\d+\\s*</b>")[, 2], str_match(page, "\\(A\\d+, ?R\\d+, ?([HS])\\d+\\)")[, 2])
    sponsors <- str_match(top, regex("Sponsors: (.*?)\\n\\s*(Document Path|Companion|Introduced|\\n)", dotall = TRUE))[, 2] |> str_squish()
    title <- str_squish(str_match(top, "Summary: (.*)")[, 2])
    actions <- parse_history_new(page)
  }
  sponsors <- sponsors |>
    str_remove("^(Reps?\\.|Senators?) ") |>
    str_split_1(",? and |, ?") |>
    str_squish() |>
    discard(\(x) is.na(x) || x == "")
  text <- str_squish(plain(str_remove(page, regex("^.*?(HISTORY OF LEGISLATIVE ACTIONS|name=\"full\">)", dotall = TRUE))))
  long_title <- str_match(text, "\\b((?:TO|PROPOSING|MEMORIALIZING) [A-Z][^a-z]{15,}.*?)(?= ?(?:Whereas|Be it (?:enacted|resolved|therefore)|Amend Title))")[, 2]
  list(origin = origin, title = title, long_title = str_trunc(coalesce(long_title, title), 4000), text = text, sponsors = sponsors, actions = actions)
}

# Motions to end the day's sitting, made while a bill was being debated
is_adjournment <- function(before) {
  motion <- str_extract(before, regex("[^.]*\\bmoved (?!.*\\bmoved ).*$", dotall = TRUE))
  coalesce(str_detect(motion, regex("(house|senate) (do now |stand |now )*(adjourn|recede|recess)", ignore_case = TRUE)), FALSE)
}

# The question voted on, from the sentences just before the tally, and the result the journal prints
describe_vote <- function(before, after) {
  sentences <- before |>
    str_replace_all(c("\\b(Reps?|Nos?|Doc|Dr|Mr|Mrs|Jr|Sr)\\." = "\\1\u00a7", "\\b([ap])\\.m\\." = "\\1\u00a7m\u00a7")) |>
    str_split_1("(?<=[a-z0-9\u00a7]{2}\"?|\\?\")\\. |(?<=\\?\") ") |>
    str_replace_all("\u00a7", ".") |>
    str_squish()
  demand <- last(sentences)
  asked <- "\\bmoved\\b|\\bquestion (then |now )?(was|is|recurred|before)|question was put|on the passage of"
  settled <- "which was (agreed|adopted|rejected|tabled|not)|objected|^So, |^Total"
  open <- sentences |> keep(\(x) str_detect(x, asked) & !str_detect(x, settled)) |> last()
  poll <- str_extract(before, regex("poll of the [a-z ,&]*committee", ignore_case = TRUE))
  question <- case_when(
    !is.na(poll) ~ poll,
    str_detect(demand, asked) ~ demand,
    str_detect(demand, "Rule 7\\.7") ~ "Passage at this reading (House Rule 7.7 roll call)",
    .default = open
  ) |>
    str_remove(regex(",? *(the yeas and nays were taken|the \"?ayes\"? and \"?nays\"? were).*$", ignore_case = TRUE)) |>
    str_remove("^.*?Total-+\\d+ ") |>
    str_remove("^.*(?=\\b(Rep\\.|Senator) [A-Z][A-Za-z. '-]+ moved )") |>
    str_remove("^Pursuant to the provisions of the Constitution.*passage of") |> str_squish()
  if (!is.na(question) && str_detect(demand, "provisions of the Constitution the yeas")) question <- "Passage of the Joint Resolution (roll call required by the Constitution)"
  result <- if (after == "not stated") NA else after
  str_c(c(coalesce(question, if (is.na(result)) "Roll call, question not identified" else "Question not stated"), if (!is.na(result)) str_c("Result: ", result)), collapse = ". ") |>
    str_replace_all("\\.\\. ", ". ")
}

# Floor actions printed without a journal link (bills are prefiled between sittings, so those days have none); the folder carries the session year, and November and December
# sittings belong to the next one
journal_links <- function(page, actions, dir) {
  printed <- str_extract_all(page, "/sess[0-9_-]+/[hs]j[0-9]{2}/[0-9]+[a-z0-9]*\\.htm")[[1]]
  built <- actions |>
    filter(!any(str_detect(action, regex("prefiled", ignore_case = TRUE))), .by = c(chamber, date)) |>
    filter(chamber %in% c("House", "Senate"), !str_detect(action, regex("subcommittee|sponsor|scrivener", ignore_case = TRUE))) |>
    distinct(chamber, date) |>
    mutate(folder = str_c(str_to_lower(str_sub(chamber, 1, 1)), "j", str_sub(year(date) + (month(date) >= 11), 3, 4))) |>
    glue_data("/{dir}/{folder}/{format(date, '%Y%m%d')}.htm")
  unique(c(printed, built))
}

# Journals: every recorded vote with the bill it was taken on. A bill link or a heading naming a bill opens that bill's
# section; headings that start other business close it.
GROUPS <- c(
  "voted in the affirmative|^ayes\\b|^yeas\\b" = "Yea", "voted in the negative|^nays\\b" = "Nay",
  "^(not voting|abstain)" = "NV", "^present" = "NV", "^(excused|on leave)" = "Excused", "^absent" = "Absent"
)

parse_journal <- function(file, page) {
  spots <- \(pattern, type) str_locate_all(page, regex(pattern, ignore_case = TRUE, dotall = TRUE))[[1]] |> as_tibble() |> mutate(type = type)
  events <- bind_rows(
    spots("<a href=\"/billsearch\\.php\\?billnumbers=\\d+[^>]*>", "link"),
    spots("<center>.*?</center>", "heading"),
    spots("submitted an? [a-z ,]*report[a-z ,]* on:", "report"),
    spots("those who voted in the (affirmative|negative) (are|is):?|not voting:?<", "list"),
    spots("<pre>.*?</pre>", "names"),
    # short lists are sometimes plain text between the label and the total
    spots("(?<=</pre>|</center>|\\b(are|is):<br>)\\s*(<p>\\s*)?(?!those who)[A-Z](?:[^<:]|<br>){2,250}(<p>\\s*)?(?=<center><b>\\s*Total ?-)", "names"),
    spots("\\b(yeas|ayes)[ :]*\\d+\\s*[;,]\\s*nays[ :]*\\d+", "tally")
  ) |>
    mutate(text = str_sub(page, start, end)) |>
    arrange(start)
  bill <- NA_character_
  votes <- list()
  current <- NULL
  group <- NA_character_
  closed <- 0
  for (i in seq_len(nrow(events))) {
    event <- events[i, ]
    words <- str_squish(plain(event$text))
    if (event$type == "link") {
      bill <- str_match(event$text, "billnumbers=(\\d+)")[, 2]
      group <- NA
    } else if (event$type == "report") {
      # the next link names the bill reported; an invitation or appointment has none
      bill <- NA
    } else if (event$type == "heading") {
      named <- str_match_all(words, "\\b[HS]\\. ?(\\d+)\\b")[[1]]
      if (nrow(named) > 0) bill <- named[nrow(named), 2]
      if (str_detect(words, regex("^(introduction|first reading|motion period|motion adopted|recurrence|the senate proceeded to (a call|the)|adjournment|ratification|roll call|reports? of (standing )?committee|message from|concurrence$|locally|time fixed)", ignore_case = TRUE))) bill <- NA
    } else if (event$type == "tally") {
      count <- as.integer(str_match(words, regex("(\\d+)\\D+(\\d+)$"))[, 2:3])
      if (!is.null(current)) votes <- append(votes, list(current))
      back <- max(1, event$start - 3000, closed)
      current <- list(file = file, bill = bill, yeas = count[1], nays = count[2], names = tibble(name = character(), response = character()),
                      before = str_squish(plain(str_remove(str_sub(page, back, event$start - 1), "^[^<]*>"))),
                      end = event$end)
      # some headings run the tally and the first list's label together
      group <- if (str_detect(str_sub(page, event$end + 1, event$end + 120), regex("^[^/]*(<br>|<p>|\\s)*ayes\\s*</", ignore_case = TRUE))) "Yea" else NA
      closed <- event$end
    }
    if (event$type %in% c("heading", "list") && !is.null(current)) {
      last_line <- str_trim(str_remove_all(words, regex("total ?-+ ?\\d+\\.?|^.*;[^;]*\\d+ ", ignore_case = TRUE)))
      hit <- which(str_detect(last_line, regex(names(GROUPS), ignore_case = TRUE)))
      if (length(hit) > 0) group <- GROUPS[[hit[1]]]
      else if (event$type == "heading" && !str_detect(words, regex("^total", ignore_case = TRUE)) && nrow(current$names) > 0) group <- NA
    }
    if (event$type == "names" && !is.null(current) && !is.na(group)) {
      listed <- plain(str_replace_all(event$text, "<br>|<p>|&nbsp;", "\n")) |> str_split_1("\\n") |> str_split(" {2,}") |> unlist() |> str_squish() |> discard(\(x) x == "")
      current$names <- bind_rows(current$names, tibble(name = surname_first(listed), response = group))
      closed <- event$end
      current$end <- event$end
    }
  }
  if (!is.null(current)) votes <- append(votes, list(current))
  map(votes, \(vote) {
    # what was voted on: the last sentences before the tally and the outcome printed after the lists
    vote$before <- vote$before |> str_remove(regex("\\W*(poll of[^.]*)?$", ignore_case = TRUE)) |> str_trunc(450, side = "left", ellipsis = "...")
    vote$after <- str_squish(plain(str_sub(page, vote$end + 1, vote$end + 1500))) |> str_remove_all(regex("(total ?-+ ?\\d+|\\bnays\\b(?= ?(total|$))|those who voted in the negative are:?)\\W*", ignore_case = TRUE)) |>
      str_remove("^\\W*(This|These) Senators? (was|were) not present.*?(unanimous consent|leave of the Senate)\\.") |> str_squish() |> str_extract("^.*?[a-z0-9]{2}\\.(?= |$)") |> coalesce("not stated") |> str_trunc(300)
    vote
  })
}

find_status <- function(actions) {
  text <- str_c(actions$action, collapse = " | ")
  has <- \(pattern) str_detect(text, regex(pattern, ignore_case = TRUE))
  final <- actions |> filter(!str_detect(action, regex("scrivener|co-sponsor|added as sponsor|removed as sponsor", ignore_case = TRUE))) |> slice_tail(n = 1)
  case_when(
    has("act no\\.") ~ "Enacted",
    has("signed by governor|became law|effective date") & !has("veto") ~ "Enacted",
    has("(returned to (house|senate) with|received from (house|senate) with) concurrence|adopted by the general assembly") ~ "Enacted (resolution adopted by both chambers)",
    has("vetoed by|veto sustained") ~ "Vetoed",
    .default = str_c(if_else(final$chamber %in% c("House", "Senate"), str_c(final$chamber, ": "), ""), final$action)
  )
}

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

# Share of our copy's five-word runs found on the page
text_match <- function(file, text) {
  if (is.na(file) || !file_exists(file)) return(NA_real_)
  runs <- \(x) {
    words <- str_extract_all(str_to_lower(x), "[a-z]+")[[1]]
    if (length(words) < 5) character() else unique(str_c(words, lead(words), lead(words, 2), lead(words, 3), lead(words, 4)))
  }
  # compared from the bill's own title on, past the page header
  ours <- from_latin(readBin(file, "raw", file_size(file))) |> plain() |> str_remove(regex("^.*?(?=\\bTO (AMEND|[A-Z]{3,}) )", dotall = TRUE)) |> runs() |> na.omit()
  if (length(ours) < 20) NA_real_ else mean(ours %in% runs(text))
}

journal_file <- \(link) path(CACHE_PATH, "journals", link |> str_remove("^/sess") |> str_replace("/(..)[0-9]+/", "_\\1_") |> path_ext_set("html"))

scrape_bill <- function(uuid, bill, twin) {
  url <- glue("{SITE}/{bill$dir}/bills/{bill$number}.htm")
  page <- fetch_page(url, path(CACHE_PATH, "bills", glue("{bill$session}_{bill$number}.html")))
  if (is.null(page)) return(tibble(uuid, found = FALSE, same_bill = NA, note = "no bill page"))
  parsed <- parse_bill(page)
  sponsors <- surname_first(parsed$sponsors)
  words <- \(x) unique(str_sub(str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{4,}")[[1]], 1, 5))
  text_share <- text_match(bill$text_file, parsed$text)
  sponsor_match <- str_remove(bill$sponsor, ",.*") %in% str_remove(str_to_lower(sponsors), ",.*")
  title_match <- length(intersect(words(bill$title), words(str_c(parsed$title, " ", parsed$long_title)))) >= 1
  same <- if (!is.na(parsed$origin) && parsed$origin != bill$origin) FALSE else if (coalesce(text_share, 0) >= 0.6 || (sponsor_match && title_match)) TRUE else NA
  base <- tibble(uuid, found = TRUE, same_bill = same, page_title = parsed$title, text_share = round(text_share, 2))
  if (!isTRUE(same)) return(mutate(base, note = "page not confirmed as this bill"))

  actions <- parsed$actions
  status <- find_status(actions)
  links <- journal_links(page, actions, bill$dir)
  # days the bill was passed or agreed to: the journal must name it, or a roll call could be out of sight
  decided <- actions |>
    filter(chamber %in% c("House", "Senate"), str_detect(action, regex("read (second|third)|concurred|non-concurrence|conference (committee )?report.*adopted|veto (overridden|sustained)", ignore_case = TRUE))) |>
    transmute(day = str_c(str_to_lower(str_sub(chamber, 1, 1)), format(date, "%Y%m%d"))) |>
    pull(day)
  unseen <- character()
  missing <- character()
  votes <- map(links, \(link) {
    journal <- tryCatch(fetch_page(str_c(SITE, link), journal_file(link)), error = \(e) NULL)
    if (is.null(journal)) {
      missing <<- c(missing, link)
      return(NULL)
    }
    day <- str_c(str_match(link, "/([hs])j")[, 2], str_extract(path_file(link), "\\d{8}"))
    if (day %in% decided && !str_detect(plain(journal), str_c("[HS]\\. ?", bill$number, "\\b"))) unseen <<- c(unseen, day)
    parse_journal(link, journal) |>
      keep(\(vote) !is.na(vote$bill) && vote$bill == bill$number && !is_adjournment(vote$before)) |>
      map(\(vote) tibble(
        chamber = if (str_detect(link, "/hj")) "H" else "S", date = ymd(str_extract(path_file(link), "\\d{8}")),
        yeas = vote$yeas, nays = vote$nays, description = describe_vote(vote$before, vote$after), names = list(vote$names)
      )) |>
      list_rbind()
  }) |>
    list_rbind()

  if (nrow(votes) > 0) {
    votes <- votes |>
      mutate(
        names = pmap(list(names, yeas, nays), \(names, yeas, nays) {
          good <- sum(names$response == "Yea") == yeas && sum(names$response == "Nay") == nays && !anyDuplicated(names$name)
          if (good) names else names[0, ]
        }),
        other = map_int(names, \(x) sum(!x$response %in% c("Yea", "Nay")))
      ) |>
      arrange(date, chamber != parsed$origin)
  }
  # tallies printed in the history must be among the journal votes
  cited <- actions |>
    mutate(tally = str_match(action, regex("(?:yeas|ayes)\\W*(\\d+)\\W+nays\\W*(\\d+)", ignore_case = TRUE))) |>
    filter(!is.na(tally[, 1])) |>
    transmute(chamber = str_sub(chamber, 1, 1), date, yeas = as.integer(tally[, 2]), nays = as.integer(tally[, 3]), description = action)
  unmatched <- if (nrow(votes) > 0) anti_join(cited, votes, by = c("chamber", "date", "yeas", "nays")) else cited
  if (nrow(unmatched) > 0) {
    votes <- bind_rows(votes, unmatched |> mutate(other = 0L, names = list(tibble(name = character(), response = character()))))
  }

  ids <- list(uuid = uuid, state = "SC", session = glue("{bill$session}th Session, {str_replace(bill$term, '_', '-')}"), state_bill_id = bill$bill_num)
  write_output(c(ids, list(title = parsed$title, description = parsed$long_title, status = status, state_url = url,
                           votes_covered = if (length(c(missing, unseen)) > 0) "none" else "member")), "bill_metadata", uuid)
  write_output(c(ids, list(history = actions |> transmute(date = as.character(date), action = if_else(chamber %in% c("House", "Senate"), str_c(chamber, ": ", action), action)))), "bill_history", uuid)
  write_output(c(ids, list(sponsors = tibble(sponsor_name = sponsors, sponsor_type = if_else(seq_along(sponsors) == 1, "sponsor", "cosponsor")))), "sponsors", uuid)
  for (i in seq_len(nrow(votes))) {
    vote <- votes[i, ]
    write_output(c(ids, list(chamber = vote$chamber, date = as.character(vote$date), description = vote$description, yeas = vote$yeas,
                             nays = vote$nays, other = vote$other, roll_call = vote$names[[1]])),
                 "votes_new", glue("{uuid}_{format(vote$date, '%Y%m%d')}_{i}"))
  }
  note <- c(
    if (!is.na(twin)) str_c("same bill as ", twin),
    if (nrow(unmatched) > 0) str_c(nrow(unmatched), " history tally not found in the journal"),
    if (length(unseen) > 0) str_c("bill not named in the journal of ", str_c(unseen, collapse = " ")),
    if (length(missing) > 0) str_c("journal not available: ", str_c(missing, collapse = " "))
  )
  with_names <- if (nrow(votes) > 0) sum(map_int(votes$names, nrow) > 0) else 0L
  mutate(base, status = status, sponsors = length(sponsors), actions = nrow(actions), votes = nrow(votes),
         member_votes = with_names, note = str_c(note, collapse = "; "))
}

# Bills to scrape ---------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "SC_bills_to_process.csv"), show_col_types = FALSE, col_types = cols(.default = "c")) |>
  mutate(
    session = SESSIONS[term],
    dir = str_c("sess", session, "_", str_replace(term, "_", "-")),
    number = as.integer(str_extract(bill_num, "\\d+")),
    origin = str_sub(bill_num, 1, 1)
  ) |>
  mutate(twin = map_chr(uuid, \(id) first(setdiff(uuid, id), default = NA_character_)), .by = c(session, number, origin))

# votes are built in a side folder and swapped in at the end, so votes/ never holds a partial set
dir_create(path(OUTPUT_PATH, "votes_new"))
file_delete(dir_ls(path(OUTPUT_PATH, "votes_new")))

NOTES <- c(
  SC2007H3827 = "election-day sale of liquor",
  SC2008H4585 = "election-day sale of alcohol",
  SC2008H4229 = "jury lists drawn from voter lists by the State Election Commission: borderline topic"
)
results <- map(seq_len(nrow(bills)), \(i) {
  bill <- as.list(bills[i, ])
  tryCatch(scrape_bill(bill$uuid, bill, bill$twin), error = \(e) tibble(uuid = bill$uuid, found = NA, same_bill = NA, note = str_c("failed: ", conditionMessage(e))))
}) |>
  list_rbind() |>
  select(uuid, found, same_bill, page_title, status, sponsors, actions, votes, member_votes, note, text_share) |>
  mutate(note = if_else(uuid %in% names(NOTES), str_remove(str_c(coalesce(note, ""), "; ", NOTES[uuid]), "^; "), note))
if (anyNA(results$found)) warning(sum(is.na(results$found)), " bills failed: ", str_c(results$uuid[is.na(results$found)], collapse = ", "))
file_delete(dir_ls(path(OUTPUT_PATH, "votes"), glob = "*.json"))
walk(dir_ls(path(OUTPUT_PATH, "votes_new")), \(f) file_move(f, path(OUTPUT_PATH, "votes")))
dir_delete(path(OUTPUT_PATH, "votes_new"))
write_csv(results, path(OUTPUT_PATH, "SC_scrape_log.csv"), na = "")
message(sum(results$found %in% TRUE), " of ", nrow(results), " bills found; ", sum(results$votes, na.rm = TRUE), " votes")
