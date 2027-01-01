##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape MD bills (metadata, history, sponsors, votes), 2001-2009
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Sessions are annual, so the UUID's year is the session year. Pages are cached in MD/intermediate/html; a rerun
# only fetches what is missing.
# Usage (from the repo root): Rscript --no-init-file MD/code/scrape_bills.R

rm(list = ls())
gc()

library(tidyverse)
library(httr2)
library(rvest)
library(jsonlite)
library(fs)

HOST <- "https://mgaleg.maryland.gov"
CACHE_PATH <- "MD/intermediate/html"
OUTPUT_PATH <- "MD/output"
dir_create(path(OUTPUT_PATH, c("bill_metadata", "bill_history", "sponsors", "votes")))
dir_create(CACHE_PATH)

# Roll calls the bill pages do not link (mostly veto overrides, some in the next session), found by date in the site's
# numbered vote pages. Each is still checked against the bill number and the tally in the history.
UNLINKED <- tribble(
  ~uuid, ~url,
  "MD2002S184", "/2002rs/votes/senate/0709.htm",
  "MD2002S184", "/2002rs/votes/senate/0710.htm",
  "MD2005H622", "/2006rs/votes/house/0023.htm",
  "MD2005H622", "/2006rs/votes/senate/0050.htm",
  "MD2005S287", "/2006rs/votes/senate/0020.htm",
  "MD2005S287", "/2006rs/votes/senate/0022.htm",
  "MD2005S287", "/2006rs/votes/senate/0023.htm",
  "MD2005S287", "/2006rs/votes/house/0021.htm",
  "MD2005S444", "/2005rs/votes/senate/1024.htm",
  "MD2005S444", "/2005rs/votes/house/1384.htm",
  "MD2005S478", "/2006rs/votes/senate/0031.htm",
  "MD2005S478", "/2006rs/votes/house/0022.htm",
  "MD2006H1368", "/2006rs/votes/house/1213.htm",
  "MD2006H1368", "/2006rs/votes/senate/1261.htm",
  "MD2006H1674", "/2006rs/votes/house/1214.htm",
  "MD2006H1674", "/2006rs/votes/senate/1259.htm"
)

# Functions ---------------------------------------------------------------
# NULL when the site has no such page; an error (so found = NA) when the request fails
fetch_page <- function(url, name) {
  file <- path(CACHE_PATH, name, ext = "html")
  if (!file_exists(file)) {
    resp <- request(url) |>
      req_user_agent("Mozilla/5.0") |>
      req_throttle(rate = 2) |>
      req_timeout(60) |>
      req_retry(max_tries = 4, retry_on_failure = TRUE) |>
      req_error(is_error = \(r) resp_status(r) >= 400 && resp_status(r) != 404) |>
      req_perform()
    if (resp_status(resp) == 404) return(NULL)
    write_file(resp_body_raw(resp), file)
  }
  read_html(file)
}

squish_text <- function(node) str_squish(html_text2(node))

words <- function(x) unique(str_sub(str_extract_all(str_to_lower(coalesce(x, "")), "[a-z]{4,}")[[1]], 1, 6))
overlap <- function(a, b) {
  a <- words(a)
  b <- words(b)
  if (min(length(a), length(b)) == 0) return(NA_real_)
  length(intersect(a, b)) / min(length(a), length(b))
}

# Dates are month/day; a blank date repeats the one above, and actions after a veto carry their own year
parse_history <- function(page, year) {
  headings <- html_elements(page, xpath = "//h5[contains(., 'Action')]")
  map(headings, \(heading) {
    section <- squish_text(heading)
    items <- html_elements(heading, xpath = "following-sibling::dl[1]/*[self::dt or self::dd]")
    tibble(tag = html_name(items), text = str_squish(str_remove_all(html_text2(items), "\u00a0"))) |>
      mutate(date = if_else(tag == "dt" & text != "", text, NA)) |>
      fill(date) |>
      filter(tag == "dd", text != "") |>
      transmute(
        date = mdy(if_else(str_count(date, "/") == 1, str_c(date, "/", year), date), quiet = TRUE),
        action = text,
        chamber = case_when(
          str_detect(section, "^House Action") ~ "House",
          str_detect(section, "^Senate Action") ~ "Senate",
          str_detect(text, "^(House|Senate) - ") ~ str_extract(text, "^(House|Senate)"),
          .default = str_extract(text, "(?<=overridden in |sustained in )(House|Senate)")
        )
      )
  }) |>
    list_rbind() |>
    mutate(
      action = str_remove(action, "^(House|Senate) - "),
      yeas = as.integer(str_match(action, "\\((\\d+)\\s*-\\s*(\\d+)\\)")[, 2]),
      nays = as.integer(str_match(action, "\\((\\d+)\\s*-\\s*(\\d+)\\)")[, 3])
    ) |>
    arrange(date)
}

# "Delegate Maggie L. McIntosh, District 42" -> "MCINTOSH, MAGGIE L."
last_first <- function(x) {
  x <- x |>
    str_remove("\\s*\\(.*$") |>
    str_remove(",?\\s*District.*$") |>
    str_remove("^(Delegate|Senator|Del\\.|Sen\\.)s?\\s+") |>
    str_squish()
  suffix <- str_extract(x, ",?\\s+(Jr\\.?|Sr\\.?|II|III|IV)$") |> str_remove("^,?\\s+")
  x <- str_remove(x, ",?\\s+(Jr\\.?|Sr\\.?|II|III|IV)$")
  last <- str_extract(x, "(?<=\\s)((Del|La|Van|Von|St\\.|De) )?\\S+$")
  first <- str_squish(str_sub(x, 1, str_length(x) - str_length(coalesce(last, ""))))
  out <- if_else(is.na(last), x, str_c(last, ", ", first, if_else(is.na(suffix), "", str_c(" ", suffix))))
  str_to_upper(out)
}

member_code <- function(href) str_to_lower(str_match(href, "/(\\d{4}rs/sponsors/[^/]+)\\.htm")[, 2])
fix_case <- function(href) str_replace(href, regex("^/(\\d{4})rs/", ignore_case = TRUE), "/\\1rs/")

# The linked list gives full names; a lone sponsor is only in the heading, by surname
parse_sponsors <- function(page) {
  listed <- html_elements(page, xpath = "//dt[starts-with(normalize-space(), 'Sponsored by:')]/following-sibling::dd/a[contains(@href, 'sponsors')] | //h4[starts-with(normalize-space(), 'Sponsored by:')]/following-sibling::dl[1]/dd/a[contains(@href, 'sponsors')]")
  if (length(listed) == 0) {
    listed <- html_elements(page, xpath = "//dt[starts-with(normalize-space(), 'Sponsored By:')]/following-sibling::dd//a[contains(@href, 'sponsors')]")
  }
  tibble(text = squish_text(listed), code = member_code(fix_case(html_attr(listed, "href")))) |>
    distinct()
}

# Roll-call names are surnames with an initial where two members share one: "Davis_C", "Jones A.", "Speaker Busch"
roster_name <- function(x) {
  x |>
    str_squish() |>
    str_remove(regex("^(Mr\\.?\\s*)?Speaker\\s+(?=\\S)|^President\\s+(?=\\S)", ignore_case = TRUE)) |>
    str_replace("[_ ,]+([A-Za-z])\\.?$", ", \\1") |>
    str_to_upper()
}

# "2009rs/sponsors/miller_t" -> "MILLER, T": the presiding officer is listed by title but linked to the member's page
code_name <- function(code) str_to_upper(str_replace(str_remove(code, "^.*/"), "_", ", "))

parse_vote <- function(url) {
  page <- fetch_page(str_c(HOST, url), str_c(str_sub(url, 2, 5), "rs_vote_", str_replace(str_remove(url, "^.*/votes/"), "/", "_") |> path_ext_remove()))
  if (is.null(page)) return(NULL)
  meta <- page |> html_element("table.meta_general") |> html_elements("td") |> squish_text()
  count <- page |> html_element("table.vote_count") |> squish_text()
  cells <- page |> html_elements("table.vote_roster td")
  roster <- tibble(
    raw = str_squish(str_remove_all(html_text2(cells), "\u00a0")),
    code = member_code(fix_case(html_attr(html_element(cells, "a"), "href")))
  ) |>
    # an asterisk marks a member who changed the vote; the list shows the final one
    filter(raw != "", !str_detect(raw, "indicates vote change")) |>
    mutate(raw = str_squish(str_remove(raw, "^\\*"))) |>
    mutate(group = str_match(raw, "^(Voting Yea|Voting Nay|Not Voting|Excused From Voting|Excused \\(Absent\\))\\s*-\\s*\\d+$")[, 2]) |>
    mutate(is_head = !is.na(group)) |>
    fill(group) |>
    filter(!is_head) |>
    transmute(raw, code, name = roster_name(raw), response = recode_values(group,
      "Voting Yea" ~ "Yea", "Voting Nay" ~ "Nay", "Not Voting" ~ "NV", "Excused From Voting" ~ "Excused", "Excused (Absent)" ~ "Absent"))
  number <- \(label) as.integer(str_match(count, str_c("(\\d+)\\s+", label))[, 2])
  # consent calendars name their bills in a list of links
  detail <- page |> html_elements("table.meta_detail, p.links") |> squish_text() |> str_c(collapse = " ")
  tibble(
    url,
    chamber = if_else(str_detect(url, regex("/senate/", ignore_case = TRUE)), "S", "H"),
    date = mdy(meta[2], quiet = TRUE),
    legislative_date = mdy(str_match(str_c(meta, collapse = " | "), "Legislative Date:\\s*(\\w+ \\d+, \\d{4})")[, 2], quiet = TRUE),
    motion = last(meta[meta != ""]),
    detail,
    yeas = number("Yeas"),
    nays = number("Nays"),
    other = number("Excused(?! \\()") + number("Not Voting") + number("Excused \\(Absent\\)"),
    roster = list(roster)
  )
}

write_output <- function(x, folder, name) {
  write_json(x, path(OUTPUT_PATH, folder, name, ext = "json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
}

# Bills -------------------------------------------------------------------
bills <- read_csv(path(OUTPUT_PATH, "MD_bills_to_process.csv"), show_col_types = FALSE) |>
  mutate(
    type = recode_values(str_remove(bill_num, "\\d+$"), "H" ~ "hb", "S" ~ "sb", c("HJ", "HJR") ~ "hj", c("SJ", "SJR") ~ "sj"),
    number = as.integer(str_extract(bill_num, "\\d+$")),
    file = str_c(type, str_pad(number, 4, pad = "0")),
    url = str_glue("{HOST}/{year}rs/billfile/{file}.htm")
  )

pages <- pmap(bills |> select(url, year, file), \(url, year, file) {
  tryCatch(list(page = fetch_page(url, str_c(year, "rs_", file)), failed = FALSE), error = \(e) list(page = NULL, failed = TRUE))
})

# Full names by the site's member code, pooled over each year's bill pages
sponsor_lists <- map(pages, \(x) if (is.null(x$page)) NULL else parse_sponsors(x$page))
member_names <- list_rbind(sponsor_lists) |>
  filter(str_detect(text, ", District")) |>
  distinct(code, .keep_all = TRUE) |>
  transmute(code, full = last_first(text))

scrape_bill <- function(bill, page, sponsors) {
  message(bill$uuid)
  heading <- squish_text(html_element(page, "title"))
  if (!str_detect(heading, str_c("^BILL INFO-", bill$year, " .*-", str_to_upper(bill$type), " ", bill$number, "$"))) stop("unexpected page: ", heading)
  session <- str_match(heading, "BILL INFO-(.*)-")[, 2]
  title <- page |> html_element(xpath = "//dt[starts-with(normalize-space(), 'Entitled')]/following-sibling::dd[1]") |> squish_text()
  synopsis <- page |> html_element(xpath = "//h4[a[@name='Synopsis']]/following-sibling::p[1]") |> squish_text()

  title_match <- overlap(title, bill$title)
  text_match <- overlap(title, bill$text_start)
  if (max(title_match, text_match, na.rm = TRUE) < .6) {
    return(tibble(uuid = bill$uuid, found = TRUE, same_bill = NA, page_title = title, note = "title does not confirm the bill"))
  }

  ids <- list(uuid = bill$uuid, state = "MD", session = session, state_bill_id = str_c(str_to_upper(bill$type), bill$number))
  history <- parse_history(page, bill$year)
  all_text <- str_c(history$action, collapse = " | ")
  body_text <- html_text2(html_element(page, "body"))
  enacted <- str_detect(body_text, "(CHAPTER|JOINT RESOLUTION) NUMBER:\\s*\\d+") | str_detect(all_text, regex("became law|became chapter", ignore_case = TRUE))
  status <- case_when(
    enacted ~ "Enacted",
    str_detect(all_text, regex("vetoed", ignore_case = TRUE)) ~ "Vetoed",
    .default = last(history$action)
  )

  sponsors <- sponsors |>
    left_join(member_names, by = "code") |>
    mutate(
      committee = !str_detect(text, "^(Delegate|Senator) "),
      sponsor_name = if_else(committee, str_remove(text, "\\s*\\(.*$"), coalesce(full, last_first(text))),
      sponsor_type = case_when(committee ~ "committee", row_number() == 1 ~ "sponsor", .default = "cosponsor")
    ) |>
    distinct(sponsor_name, .keep_all = TRUE)

  # Roll calls linked on the bill page; the same link can appear twice
  links <- html_elements(page, xpath = "//a[contains(@href, '/votes/')]")
  linked <- tibble(
    url = fix_case(html_attr(links, "href")),
    label = squish_text(html_elements(page, xpath = "//a[contains(@href, '/votes/')]/.."))
  ) |>
    distinct(url, .keep_all = TRUE) |>
    bind_rows(UNLINKED |> filter(uuid == bill$uuid) |> transmute(url, label = NA_character_))
  votes <- map(linked$url, \(u) parse_vote(u)) |> list_rbind()
  notes <- character()
  if (NROW(votes) < nrow(linked)) stop("a roll call page is missing")
  if (nrow(linked) > 0) {
    long_type <- recode_values(bill$type, "hb" ~ "HOUSE BILL", "sb" ~ "SENATE BILL", "hj" ~ "HOUSE JOINT RESOLUTION", "sj" ~ "SENATE JOINT RESOLUTION")
    bill_label <- str_glue("\\b({str_to_upper(bill$type)}|(PROPOSED )?({long_type}|BILL) NO\\.) ?0*{bill$number}\\b")
    wrong <- !str_detect(votes$detail, regex(bill_label, ignore_case = TRUE))
    if (any(wrong)) notes <- c(notes, str_c(sum(wrong), " linked roll call(s) name another bill, dropped: ", str_c(votes$url[wrong], collapse = " ")))
    votes <- votes |>
      mutate(
        label = linked$label,
        label_yeas = as.integer(str_match(label, "\\((\\d+)\\s*-\\s*(\\d+)\\)")[, 2]),
        label_nays = as.integer(str_match(label, "\\((\\d+)\\s*-\\s*(\\d+)\\)")[, 3]),
        listed_yea = map_int(roster, \(r) sum(r$response == "Yea")),
        listed_nay = map_int(roster, \(r) sum(r$response == "Nay")),
        ok = listed_yea == yeas & listed_nay == nays,
        description = str_squish(str_remove(motion, "\\(\\d+\\s*-\\s*\\d+\\)")) |> str_replace(regex("^(over-?ridden|sustained|not sustained)", ignore_case = TRUE), \(x) str_c("Veto ", str_remove(str_to_lower(x), "-")))
      ) |>
      filter(!wrong)
    if (any(!votes$ok)) notes <- c(notes, "member list does not match the tally, tally kept")
    if (any(votes$label_yeas != votes$yeas | votes$label_nays != votes$nays, na.rm = TRUE)) notes <- c(notes, "tally on the bill page differs from the roll call page")
  }

  # Tallies in the history without a roll call page (veto overrides); a small difference in one chamber's tally on
  # the same legislative day is the same vote, corrected after the history was printed
  pool <- if (nrow(linked) > 0) votes |> transmute(chamber, legislative_date, yeas, nays, used = FALSE) else tibble()
  extra <- history |> filter(!is.na(yeas)) |> mutate(ch = str_sub(chamber, 1, 1), keep = TRUE)
  for (pass in 1:2) {
    for (i in which(extra$keep)) {
      if (nrow(pool) == 0) next
      hit <- which(!pool$used & pool$chamber == extra$ch[i] & if (pass == 1) {
        pool$yeas == extra$yeas[i] & pool$nays == extra$nays[i]
      } else {
        pool$legislative_date == extra$date[i] & abs(pool$yeas - extra$yeas[i]) <= 6 & abs(pool$nays - extra$nays[i]) <= 6
      })
      if (length(hit) > 0) {
        pool$used[hit[1]] <- TRUE
        extra$keep[i] <- FALSE
        if (pass == 2) notes <- c(notes, str_glue("history has {extra$yeas[i]}-{extra$nays[i]}, roll call page {pool$yeas[hit[1]]}-{pool$nays[hit[1]]}"))
      }
    }
  }
  extra <- extra |> filter(keep, !is.na(ch))
  if (nrow(extra) > 0) notes <- c(notes, str_c("tally only: ", str_c(extra$action, collapse = "; ")))

  final <- bind_rows(
    if (nrow(linked) > 0) votes |> transmute(chamber, date, description, yeas, nays, other, roll_call = map2(roster, ok, \(r, k) {
      if (!k) return(tibble(name = character(), response = character()))
      r |>
        left_join(member_names, by = "code") |>
        mutate(name = if_else(str_detect(raw, regex("^(mr\\.?\\s*)?(president|speaker)$", ignore_case = TRUE)), coalesce(full, code_name(code), name), name)) |>
        select(name, response)
    })),
    extra |> transmute(chamber = ch, date, description = str_squish(str_remove(action, "\\(\\d+\\s*-\\s*\\d+\\)")), yeas, nays, other = NA_integer_,
      roll_call = map(ch, \(x) tibble(name = character(), response = character())))
  )
  if (nrow(final) > 0) final <- final |> arrange(date) |> mutate(vote_name = str_c(bill$uuid, "_", format(date, "%Y%m%d"), "_", row_number()))

  # A floor passage with no roll call at all means the source is silent on this bill
  passed <- str_detect(all_text, "Third Reading Passed")
  covered <- if (nrow(final) == 0 && passed) "none" else "member"

  write_output(c(ids, list(title = title, description = synopsis, status = status, state_url = as.character(bill$url), votes_covered = covered)), "bill_metadata", bill$uuid)
  write_output(c(ids, list(history = history |> transmute(date = as.character(date), action = if_else(is.na(chamber), action, str_c(chamber, ": ", action))))), "bill_history", bill$uuid)
  write_output(c(ids, list(sponsors = sponsors |> select(sponsor_name, sponsor_type))), "sponsors", bill$uuid)
  pwalk(final, \(chamber, date, description, yeas, nays, other, roll_call, vote_name) {
    write_output(c(ids, list(chamber = chamber, date = as.character(date), description = description, yeas = yeas, nays = nays, other = other, roll_call = roll_call)), "votes", vote_name)
  })
  tibble(
    uuid = bill$uuid, found = TRUE, same_bill = TRUE, page_title = title, status, sponsors = nrow(sponsors), actions = nrow(history),
    votes = nrow(final), member_votes = if (nrow(final) > 0) sum(map_int(final$roll_call, nrow) > 0) else 0,
    note = if (length(notes) > 0) str_c(unique(notes), collapse = "; ") else NA_character_
  )
}

started <- Sys.time() - 1
results <- map(seq_len(nrow(bills)), \(i) {
  bill <- as.list(bills[i, ])
  if (pages[[i]]$failed) return(tibble(uuid = bill$uuid, found = NA, same_bill = NA, note = "fetch failed"))
  if (is.null(pages[[i]]$page)) return(tibble(uuid = bill$uuid, found = FALSE, same_bill = NA, note = "no such page"))
  tryCatch(scrape_bill(bill, pages[[i]]$page, sponsor_lists[[i]]), error = \(e) {
    message("  failed: ", conditionMessage(e))
    tibble(uuid = bill$uuid, found = NA, same_bill = NA, note = str_c("failed: ", conditionMessage(e)))
  })
}) |>
  list_rbind()
write_csv(results, path(OUTPUT_PATH, "MD_scrape_log.csv"), na = "")

# Vote files from an earlier run that this run did not write are set aside
vote_files <- dir_info(path(OUTPUT_PATH, "votes"))
stale <- vote_files$path[vote_files$modification_time < started]
if (length(stale) > 0) {
  dir_create("MD/intermediate/stale_votes")
  file_move(stale, "MD/intermediate/stale_votes")
  message(length(stale), " old vote files moved to MD/intermediate/stale_votes")
}
message(sum(results$found %in% TRUE), " of ", nrow(results), " bills scraped")
