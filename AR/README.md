# AR Election Bill Scraper

`code/scrape_bills.R` scrapes the 2001-2009 Arkansas election bills that election-roll-call knows only from SLES.

```
Rscript --no-init-file AR/code/scrape_bills.R    # from the repo root
```

- **Source:** the Arkansas State Legislature's own site, retrieved 31 December 2026. Bill pages (`arkleg.state.ar.us/Bills/Detail?id=HB1086&ddBienniumSession=2001%2FR`) give title, sponsors, history and links to the roll calls (`/Bills/Votes?id=...&rcs=...&chamber=...`), which list every member. No key; one page a second.
- **Coverage:** House and Senate roll calls with members for 2001, 2003, 2005, 2007 and 2009. Arkansas held regular sessions in odd years only; the one bill listed under 2002 is a 2001 bill. Committee votes are not published for these years.
- **Same bill:** the page's title and lead sponsor are compared with our title, sponsor and bill text.
- **Output:** `output/bill_metadata`, `bill_history`, `sponsors` and `votes`, per `OUTPUT_FORMAT.md`. `output/AR_scrape_log.csv` has one row per bill.
- **Cache:** pages are kept in `intermediate/`; delete a page to fetch it again.

Limits:
- A few passages in the history have no roll call posted, mostly Senate votes of 29 March 2007. The log's `note` counts them.
- HB1570 (2007): the link for the re-referral motion of 28 February points to another bill's roll call (number out of date order), so that vote is left out. All other roll-call numbers run in date order.
- "Mr. Speaker" is replaced by the member his link names.
- "Non Voting" and "Present" are both `NV`.
- "Other Primary Sponsor" is type `sponsor`, so a bill can have several. Sponsors can sit in either chamber; the source does not say which.
- Given names or initials appear only where two members share a surname. House "Blair" in 2005 stays ambiguous.
- The site sometimes drops connections for several minutes; rerun to resume.

## Tracker-only bills (`output_missing/`)

4 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/AR_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=AR/output_missing Rscript AR/code/scrape_bills.R
```

- **Source:** as above.
- **Votes:** 2, 2 with member lists. The tracker writes SJR as `SJRR`.
