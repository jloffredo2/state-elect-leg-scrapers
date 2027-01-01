# WV Election Bill Scraper

`code/scrape_bills.R` scrapes the 148 West Virginia election bills in `output/WV_bills_to_process.csv` (2001-2007 and 2009).

```
Rscript --no-init-file WV/code/scrape_bills.R    # from the repo root; needs pdftotext (poppler)
```

- **Sources**, all at www.wvlegislature.gov, no key, one request a second, retrieved 31 December 2026:
  - bill pages: `Bill_Status/bills_history.cfm?input=<number>&year=<year>&sessiontype=<RS or 4X>&btype=bill`
  - House roll-call PDFs, 2007 on: `legisdocs/<year>/RS/votes/house/<roll>.pdf`
  - daily journals, 2003 on: `Bulletin_Board/house_journal.cfm` and `senate_journal.cfm`
  - House roster by year: `Bill_Status/Bills_Sponsors.cfm`
- **Cache:** downloads are kept in `intermediate/`; delete a file to fetch it again.

Coverage of votes: 2003-2009 floor votes with members. 2001-2002 none: the history says a roll call was taken, but the journals are not online (the site's start in 2003, the clerks' bound volumes in 2013-2015), so there is no tally (`votes_covered` is `none`). The log says "history shows no roll call" for the bills of those years that had none.

How votes are read:
- House journals print only the Nays and absences (or the Yeas, if fewer). The other side is the rest of the official roster, kept only when the roster and all printed counts agree.
- Consent calendars: the journal prints one vote for the batch; each bill's history has its own roll number. The batch is the one whose declared list names the bill.
- Senate votes are matched on bill, day and question. Passage and "effective from passage" are two votes, sometimes with one roll number in the history.
- `vote_source` in each vote file says which source was used.

Limits:
- Three votes have only a tally because the journal's own names and counts disagree (WV2005H3281 on 2005-04-09; WV2006S788 on 2006-03-10, two votes).
- No committee votes. Voice votes are in the history only.
- History dates are as printed; a few are misprinted on the site (WV2002S163 "01/10/01").
- "R. M. Thompson" (2001-2006) is Ron Thompson, "R. Thompson" is Rick Thompson, Speaker from 2007.
- WV2005S4003 has no output: our stored text is the budget bill (HB 2005), so the page could not be confirmed.
