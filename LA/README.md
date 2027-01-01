# LA Election Bill Scraper

`code/scrape_bills.py` scrapes the 2001-2009 Louisiana election bills that election-roll-call knows only from SLES.

```
python3 LA/code/scrape_bills.py    # from the repo root; needs pdftotext (poppler)
```

- **Sources** (official, no key, one request a second, retrieved 31 December 2026):
  - legis.la.gov bill pages (`BillInfo.aspx?s=05RS&b=HB336`): title, status, history with tallies, authors.
  - legis.la.gov vote sheets, one PDF per roll call with every member: 2005 on.
  - House Journals (house.louisiana.gov) and Senate Journals (senate.la.gov), PDFs linked from legis.la.gov: members' votes for 2001-2004, including amendment votes the bill history leaves out.
- **Checks:** a member list is kept only if its counts equal the printed totals. Journal votes are tied to the bill heading they fall under, and to the history's date and tally for final votes.
- **Coverage:** floor votes with members in both chambers, 2001-2009. Committee votes have a tally only; their description starts `Committee: `.
- **Output:** `output/bill_metadata`, `bill_history`, `sponsors` and `votes`, per `OUTPUT_FORMAT.md`. `output/LA_scrape_log.csv` has one row per bill.
- **Cache:** downloads are kept in `intermediate/`; delete a file to fetch it again.

Limits:
- Regular sessions only (every listed bill is from one).
- "Mr. Speaker" and "Mr. President" are replaced by the officer's name (DeWitt, Salter, Tucker; Hainkel, Hines, Chaisson).
- Cheryl Gray is listed by the site under a later name (Gray Evans) and is written as `GRAY, CHERYL`.
- Four or five House Smiths and some Carters are told apart only by the `district` field.
- LA2003H154: our stored text file is HB1548's. The page was confirmed by sponsor and subject.
- LA2004H382: the history prints 101-0 for final passage, the journal 102-0 with 102 names; the journal is used.
- Bills replaced by a substitute end there ("Becomes HB 2056"); later votes are on the substitute's own number.
