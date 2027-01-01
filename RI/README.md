# RI Election Bill Scraper

`code/scrape_bills.py` scrapes the 379 Rhode Island election bills in `output/RI_bills_to_process.csv` (2001-2003, 2005-2009, 2012, 2015, 2023).

```
python3 RI/code/scrape_bills.py    # from the repo root; needs requests, pdftotext and tesseract
```

- **Status, history, sponsors:** status.rilegislature.gov (2007 on, one page a second); `Billstatus03`-`06` PDFs at webserver.rilegislature.gov (2003-2006; the 2003 files are scans, read with tesseract); bill text pages and the Public Laws lists (2001-2002).
- **Votes:** House and Senate roll-call databases, webserver.rilegislature.gov/HVotes and /SVotes, from 2003. Every session day is read and votes are matched on bill number.
- **Consent calendar:** one vote covers many bills. It is attached only if the bill's history puts it on that calendar and the day had one such vote.
- **Output:** the usual four folders and `output/RI_scrape_log.csv`. Cache: `intermediate/`; `intermediate/superseded` holds output from earlier test runs.

Coverage (`votes_covered`):
- 2001-2002: `none`. No votes, no action history; only introduction and public law.
- 2003-2008: `member` for bills that stayed in the House, `tally` for bills that reached the Senate (any House vote still has its members).
- 2009 on: `member`. RI2003HR5495 and RI2009H6047, adopted with no vote listed, are `none`.

Limits:
- The Senate database shows votes before 2009 under the 2009 roster (later senators appear on them), so those are tallies only.
- "MR SPEAKER" is named from who is missing from the list: Gordon Fox through 2013. Through 2010, if he and William Murphy voted differently, both stay unnamed (`MR SPEAKER`, `NOT IDENTIFIED`).
- Counts below half the chamber are tests of the voting board and are dropped.
- RI2016* rows are 2015 bills and RI2024* rows are 2023 bills.
- Some passages have no roll call listed; the log's `note` names the chamber and date.

## Tracker-only bills (`output_missing/`)

5 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/RI_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=RI/output_missing python3 RI/code/scrape_bills.py
```

- **Source:** as above.
- **Votes:** 13, 6 with member lists (House only). All five bills are `tally`, as above. The log notes that RI2006S2780 passed both chambers with no roll call listed.
