# ME Election Bill Scraper

`code/scrape_bills.R` scrapes the 30 Maine election bills in `output/ME_bills_to_process.csv` (2001-2008, 2016, 2025).

```
Rscript --no-init-file ME/code/scrape_bills.R    # from the repo root; needs pdftotext
```

- **Sources:** LawMaker, mainelegislature.org/LawMakerWeb (status, dockets, sponsors, roll calls with each member's vote), and the Legislative Record PDFs at lldc.mainelegislature.org/Open/LegRec. One page a second, no key.
- **Bill numbers:** ours are LD numbers, not House or Senate Paper (HP/SP) numbers. `state_bill_id` gives both, as `LD 1744 (SP 611)`. Initiated bills: ME2016I2 is LD 1557, ME2025I1 is LD 1149.
- **Counted votes:** emergency and mandate bills need two thirds, and those counts appear only in the Record. They are written as tallies with an empty `roll_call` and `other` 0, only where the bill's own history shows the action that day.
- **Names:** members who share a surname get a first name, matched by town to the opening-day roster in the Record.
- **Output:** the usual four folders and `output/ME_scrape_log.csv`. Cache: `intermediate/html`, `intermediate/record`. `intermediate/superseded` holds output from earlier test runs.

Coverage: all 30 bills found; 17 votes on 9 bills, 10 of them with members. `votes_covered` is `member` throughout.

Limits:
- Most bills pass "under the hammer" with no count, so an enacted bill without a vote is normal.
- No Record is posted for a few days (see the log's `note`); those look like referral-only days.
- ME2005H456: our text and topic are LD 456 (recounts, died). The SLES title, sponsor and enacted flag on that row belong to HP 456 (LD 623).
- ME2007H1744/ME2008H1744 and ME2007H1799/ME2008H1799 are the same bills listed twice; both files are written.
- Cosponsors come from both chambers, so the validator, which looks only in the bill's own chamber, links 72% of them.

## Tracker-only bills (`output_missing/`)

54 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/ME_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=ME/output_missing Rscript ME/code/scrape_bills.R
```

- **Source:** as above.
- **Votes:** 33, 23 with member lists. ME2001H238, ME2001H623 and ME2001H1058 are `none`: the House or Senate Record mentions a roll call that LawMaker does not list. For three bills of 2003-2005 no Record is posted for some days (see `note`).
- Sessions 120, 122 and 123 were added to `opening_days`.
