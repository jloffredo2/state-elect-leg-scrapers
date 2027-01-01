# Montana

`code/scrape_bills.R` scrapes the 82 bills in `output/MT_bills_to_process.csv` (2001, 2003, 2005, 2007, and four 2026
filings). Output follows `OUTPUT_FORMAT.md`. Downloads are cached in `intermediate/`.

Sources (the API behind bills.legmt.gov, retrieved December 2026; the site asks for 10 seconds between requests):

- Bills, actions, tallies: `https://api.legmt.gov/archive/v1/bills/search` (sessions 20011, 20031, 20051, 20071)
- Members and presiding officers: `https://api.legmt.gov/archive/v1/legislators/findBySession`
- Floor vote sheets (PDF), listed by `https://api.legmt.gov/docs/v1/documents/listByFolder`
- Early filings for 2027: `https://api.legmt.gov/bills/v1/bills/search`

Coverage: all 82 bills (32 enacted); 345 votes on 56 bills, 216 with member names, from every recorded floor vote's sheet.
`votes_covered` is `member` for 2001-2007. The other bills died before a recorded vote.

Limits:

- 129 votes have a tally but no sheet, so no names: committee votes, and Senate second readings taken by voice vote, for
  which the history still prints a count.
- 2001 sheets have no date. The date is the history's, used only where its tally agrees with the sheet.
- Sheets list the presiding officer as "Mr. Speaker" or "Mr. President"; the script puts in the name from the roster.
- Sponsor is from the archive, cosponsors from the "INTRODUCED BY" line of our saved text. `sponsor_chamber` (`H`/`S`) is
  added, since bills have sponsors from both chambers. Link names with it, not with the bill's chamber.
- MT2007S117 is enacted in our record (from SLES) but died in a House committee on 2007-04-27.
- MT2026S15-S18 are SB 15-18 of the **2027** session, filed early. Their year and term in our list are wrong.
- MT2007H140's history cites sheet S0781, which is a vote on HB 83; it is not used.
- MT2003H563's history gives one tally as 63-47; the sheet's 53-47 is used.

## Tracker-only bills (`output_missing/`)

2 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/MT_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=MT/output_missing Rscript MT/code/scrape_bills.R
```

- **Source:** as above.
- **Votes:** 13, 8 with member lists.
- The site writes House joint resolutions as `HJ`.
