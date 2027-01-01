# CT Election Bill Scraper

`code/scrape_bills.R` scrapes the 2001-2014 Connecticut election bills in `output/CT_bills_to_process.csv`.

```
Rscript --no-init-file CT/code/scrape_bills.R    # from the repo root
```

- **Source:** bill status pages at cga.ct.gov (`/asp/cgabillstatus/cgabillstatus.asp`): title, sponsors, cosponsors, history, and links to one page per roll call with each member's vote. No key needed; one page a second. The site's robots.txt lists this path as disallowed for crawlers. `ftp://ftp.cga.ct.gov` holds the same vote pages from 2005 and yearly bill tables from 2001.
- **Coverage:** floor votes by member in both chambers for every year, 2001-2014 (`votes_covered` = `member`, except two bills below). Every enacted bill shows at least one roll call.
- **Output:** the folders in `OUTPUT_FORMAT.md`, `output/CT_scrape_log.csv`, and `output/committee_votes`.
- **Cache:** pages are kept in `intermediate/html`; delete a page to fetch it again.

Limits:
- Committees are joint, so their votes have members of both chambers. They are in `output/committee_votes` with `chamber` = `J` and each member's own chamber, not in `votes`.
- Sponsors can come from either chamber; each has a `chamber` field. When a committee introduced the bill, no member is marked `sponsor`.
- Consent calendar votes appear on each bill they cover.
- CT2001S1396 and CT2003S853 passed the House on a consent calendar voted by roll call (144-0 on 2001-05-08, 148-0 on 2003-06-03, per the floor transcripts). The member lists are filed under other bills (2001 House vote 116, HB 6864; 2003 House vote 334, HB 6573) and not on these bills' pages, so they are left out and `votes_covered` = `none`; the Senate votes are kept.
- A constitutional amendment counts as `Enacted` only when it went to the voters (three-fourths of each chamber, or approval by a second legislature).
- For 33 resolutions (`HJ`, `SJ`, `HJR`, `SJR`) our text file is a bill with the same number, not the resolution. They were confirmed by type, number, year and election subject; see `note` in the log. CT2007HJ12 is not about elections and has no output. CT2013HR36 does not exist.
- Regular sessions only.

## Tracker-only bills (`output_missing/`)

6 bills that only the tracker lists, of 7 looked for, added 31 December 2026 in the same format. The list is `output_missing/CT_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=CT/output_missing Rscript CT/code/scrape_bills.R
```

- **Source:** as above.
- **Votes:** 11, 11 with member lists.
- **Not found:** CT2013HR36; there is no HR 36 in 2013, and our text is SB 36.
