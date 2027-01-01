# FL Election Bill Scraper, 2026 additions

`code/scrape_bills_2026.R` adds the 88 bills from 2001-2002 our tables lacked. It also rebuilds older bills whose member lists are damaged. Output is in `output_2026/`. The earlier scrape (`output/`) is unchanged.

```
Rscript --no-init-file FL/code/scrape_bills_2026.R    # from the repo root
```

- **Source:** `https://www.flsenate.gov/Session/Bill/<session>/<number>` and the roll-call page linked from each floor vote (PDF from 2010), no key, retrieved 2026-12-31.
- **Coverage:** `member`. All 64 floor votes obtained have members. Committee votes are tallies read from the bill history.
- **Cache:** `intermediate/html/`; a rerun fetches only what is missing.
- **Request limit:** the site answered 429 (Too Many Requests) after about 180 pages at one every 10 seconds. The script stops asking at the first 429 and logs the rest as `found` = NA.

**Not finished:** 56 of the 59 older bills (1998-2014) marked `repair` in the input. Repaired: `FL1998S240`, `FL1999S1756`, `FL2011H1355`. Run the script again on another day to fetch more.

**The fault in `output/`:** member lists from 1998-2014 contain headings read as names ("YEAS", "CODE", "Y"), drop first initials, or miss members. Some tallies were counted from the broken list: FL1999S1756 shows 24-14 where the page prints 26-14, and FL2011H1355 shows 33-77 where it prints 36-79. Treat the 56 bills as unreliable.

Limits:
- The Florida House site (myfloridahouse.gov) rejects automated requests.
- Votes on one bill with the same tally on one day are separate roll calls, told apart by amendment number in `description` where the page gives one.
- `FL2002S606` died in committee and its text passed in SB 618 (Chapter 2002-17). Our record marks it as enacted.
- The presiding member is listed as "The Chair" in House votes. The name is taken from the foot of the page.
