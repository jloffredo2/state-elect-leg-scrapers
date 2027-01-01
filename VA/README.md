# VA Election Bill Scraper

`code/scrape_bills.R` scrapes the 449 Virginia election bills in `output/VA_bills_to_process.csv` (2001-2007, 2009, and one 2022 bill).

```
Rscript --no-init-file VA/code/scrape_bills.R    # from the repo root
```

- **Source:** the legacy Legislative Information System, retrieved 31 December 2026, no key: `https://legacylis.virginia.gov/cgi-bin/legp604.exe?<session>+<page>+<bill>`, session as `051` for 2005; pages `sum` (history), `mbr` (patrons), `vot` (one vote with names). The current site's bulk files (lis.virginia.gov) refuse automated requests and were not used.
- **Carryover:** even-year bills continue in the next odd year under the same number, so both sessions are read. The odd-year page repeats the whole history.
- **Cache:** pages are kept in `intermediate/html`; delete a page to fetch it again. At more than about one page a second the server answers "could not be completed"; such answers are not cached, so rerun until the log has no "vote page not loaded".
- **Checks:** names are kept only if they match the count printed beside each side and the tally in the history.

Coverage: floor, committee and (2009) subcommittee votes with members, every year. In each year every passage and committee report in the histories has a tally or is marked as a voice vote.

Limits:
- Eight votes have only a tally: seven Senate votes of 8 April 2009, whose pages the site says are "not available", and one on 2001-02-20 (VA2001HJ681).
- "Block voice vote" lines print the whole House as voting yes (100-0). They are not recorded votes and are left out.
- Block votes cover several bills and are written for each bill whose history lists them.
- Abstentions, "Rule 36" (Senate conflict of interest) and not voting are all `NV`. A member's later statement of intent does not change the recorded vote.
- "Mr. Speaker" is written as the Speaker of the day: S. Vance Wilkins to June 2002, William J. Howell from January 2003.
- Motions voted on twice in a day have the site's vote number in the description.
- Patrons can sit in the other chamber; `chamber` in the sponsor entries says which.
- VA2023H972 is the 2022 bill HB 972.
