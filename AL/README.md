# AL Election Bill Scraper

`code/scrape_bills.R` scrapes the 268 Alabama election bills in `output/AL_bills_to_process.csv`: regular sessions 2001-2009, one 2003 special session bill, and HB142 of 2023.

```
Rscript --no-init-file AL/code/scrape_bills.R    # from the repo root
```

- **Source:** public bill pages at alaleg.gov, e.g. `https://alaleg.gov/legislation/HB59-2003RS`, and one page per roll call, e.g. `.../HB59-2003RS/House-R33`. Retrieved 31 December 2026. No key needed; one page a second. The site's GraphQL endpoint returns 403 and is not used.
- **Session:** taken from the name of our bill text file (regular sessions). AL2003H3 is an exception in the script: it is HB3 of the 2003 second special session (Kennedy; felon voting rights, Act 2003-415). The to-do list still has the regular session's income tax HB3 as its text and sponsor; the text folder was corrected on 2026-12-31.
- **Same-bill check:** the page's sponsor must be ours, or 60% of its title words must be in our text. All 268 passed on sponsor.
- **Votes:** every roll call with a tally in the bill's history, including amendments and motions. A member list is kept only when its Yeas and Nays equal the tally; all 184 do.
- **Cache:** pages are kept in `intermediate/html`; delete a page to fetch it again.

Coverage: every enacted bill has votes in 2001-2003 and 2006-2009. No listed bill was enacted in 2004 or 2005; other 2004 bills do show tallies.

Limits:
- Budget Isolation Resolution votes (needed before most bills can be taken up) are in the history, but the site gives no tally and their roll-call pages return an error. They have no vote files; the log's `note` counts them.
- AL2003S214 and AL2003S215 had only such votes, so `votes_covered` is `none`.
- The source's `P` means "not voting or not present"; it and `A` (abstain) are both `NV`. Vacant seats are dropped.
- Titles are the site's short titles. Cosponsors are as they stood at the end.
- History entries such as "Assigned Act No." have no date.
