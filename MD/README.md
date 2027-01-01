# MD Election Bill Scraper

`code/scrape_bills.R` scrapes the 2001-2009 Maryland election bills (268 bills) from the General Assembly's site.

```
Rscript --no-init-file MD/code/scrape_bills.R    # from the repo root
```

- **Sources:** bill pages `https://mgaleg.maryland.gov/<year>rs/billfile/<hb|sb|hj|sj>NNNN.htm` and roll call pages `https://mgaleg.maryland.gov/<year>rs/votes/<house|senate>/NNNN.htm`. No key needed. Retrieved December 2026.
- **Sessions are annual**, so the UUID's year is the session year.
- **Votes:** each roll call is checked against the bill number on its page and the tally in the bill's history. Members are kept only when the list matches the printed count.
- **Coverage:** `votes_covered` is `member` for 2001-2009. Every floor passage in a bill's history has its roll call.
- **Output:** `output/bill_metadata`, `bill_history`, `sponsors` and `votes`, in the same JSON format as the other states. `output/MD_scrape_log.csv` has one row per bill.
- **Cache:** pages are kept in `intermediate/html`; delete a page to fetch it again. `intermediate/stale_votes` holds vote files from earlier runs that were numbered differently.

Limits:
- Bill pages do not link some roll calls, mostly veto overrides. The ones found in the site's numbered vote pages are listed in `UNLINKED` in the script.
- One vote has a tally but no members: the 2008 motion to introduce HB 1627 late (137-0).
- Where the history and the roll call page give different tallies (HJ 19 of 2002, SB 444 of 2005, HB 1368 of 2006), the roll call page is used and the log says so.
- HB 622 and SB 287 of 2005 are `Enacted`: their vetoes were overridden in January 2006. Our list has them as not enacted.
- The 2009 page for HB 3 links a roll call that belongs to HB 589; it is dropped.
