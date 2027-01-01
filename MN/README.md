# MN Election Bill Scraper

`code/scrape_bills.R` scrapes the 2001-2008 Minnesota election bills on the legacy NCSL list. SLES's replication files have no Minnesota bill file and LegiScan starts later.

```
Rscript --no-init-file MN/code/scrape_bills.R    # from the repo root
```

- **Sources:** bill status pages at revisor.mn.gov (description, authors, actions, vote tallies) and House vote pages at house.mn.gov/votes (each member's vote). No key needed; one page a second.
- **One scrape per bill:** numbers run across a two-year legislature, so a bill listed in both years is scraped once, under its first listing's UUID (`output/MN_bills_to_process.csv`).
- **Output:** `output/bill_metadata`, `bill_history`, `sponsors` and `votes`, in the same JSON format as the other states. `output/MN_scrape_log.csv` has one row per bill.
- **Cache:** pages are kept in `intermediate/html`; delete a page to fetch it again.

Limits:
- Senate votes have a tally but no member list (names are only in the Senate Journal).
- Sponsors are the authors in the bill's own chamber. The first author is the `sponsor`.
- Votes have no count of members not voting, so `other` is 0.
- Regular sessions only.
