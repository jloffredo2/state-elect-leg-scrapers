# TN Election Bill Scraper

`code/scrape_bills.py` scrapes the 2001-2008 Tennessee election bills (102nd-105th General Assemblies) listed in `output/TN_bills_to_process.csv`.

```
python3 TN/code/scrape_bills.py    # from the repo root
```

- **Source:** bill pages at `wapp.capitol.tn.gov/apps/BillInfo/Default?BillNumber=HB1200&GA=102` (abstract, sponsors, history, votes). No key; one page a second. The site's robots.txt disallows general agents; the project decided to fetch these pages slowly and keep a cache.
- **Coverage:** all 386 listed bills were found. Tallies come from the history for 2001-2006, and from the vote section plus the history for 2007-2008.
- **Same-bill check:** the page's abstract against the abstract in our text file, and the prime sponsor against SLES.
- **Output:** `output/bill_metadata`, `bill_history`, `sponsors`, `votes`, and `output/TN_scrape_log.csv`, one row per bill.
- **Cache:** pages are kept in `intermediate/html`; delete a page to fetch it again.

Limits:
- **Members' votes are missing.** 2001-2006 pages have none. The 2007-2008 lists leave out at least 11 representatives (H. Brooks, K. Brooks, Eldridge, Fitzhugh, Harwell, Lollar, Matheny, Matlock, McCormick, McDaniel, Pitts) and, in the Senate, Ketron and Tate, in every vote. A list is kept only when it equals the printed tally, which happens in 3 committee votes. The rest are tallies with an empty `roll_call`. `votes_covered` is `tally` for all years.
- House and Senate journals for these years were not found online; the Secretary of State's site refuses automated requests.
- A page shows both companions. Votes and history are kept only under the bill's own number, so a bill replaced by its companion stops at the substitution ("Comp. became Pub. Ch. 199" is not `Enacted`).
- The vote section and the history sometimes differ by a member or two on the same vote. The vote section's count is used and the log notes the difference.
- Consent calendar votes are included when the bill's own page lists them. Voice votes are left out.
- Members told apart by county on the site ("Brooks (Shelby)") are given their first names in the script.
- The same resolution is listed under two years in 10 cases; both are written and the log names the twin.
