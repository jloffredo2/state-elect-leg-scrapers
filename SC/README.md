# SC Election Bill Scraper

`code/scrape_bills.R` scrapes the 2001-2010 South Carolina election bills in `output/SC_bills_to_process.csv`.

```
Rscript --no-init-file SC/code/scrape_bills.R    # from the repo root
```

- **Sources:** bill pages at scstatehouse.gov (`/sess116_2005-2006/bills/3100.htm`: status, sponsors, history) and the House and Senate journals their histories cite (`/sess116_2005-2006/hj05/20050518.htm`: tallies and each member's vote). One page a second. The site's `/votehistory` pages are not used (its robots.txt excludes them).
- **Votes:** every journal day cited for a bill is read, and the address is built for floor actions printed without a link. A vote is kept when the journal takes it up under that bill. Names are kept only when they match the printed tally; all 60 do.
- **Coverage:** `votes_covered` is `member`, 2001-2010, except where the journal of a day the bill was passed or agreed to does not name it (`none`; the log's `note` gives the day). The journals print names for every recorded vote: of 1,260 roll calls announced in the cached journals, 3 (weighted county-delegation votes, none on these bills) have a tally the script does not read. Every tally in a bill's history was found in the journal.
- **Same bill under two UUIDs:** numbers run across the two-year session. H3779, H3790, S608, H3507, H4239, S294 and S710 are listed under both years; both get the same output and the log names the twin.
- **Cache:** pages are kept in `intermediate/bills` and `intermediate/journals`; delete a page to fetch it again.

Limits:
- Most bills pass by voice vote, so most enacted bills have no roll call.
- Motions to adjourn or recess the chamber during debate on a bill are left out.
- Division votes ("by a division vote of 71 to 0") are counts without names and are left out. House committee votes are not published.
- `other` is 0: the journals do not list members not voting on floor votes.
- The first listed sponsor is the `sponsor`. The list is the page's final one, including members added later.
- `title` is the page's short summary and can name a minor part of the bill (H4055 of 2003: "Nursing homes", a registration and election commissions bill); `description` has the full title.

## Tracker-only bills (`output_missing/`)

5 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/SC_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=SC/output_missing Rscript SC/code/scrape_bills.R
```

- **Source:** as above.
- **Votes:** 2, 2 with member lists.
- **Borderline topics:** SC2007H3827 and SC2008H4585 (election-day alcohol sales) and SC2008H4229 (jury lists drawn from voter lists).
