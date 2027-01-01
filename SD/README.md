# SD Election Bill Scraper

`code/scrape_bills.R` scrapes the 94 South Dakota election bills of 2001-2009 listed in `output/SD_bills_to_process.csv`.

```
Rscript --no-init-file SD/code/scrape_bills.R    # from the repo root
```

- **Source:** the legislature's JSON API at sdlegislature.gov: `/api/Bills/Session/Light/{session}` (bill list), `/api/Bills/{id}` (title, sponsors), `/api/Bills/ActionLog/{id}` (history) and `/api/Votes/{id}` (each member's vote). No key needed; one request a second.
- **Coverage:** every listed bill was found, and every one has at least one recorded vote with all members' votes, in every year 2001-2009 (`votes_covered` = `member`).
- **Sessions are annual** and bills do not carry over: HB1009 of 2001 and HB1009 of 2002 are different bills.
- **Cache:** responses are kept in `intermediate/json`; delete one to fetch it again.

Notes for users:
- `votes` holds floor and committee votes. A committee vote's description starts with the committee's name ("House Local Government - Do Pass"); a floor vote's does not.
- One consent-calendar vote can cover several bills. The source lists it on each bill's own history, so each bill gets it; the description says "(one vote on N bills)".
- Sponsors carry a `chamber` field, because each bill has a prime sponsor (`sponsor`) in both chambers and cosponsors from both. Match them to legislators by that field, not by the bill's chamber.
- Amendment votes appear only when the source recorded a tally; most were voice votes.
- One House committee vote on 2004 HB1129 is left out because the source prints two different tallies for it.
- 30 randomly chosen floor votes were compared with the printed journals, and every member list agreed (one senator appears under a later surname, Turbak Berry).

## Tracker-only bills (`output_missing/`)

1 bill that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/SD_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=SD/output_missing Rscript SD/code/scrape_bills.R
```

- **Source:** as above.
- **Votes:** 4, 4 with member lists.
