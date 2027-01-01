# WI Election Bill Scraper, 2026 additions

`code/scrape_bills_2026.py` builds records for the 81 listed bills that have no vote file in `output/`. Output is in `output_2026/`. The earlier scrape (`output/`) is unchanged, and the other 100 listed bills have `found` = NA in the log because their votes are already there.

```
python3 WI/code/scrape_bills_2026.py    # from the repo root
```

- **Source:** `https://docs.legis.wisconsin.gov/<year>/proposals/<bill>` (history, sponsors) and the daily journal page linked from each floor vote (members by name), no key, retrieved 2026-12-31. The site can take a minute to answer.
- **Cache:** `intermediate/`; delete a file to fetch it again.
- **Result:** the histories of 79 bills show no recorded vote in committee or on the floor; they died in committee or on the calendar. `WI2003A112` has three floor votes with members (83-13, 18-13, 18-13) and one committee tally.
- **Coverage:** `member`.

Limits:
- `WI2007A295` became 2007 Wisconsin Act 52. Both chambers passed it without a recorded vote, so it has committee tallies only. Our record marks it as not enacted.
- Paired members are `NV` and counted in `other`, not in the tally.
- Committee votes have no names in the bill history.
- Each sponsor has a `chamber`, because many bills have sponsors from both.

## Tracker-only bills (`output_missing/`)

2 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/WI_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=WI/output_missing python3 WI/code/scrape_bills_2026.py
```

- **Source:** as above.
- **Votes:** 2, both committee tallies on WI2009SJRR39. Neither resolution had a floor vote.
- **WI2009SJRR39** (continuity of government) is kept because it covers temporary succession to public offices, elected ones included. WI2010SJRR39 is its second-year listing.
