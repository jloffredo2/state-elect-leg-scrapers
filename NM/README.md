# New Mexico

`code/scrape_bills.R` scrapes the 194 bills in `output/NM_bills_to_process.csv` (2001-2005, 2007-2009, one 2011 bill).
Output follows `OUTPUT_FORMAT.md`. Downloads are cached in `intermediate/`.

Sources (nmlegis.gov, retrieved December 2026): bill pages (`/Legislation/Legislation?chamber=H&legType=B&legNo=64&year=05`);
committee reports, floor amendments and Senate roll-call sheets (`/Sessions/<yy>%20Regular/bills/<house|senate>/`).

Coverage: all 194 bills (38 enacted, 7 vetoed); 347 vote files on 136 bills.

- Committee votes (280) come from the committee reports. A report names only the losing side, so these are tallies.
- Floor votes: the page gives a tally for every one (125). Member names exist only for the Senate in 2008-2009 (11 votes).
  The House posted none before 2011, and NM2011S93 had no floor vote.

**Dates.** Pages date actions by legislative day, counted separately in each chamber, not by calendar date. The script
works out dates from roll-call sheets, committee reading dates and floor amendments on about 1,000 bills
(`output/NM_legislative_days.csv`), and uses a date only where the evidence is firm (tested: 97-98% right in the House,
92% in the Senate; misses are mostly one day). 67 floor votes are dated. The other 58, mostly 2001-2003, have a certain
tally but no proven date: they are in `output/NM_undated_floor_votes.csv`, with the likely date and the range of dates
seen, and **not** in `votes/`. NM2001S299 has no other vote, so its `votes_covered` is `none`.

Limits:

- History dates are blank where the legislative day has no firm date; the action text gives the day number.
- A committee vote has the date of the report's letter, usually the day before it was read on the floor.
- `Action postponed indefinitely` is the site's status for a bill that died. `Folded into HB 18` is a bill merged into another.
- Bills have one sponsor; that is how New Mexico bills were printed in these years.

## Tracker-only bills (`output_missing/`)

27 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/NM_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=NM/output_missing Rscript NM/code/scrape_bills.R
```

- **Source:** as above; joint resolutions use `legType=JR`.
- **Votes:** 44, 1 with member lists. All `tally`. Floor votes with no firm date are in `NM_undated_floor_votes.csv`, as above. Legislative days already dated in `output/NM_legislative_days.csv` are reused.
- **NM2010SJRR6:** the floor votes were dated by hand from the vote sheets linked on its page (`SHEET_DATES` in the script).
- **NM2003HJR18** fills a vacancy in the office of Lieutenant Governor, a borderline topic.
