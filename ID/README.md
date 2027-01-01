# Idaho, 2001-2009

`code/scrape_bills.R` builds the records for the 57 bills in `output/ID_bills_to_process.csv`. Retrieved 31 December 2026.

**Source.** The legislature's bill pages, e.g. https://legislature.idaho.gov/sessioninfo/2001/legislation/H0146/. Each page prints the history, the bill text and every floor roll call by name. Idaho has one regular session a year, so the year in the UUID is the session.

**Coverage**

| Years | Bills found | Votes | Member names |
|---|---|---|---|
| 2001-2009 | 57 of 57 | every recorded floor vote | 61 of 64 votes |

- `votes_covered` is `member` for all years: every enacted bill shows its roll calls except HJM 1 (2001), adopted by voice vote.
- Tally only (3 votes): two "Rules Suspended" counts on H 372 (2009), for which no names are printed, and H 207 (2001), where the page lists one name fewer than the printed 68 ayes.
- Committee votes are not on the pages.

**Conventions**

- `Smylie(Luker)` is a substitute voting in a member's seat. These 40 or so votes are written `SUBSTITUTE FOR SMYLIE`, so they do not link to the member. Most pages print the member first; the 2009 Senate prints the substitute first.
- Members who share a surname are printed with a district. It is kept in `district`, and an initial is added to the name.
- "Mr. Speaker" is Newcomb (to 2006) or Denney (from 2007).
- Bills are introduced by committees: the committee is listed as `committee`, and the member who carried the bill on the floor of its own chamber as `sponsor`. The other chamber's floor sponsor is in the history only. Bills that never reached the floor have no member sponsor.
- "Absent and excused" is one category on the page and is written `Excused`.
- Status is `Enacted` when the governor signed, the bill became law or a memorial went to the Secretary of State.

## Tracker-only bills (`output_missing/`)

1 bill that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/ID_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=ID/output_missing Rscript ID/code/scrape_bills.R
```

- **Source:** as above.
- **Votes:** None on record.
