# Alaska, 2000-2008

`code/scrape_bills.py` builds the records for the 62 bills in `output/AK_bills_to_process.csv`. Retrieved 31 December 2026.

**Source.** The legislature's bill pages, e.g. https://www.akleg.gov/basis/Bill/Detail/23?Root=HB414 (21 = 1999-2000 … 25 = 2007-2008), and for each tally the journal entry it links to, e.g. https://www.akleg.gov/basis/Journal/Pages/23?Chamber=H&Bill=HB%20414&Page=02822. Fetched at one request a second. The site's robots.txt allows general user agents but disallows AI crawlers by name, and asks that content not be used to train AI.

**Coverage**

| Years | Bills found | Votes | Member names |
|---|---|---|---|
| 2000-2008 | 62 of 62 | 76, on 15 bills | all 76 |

- `votes_covered` is `member` throughout. Every tally in a bill's history was found in the journal, and every name list adds up to it.
- Bills without votes never reached a floor vote.

**Conventions**

- Seven bills are listed under two UUIDs of one legislature (SB 146 and SCR 8 in 2001-02; HB 414 and SB 187 in 2003-04; HB 87, SB 66 and SB 76 in 2005-06). Both copies are written, with the twin named in the log's `note`; votes should be counted once. HB 414 became law, so AK2003H414 is `Enacted` too.
- Final passage is often also the vote on the effective date clause. It is one file; a separate roll call on the clause is its own file.
- Committee reports list members' recommendations ("DP", "NR") in the history. They are not roll calls and are not in `votes/`.
- Names printed in capitals are prime sponsors (`sponsor`), the rest `cosponsor`. Members of the other chamber can cosponsor, so each sponsor has an extra `chamber` field. Bills requested by the governor list the Rules Committee.
- The journal records votes as changed on the floor. Vacant seats are left out of `other`.

## Tracker-only bills (`output_missing/`)

6 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/AK_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=AK/output_missing python3 AK/code/scrape_bills.py
```

- **Source:** as above.
- **Votes:** 4, 4 with member lists.
