# NJ Election Bill Scraper

`code/scrape_bills.py` builds records for 624 New Jersey election bills (2000-2001 through 2008-2009 legislatures, plus six from 2026) from the Legislature's own bulk files. No pages are scraped.

```
python3 NJ/code/scrape_bills.py    # from the repo root
```

- **Sources:** https://pub.njleg.state.nj.us, retrieved 31 December 2026. `leg-databases/<year>data/` has status, history and sponsors; `votes/A<year>.zip` and `S<year>.zip` have floor votes by member; `votes/CA<session>.zip` and `CS<session>.zip` have committee votes by member.
- **Same-bill check:** two of three must agree: title, bill number with legislature in our text, primary sponsor. All 624 passed.
- **Floor votes:** a roll call is kept only when its chamber, date, kind of vote and counts match a tally in the bill's history. Otherwise the tally is written without names (8 votes).
- **Committee votes:** kept when the history shows the committee acting that day. The description starts with `Committee vote`. They have no separately printed tally; counts are summed from the members.
- **Output:** the folders and log in `OUTPUT_FORMAT.md`. `votes_covered` is `member` for every bill.
- **Cache:** zips are kept in `intermediate`; delete one to fetch it again.

Limits:
- Abstentions and members not voting are both `NV`; `other` counts them together.
- The 2006 and 2007 Senate files also hold some 2005 votes for reused bill numbers. The history match removes them.
- When a chamber took two votes on the same kind of motion in a day, the file merges the member lists, so only tallies are written.
- Votes in early January of an even year belong to the legislature that began two years before.
- Sponsors include members of the other chamber, because New Jersey adds them when bills are combined or substituted. Withdrawn sponsors are left out.
- Bills listed in both years of a legislature are written under both UUIDs; the log's `note` names the twin.
- Voice votes (e.g. 2001 AR90) are not votes.

## Tracker-only bills (`output_missing/`)

15 bills that only the tracker lists, of 16 looked for, added 31 December 2026 in the same format. The list is `output_missing/NJ_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=NJ/output_missing python3 NJ/code/scrape_bills.py
```

- **Source:** as above, plus the 2020-2021 database, `leg-databases/2020data/DB2020_TEXT.zip`.
- **Votes:** 7, 6 with member lists. One roll call of NJ2006A3619 does not match the bill's history and is left out.
- **NJ2009A4201** (Fair Release and Reentry Act) is kept because it gives released inmates written information on their right to vote.
- **Not found:** NJ2020A4970. The number was never used; the database has it without title, date or sponsor.
