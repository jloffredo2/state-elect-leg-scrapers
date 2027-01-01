# NE Election Bill Scraper

`code/scrape_bills.py` builds the records of the 2001-2010 Nebraska election bills listed in `output/NE_bills_to_process.csv`.

```
python3 -I NE/code/scrape_bills.py    # from the repo root; needs curl, pdftotext and pdfinfo
```

- **Sources:** the Legislative Journals of the 97th to 101st Legislatures (`nebraskalegislature.gov/FloorDocs/<legislature>/PDF/Journal/r1journal.pdf` and `r2journal.pdf`) for introducers, history and votes. Enactment dates come from the approval line of our copies of the slip laws. No key needed.
- **One chamber:** every vote has `chamber` S.
- **Output:** `output/bill_metadata`, `bill_history`, `sponsors` and `votes`, in the same JSON format as the other states. `output/NE_scrape_log.csv` has one row per bill.
- **Cache:** the ten journals are kept in `intermediate/journals` (the 2001 volume is 92 MB); a rerun makes no requests.
- **Checks:** a member list is kept only if its names match the printed counts and are all senators of that legislature.

Limits:
- Final Reading, veto overrides and votes where a senator asked for a record have member lists. Other floor votes (advancing a bill, amendments, motions) are printed as counts only, so their `roll_call` is empty.
- Many advancements to engrossment were voice votes. Calls of the house are left in the history, not written as votes.
- Carryover bills are listed under both years; both files are written and the log's `note` names the twin. Actions and votes keep their real dates, so NE2006L682 passed in 2005.
- "Indefinitely postponed with all bills not otherwise disposed of" is the motion or notice closing each second session.
- The 2001-2002 journals are scans. Senators' names misread by the scan are corrected only when one absent senator fits; misspellings in titles and history text are left.
- LR336 (2002) is an interim study resolution, referred and never voted on.

## Tracker-only bills (`output_missing/`)

4 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/NE_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=NE/output_missing python3 NE/code/scrape_bills.py
```

- **Source:** as above, plus the two journals of the 103rd Legislature (2013-2014) for NE2014LA661.
- **Votes:** 7, 3 with member lists.
- **NE2014LA661** is LB 661A, the appropriation for online voter registration (LB 661). Its text in the list is from the slip law on the same site.
