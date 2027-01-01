# TX election bills with votes, 2026 scrape

`code/scrape_bills_2026.py` scrapes the bills in `output_2026/TX_bills_to_process.csv` (1995-2007 and 2017-2025). The earlier scrape in `output/` is unchanged.

```
python3 TX/code/scrape_bills_2026.py    # from the repo root
```

- **Sources (retrieved 2026-12-31, no key needed):**
  - Bill pages: `https://capitol.texas.gov/BillLookup/History.aspx?LegSess={session}&Bill={bill}`.
  - House journals: `https://journals.house.texas.gov/hjrnl/{session}/html/`. Senate journals: `https://journals.senate.texas.gov/sjrnl/{session}/html/`. File names for 2025 are listed at `https://salsajournalwebservices.legis.texas.gov/api/v1/JournalWebSite/journals-for-legislature/89/S`.
  - 1995 and 1997 scanned journals: `https://lrl.texas.gov/collections/journaldetail.cfm?chamber=H&legSession=74-0` (`S` for the Senate, `75-0` for 1997), which links PDFs such as `/scanned/HouseJournals/74/MMDDYYYY_day_page.pdf`.
- **Output:** the four folders in `OUTPUT_FORMAT.md` and `TX_scrape_log.csv`, one row per bill. All 871 bills were found.
- **Coverage:** the votes were counted against the recorded votes in each bill's history, by day and chamber, in all years. 1,254 of 1,265 floor votes name the members. Committee votes are counts only.
- **Cache:** journals were deleted from `intermediate/` after use. A rerun downloads them again.

Limits:
- `roll_call_source` says where names come from. `printed`: listed in the journal. `derived`: the Senate journal names only nays and absentees, so the yeas are the rest of that day's roll, kept only when the count equals the printed tally. `tally`: no names, because none were printed or they did not match the tally.
- Each sponsor has a `chamber`; second-chamber sponsors sit in the other chamber from the bill.
- Members' later statements ("I intended to vote no") are not applied.
- The presiding officer is listed by surname in capitals (`CRADDICK`).
- One vote taken on several bills at once is left out, although each bill's history cites it: the 2021-08-07 and 2025-08-15 motions in writing, Record 1710 of 2017, and Record 378 of 2001 (a vote on HB 2388 that other bills borrowed). The log's `note` marks the 9 bills.
- House consent calendars have one record number for many bills. Each bill's own result is used when the journal prints one.
- Voice votes have no file. Five resolutions of 1995 and 1999 were adopted that way.
- TX2025S1540: the history shows two Senate votes on 2025-05-31, but the journal prints a tally for one; the other was a rule suspension by unanimous consent.
- TX2021S21 and TX2021S26 were first written as the regular-session bills (bail; religious freedom). They are the bills of the third and second called sessions (federal elections; study of the voting period), as in our stored texts, and were rewritten on 2026-12-31 after their rows in the input list were corrected. Neither left the filing stage.

## Tracker-only bills (`output_missing/`)

7 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/TX_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=TX/output_missing python3 TX/code/scrape_bills_2026.py
```

- **Source:** as above; the 2009 House Speaker (Straus) was added.
- **Votes:** 5, 2 with member lists.
