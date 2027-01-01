# KY Election Bill Scraper

`code/scrape_bills.py` scrapes the 2001-2009 Kentucky election bills listed in `output/KY_bills_to_process.csv`. Needs `tesseract` and `poppler` (both free).

```
python3 KY/code/scrape_bills.py    # from the repo root
```

- **Source:** the Legislative Record at `apps.legislature.ky.gov/record/05RS/HB100.htm` (title, sponsors, history with floor tallies). `HCR 43` is `HC43` there, but its vote sheet is under `08rs/hcr43/`. No key; one page a second.
- **Members' votes:** scanned roll call sheets (`<bill>/vote_history.pdf`), which exist from 2006. House sheets list names; Senate sheets are a grid of marked circles. They are read with OCR and image rules, no language model.
- **House votes 2002-2004:** the roll call appendix of the printed House Journal, from the text of three Internet Archive scans: `https://archive.org/download/<item>/<item>_djvu.txt` for `jhouseky2002v5`, `jhouseky2003v3` and `jhouseky2004v4` (retrieved 2026-12-31). The script keeps only our bills' entries (`intermediate/journals/<year>_house_votes.json`) and deletes the full text. Entries are matched on bill, date and exact Yeas and Nays; misread spellings are corrected only when one member fits, and the log lists them.
- **Checks on each sheet:** every name must match the session's sponsor index (`spon_H.htm`, `spon_S.htm`), no name may repeat, and the Yea and Nay counts must equal the tally in the history (amendment votes: the tally printed on the sheet). Otherwise only the tally is kept, and the log says why.
- **Coverage:** all 160 bills found. `votes_covered` is `member` for 2006-2009 and for the 7 bills of 2002-2004 whose only votes were in the House; otherwise `tally`. 34 of the 35 House votes of 2002-2004 have members; HB 703 (2002) has one unreadable name, so it keeps its tally only.
- **Same-bill check:** title and sponsor against SLES; the two resolutions against our text.
- **Cache:** `intermediate/html`, `intermediate/rosters`, `intermediate/votes` (each PDF and its reading as JSON; delete the JSON to read a sheet again).

Limits:
- No member votes for 2001, 2005, or the Senate before 2006. UKnowledge has scanned journals (Senate 2005 among them) but refuses automated downloads (403).
- Votes are as recorded. Members who later asked to have a vote changed appear only in the separate "vote modifications" files, which are not used, or (2002-2004) in the log.
- Senators with no circle marked, and House members under "Not voting" or "Abstained", are `NV`. The journals do not list members who did not vote. `other` counts them where there is a member list, and is 0 otherwise unless the history gives a third number.
- Amendment votes appear only when a sheet exists (2006 on). Committee votes are not published.

## Tracker-only bills (`output_missing/`)

3 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/KY_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=KY/output_missing python3 KY/code/scrape_bills.py
```

- **Source:** as above.
- **Votes:** 3, 1 with member lists. KY2002H611 has a member list; the two resolutions have counts only.
- **KY2002H611** closes public offices on election day, a borderline topic.
- The 2002 House Journal entries for these bills are in `intermediate/journals/2002_house_votes_missing.json`.
