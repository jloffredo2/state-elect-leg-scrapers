# MO Election Bill Scraper

`code/scrape_bills.py` scrapes the 2001-2009 Missouri election bills that election-roll-call knows only from SLES.

```
python3 MO/code/scrape_bills.py    # from the repo root; needs pdftotext (poppler)
```

- **Source:** the Missouri House's document site (documents.house.mo.gov/billtracking), which the House names as the place to get legislative data. No key; one request a second; retrieved 31 December 2026.
  - Bill pages (House and Senate bills): title, sponsor, last action.
  - Action pages (House bills only): full history, with tallies for both chambers.
  - House Journals, every day of each regular session (HTML 2001-2002, PDF 2003-2009): each member's vote.
  - Introduced text, for the full co-sponsor list (the bill page stops at two names).
- **Coverage:** House roll calls with members, 2001-2009. Senate votes on House bills have a tally only. Senate votes on Senate bills are not available from this source.
- **Checks:** a member list is kept only if its counts equal the printed totals. A journal vote is given to a bill only if the vote's own sentence names it, or it was the bill then before the House. Every House tally in the histories was found in the journal. A vote on combined bills ("HBs 1461 & 1470") goes to the first bill.
- **votes_covered:** `member`, but `none` for a Senate bill that may have reached a floor and has no vote here.
- **Output:** `output/bill_metadata`, `bill_history`, `sponsors` and `votes`, per `OUTPUT_FORMAT.md`. `output/MO_scrape_log.csv` has one row per bill.
- **Cache:** downloads are kept in `intermediate/`; `.missing` marks a page the site does not have. Delete a file to fetch it again.

Limits:
- Senate bills: the history is the last action only, and no Senate vote is shown even for enacted bills. senate.mo.gov was not used.
- Members who share a surname are told apart only by the `district` field (Johnson 47, Johnson 90). Match on both.
- "Mr. Speaker" is replaced by his or her name (Kreider, Hanaway, Jetton, Richard). "Present" is `NV`; "Absent with leave" is `Excused`.
- Previous-question motions on a pending bill are included; quorum calls are not.
- Committee votes are not published with counts.

## Tracker-only bills (`output_missing/`)

9 bills that only the tracker lists, of 14 looked for, added 31 December 2026 in the same format. The list is `output_missing/MO_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=MO/output_missing python3 MO/code/scrape_bills.py
```

- **Source:** as above.
- **Votes:** 12, 12 with member lists. MO2001S427, MO2001S476, MO2001S62 and MO2002S675 are `none`: the Senate votes are not available. The votes under MO2001S476 are on the combined bill HS HCS SS SCS SBs 476, 427 and 62.
- **MO2009H693** is about the A+ schools program. It is kept because it lets students count work as an election judge toward their community service.
- **Not found:** MO2001SCR15, MO2001SCR16, MO2002SJRR23, MO2004SJRR33 and MO2007SJRR28. They are Senate resolutions with no page on the House site, and senate.mo.gov was not used.
