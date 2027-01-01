# ND Election Bill Scraper

`code/scrape_bills.py` scrapes the 55 North Dakota election bills of 2001-2007 listed in `output/ND_bills_to_process.csv`. The legislature meets in odd years only.

```
python3 -I ND/code/scrape_bills.py    # from the repo root; needs curl and pdftotext
```

- **Sources, all at ndlegis.gov:** bill actions and overview pages (`/assembly/59-2005/regular/bill-actions/ba1100.html`, `/bill-overview/bo1100.html`) and the daily House and Senate Journals they cite (`/assembly/59-2005/regular/journals/hr14.pdf`) for each member's vote.
- **Coverage:** every bill was found, and roll calls are complete for 2001, 2003, 2005 and 2007 (`votes_covered` = `member`). All 110 floor votes have member lists.
- **Checks in the script:** a member list is kept only when its names equal the printed counts, and every floor tally in a bill's history must match a journal roll call on that day. All did.
- **Cache:** `intermediate/html` and `intermediate/journals`; delete a file to fetch it again.

Notes for users:
- The site's action dates are one day early (it stores midnight UTC in Central time). The script corrects them; all 111 journal dates checked agree with the corrected dates.
- Four resolutions have no roll call because the journal records a voice or verification vote: HCR3014, HCR3044 and SCR4014 (2005) and HCR3051 (2007). The House vote on HCR3039 (2001) was also not a roll call; the source prints it as 0-0.
- Committee tallies ("do pass y 013 n 000") stay in the history only: they have no names, and the date is the report's, not the vote's.
- 2001 and 2003 pages list no sponsors. Those sponsors come from the heading of our copy of the official bill text, where the first name listed is the prime sponsor.
- Sponsors carry a `chamber` field, because members of both chambers sponsor the same bill. Match them by that field, not by the bill's chamber.

## Tracker-only bills (`output_missing/`)

3 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/ND_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=ND/output_missing python3 ND/code/scrape_bills.py
```

- **Source:** as above.
- **Votes:** 5, 5 with member lists.
- Sponsors of HB 1250 and SB 2295 of 2003 come from the bill text.
