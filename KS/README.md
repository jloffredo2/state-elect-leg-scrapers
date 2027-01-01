# Kansas, 2001-2008

`code/scrape_bills.py` builds the records for the 88 bills in `output/KS_bills_to_process.csv`. Retrieved 31 December 2026.

**Source.** The daily House and Senate journals, every session day of the 2001-02 to 2007-08 terms. Listings: https://www.kslegislature.gov/historical_data/journals/2002/ (also `2004/`, `2006/`, `2008/`); files are named `<year>_<H|S>_Journal_<MMDD>.pdf`. Each folder holds both years of a term. The approval of SB 218 (2001) is from https://www.kslegislature.gov/historical_data/sessionlaws/2002/2001_O_SessionLaws_Chapter159.html.

The journal PDFs (about 220 MB) were deleted after the checks to save space. The script downloads them again if it is rerun.

**Coverage**

| Years | Bills found | Votes | Member names |
|---|---|---|---|
| 2001-2008 | 88 of 88 | 98, on 38 bills | all 98 |

- `votes_covered` is `member` throughout: the number of files equals the last session-day number for every chamber and year, and every roll call is printed with names.
- Every list adds up to its printed tally.

**Conventions**

- Each history row is a journal paragraph that names the bill, shortened, under the journal's own heading. Lists of bills are cut down to the bill in question (`…` marks a cut). Approvals carry the date of signature.
- Bill numbers run across a two-year term, so a bill's votes can fall in the year after the one in its UUID.
- Substitutes keep the bill number but can change subject: SB 256 (2001) was introduced on recounts and enacted in 2002 as the state senate map.
- "Present and passing" and "present but not voting" are `NV`; "absent or not voting" is `Absent`.
- HB 2683 (2008): the Senate reopened its final roll call to add one vote. Only the corrected count is kept.
- The first sponsor listed is `sponsor`, the rest `cosponsor`. Most bills are committee bills.
- "Announcing rejection" of SB 95 (2003) and SB 519 (2008): the House struck both from its calendar, without a roll call.
- The validator's "history shows a tally" cases are statute citations such as 25-205.

## 2013 special session

`code/scrape_bills_2026.py` adds the two election bills of the special session of 3-4 September 2013, KS2013S1 and KS2013H2001, which LegiScan and SLES lack. Output is in `output_2026/`; `output/` is unchanged.

- **Source:** bill pages under https://kslegislature.gov/li_2013s/b2013_14/measures/ (`sb1`, `hb2001`), checked against the four daily journals and the Actions and Subject Index Report of 11 September 2013. Retrieved 31 December 2026.
- **Votes:** none. Both bills died in committee. `votes_covered` is `member` because all four journals were searched and print every roll call with names.
- The Actions Report cites HB 2001 in a 122-0 motion under HB 2002. The journal shows that vote was on HB 2002.
- HB 2001 died on 5 September on its bill page and 4 September in the Actions Report. The bill page's date is kept.

## Tracker-only bills (`output_missing/`)

6 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/KS_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=KS/output_missing python3 KS/code/scrape_bills.py
```

- **Source:** the daily journals, as above, now also for 2009-2010.
- **Votes:** 11, 11 with member lists.
- **Read by hand:** titles, sponsors and introduction dates are in `RESOLUTIONS` in the script, because the journals print resolutions differently from bills.
- **KS2003HCR5005:** the 2004 conference report replaced its text with a marriage amendment. The votes of 2004-05-01 (Senate) and 2004-05-04 (House) are on that, and their descriptions say so.
- **KS2010SCR1622:** journal votes on appointments listed next to it are dropped.
