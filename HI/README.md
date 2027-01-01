# HI Election Bill Records

`code/scrape_bills.py` builds the 2001-2008 Hawaii election bills from the legislature's data site. Retrieved 2026-12-31.

```
python3 HI/code/scrape_bills.py [2007 2005 2003 2001]    # from the repo root; needs pdftotext, tesseract, certifi
```

- **Source:** https://data.capitol.hawaii.gov only, one request every 2 seconds. www.capitol.hawaii.gov blocks automated access and was not used.
  - Status pages: `/sessions/session<year>/Status/<bill>.asp` (2001-2006), `.htm` (2007).
  - 2008: per-bill feeds `/sessions/session2008/rss/<bill>.xml`; titles and introducers from `/sessions/session2008/Lists.zip`.
  - House Journal: `/sessions/journal/House/<year>/`. Senate Journal: `/sessions/journal/Senate/<year>/`.
- **Carryover:** bills run across two years and the second year's page repeats the first. Resolution numbers restart each year, so a resolution uses only its own year's page.
- **Committee votes:** every member is named on the status record.
- **Senate floor votes:** the status record prints the counts and names the noes and excused. Ayes are the rest of the roster (`code/senators.csv`).
- **House floor votes are derived:** the journal prints the count of ayes, the status record names the noes and excused. Ayes are the rest of that year's roster (journal front section), kept only when they equal the printed count.
- **Test of the derived ayes:** on the 31 journal days read, 2,292 of 2,365 counted House votes close (ayes + named noes + named excused = 51, every name on the roster); the misses seen are misread scans or the journal's own miscounts. Veto overrides print every name: in the 13 that could be compared, the derived list was identical. House rosters for 2003-2008 match our legislator panel by district.
- **Coverage:** `member` for 267 of 269 bills. HB 1924 of 2002 is `tally` (a postponement with two unnamed excused). HCR 117 of 2001 is `none`: its House adoption names three noes but prints no count; its two committee votes are kept.
- "Ayes with reservations" are ayes. `other` is the number excused.

Limits:
- Second Readings, referrals and House adoptions of resolutions pass by voice: dissenters are named but no count is printed, so there is no vote file. They are in the history.
- "Recalled from committee with 17 Ayes" (HB 264 and HB 933 of 2001, HB 1924 of 2002) gives only ayes, so there is no vote file.
- Two 2001 House Finance votes (HB 168, HCR 117) print ayes without those "with reservations"; the tally here adds them.
- If the journal and the status record disagree on the noes, no vote is written.
- The 2001-2006 journals are scans. Names in the vote files come from the status record and the roster, not the scanned vote text.
- Sponsors are the introducers in printed order, the first as `sponsor`; "(BR)", by request, is dropped.
- SB 1956 of 2007 was vetoed; the Senate voted to override, and no House override vote is on record.

Journal PDFs were deleted after their text was saved in `intermediate/text`; the script downloads them again if the text is missing. `code/ocr_pages.py` read the pages without a text layer.

## Tracker-only bills (`output_missing/`)

7 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/HI_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=HI/output_missing python3 HI/code/scrape_bills.py 2007 2005
```

- **Source:** as above.
- **Votes:** 14, 14 with member lists. HI2006H2454 is `none`: the journal and the status record differ on one House vote. Its votes that do agree are written.
