# Pennsylvania, 1995-2008 records (December 2026)

`code/scrape_bills_2026.py` writes `output_2026/` (`bill_metadata`, `bill_history`, `sponsors`, `votes`, `PA_scrape_log.csv`) for the 50 bill IDs in `output_2026/PA_bills_to_process.csv`: 37 that lacked records, and 13 whose votes in `output/` were tallies only. `output/` is unchanged; for a bill in both, the votes here replace all of its older ones.

Run from the repo root: `python3 -I PA/code/scrape_bills_2026.py`. Needs poppler and tesseract.

## Sources (retrieved 2026-12-31)
- Bill history XML, one zip a session, from https://www.palegis.us/data (`intermediate/bill_history/`): titles, sponsors, actions, tallies.
- House and Senate Journals, 67 chamber-days with a vote on these bills:
  - `https://www.palegis.us/house/session/journals?sessYr=YYYY&sessInd=0&pdfName=YYYYMMDD.pdf` (`.PDF` for some years, such as 2000)
  - `https://www.palegis.us/senate/session/journals?sessYr=YYYY&sessInd=0&pdfName=SjYYYYMMDD.pdf`
- The PDFs were deleted to save space. Their text is in `intermediate/journals/` (not in git): `.html.gz` is the PDF's own text, `.ocr` a tesseract reading, `.columns` a reading one column at a time for seven hard scans.

## Members' votes
Each roll call is tied to its bill by the last call-up line before it. Names are matched to the session's members. A list is kept only if its yeas and nays equal the printed count and the readings agree on every member they both place. Journals are scans except the House from 2002.

| Bill year | Bills | Votes | With members |
|---|---|---|---|
| 1995-1999 | 12 | 73 | 68 |
| 2001-2007 | 38 | 165 | 165 |

## Limits
- PA1997HB1760, House, 1998-02-09 (6-190): that day's journal is not on the site, so the vote is a tally and the bill is marked `tally`.
- Four House amendment or procedural votes are tallies because the scans are unreadable: two on PA1995HB1212 (1995-04-26), one on PA1997SB1136 (1997-10-29) and one on PA1997HB1760 (1998-02-11, 103-96).
- Votes come only from days with a floor vote on the bill; amendment votes on other days are not covered. Adjournment and nomination votes are left out.
- Rep. Forcier (district 6) is BROWN in 1995-98, as the journals print her.
- Bills listed under two years (such as PA2001S607 and PA2002S607) are one bill, noted in the log.
