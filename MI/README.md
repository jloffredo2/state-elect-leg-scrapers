# MI Election Bill Scraper

`code/scrape_bills.py` scrapes the Michigan election bills in `output/MI_bills_to_process.csv`: 273 from 2001-2008 and 4 from 2026.

```
python3 MI/code/scrape_bills.py    # from the repo root; needs requests, lxml and pdftotext (poppler)
```

- **Sources (retrieved 31 December 2026):** bill pages at `www.legislature.mi.gov/Bills/Bill?ObjectName=2001-SB-0173` (title, sponsors, history, tallies) and the House and Senate Journal PDFs at `/documents/2001-2002/journal/House/pdf/2001-HJ-12-06-085.pdf` (each member's vote). No key needed. The site's policy allows one request a second.
- **Votes:** every roll call numbered in a bill's history, plus recorded votes on amendments, substitutes, reconsideration and immediate effect that appear only in the journal under that bill. A member list is kept only when its Yea, Nay, Excused and Not Voting counts equal the printed ones and the journal names the same bill above it.
- **Same-bill check:** sponsor, and introduction date or bill number and amended act, against our text. Five bills were confirmed by hand (`CONFIRMED` in the script).
- **Output:** `output/bill_metadata`, `bill_history`, `sponsors` and `votes`, as in `OUTPUT_FORMAT.md`. `output/MI_scrape_log.csv` has one row per bill.
- **Cache:** pages and journals are kept in `intermediate`; delete a file to fetch it again.

Limits:
- `votes_covered` is `member` for every bill. All enacted bills show a roll call in both chambers.
- House votes do not list absent members, so `other` is 0 there. Senate votes list Excused and Not Voting.
- Committee votes are not covered.
- Recorded motions that cover several bills at once (rule suspensions), quorum calls and motions whose subject the journal does not state plainly are left out.
- The sponsor pages use short first names (Dave Woodward, Liz Brater), which the panel may list differently. "Lemmons, Jr." and "Lemmons, III" both served in 2005-2006.
- "Jones, Hayes" in roll call 1261 (13 December 2006) is one member as printed: the list totals 105 only when it is counted once. The panel has no such member.
- SB 642 of 2007 never left committee, although our record has it as enacted.
