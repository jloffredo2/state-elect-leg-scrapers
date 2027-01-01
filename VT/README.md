# VT Election Bill Scraper

`code/scrape_bills.R` covers the Vermont election bills in `output/VT_bills_to_process.csv`.

```
Rscript --no-init-file VT/code/scrape_bills.R    # from the repo root; needs poppler and tesseract
```

- **2009-2016:** bill pages at legislature.vermont.gov (title, sponsors, number of roll calls) and the site's status feed (`/bill/loadBillDetailedStatus/<session>/<id>`). 11 rows, 7 measures; the four 2015-2016 ones are listed under two UUIDs each (`note` in the log names the twin). None had a roll call, and the site would show members' votes, so `votes_covered` = `member`.
- **2001-2008:** the House Clerk's [roll-call books](https://legislature.vermont.gov/house/clerk-of-the-house/roll-call-books), scanned PDFs at `/assets/Clerk-of-the-House-Documents/Roll-Call-Books/<year>_House-Roll-Call-Votes.pdf`, retrieved 31 December 2026 and read with tesseract. Each book's index lists every House roll call of the year. Five of our 39 rows have votes: 13 roll calls, all with members matching the printed Yea, Nay and Absent counts.
- **Cache:** pages and OCR results are in `intermediate`. The PDFs were deleted; the script downloads a book again only if a page's OCR is missing. robots.txt asks for 30 seconds between requests, which the script keeps, and lists the status feed as disallowed for crawlers.

Limits:
- The five 2003-2008 bills have House votes only: no Senate votes, no `sponsors` file, and a history that holds just these votes. `votes_covered` = `none`. Do not replace other sources' sponsors or history with them.
- Their status comes from the act text we hold (H.460, S.167) or the failed veto override (H.26). S.164 and S.270 have no status.
- Members are printed as "Surname of Town"; the town is in `district`. Two members can share a surname (Clark, Johnson, Martin, Miller, Smith, Winters), so match on name and town.
- The other 34 rows have `found` = NA and no output: no House roll call in the books and no other source before 2009.
- The script does not parse roll calls on the 2009-2016 bill pages. If a page lists any, the bill gets `votes_covered` = `none` and a note.

## Tracker-only bills (`output_missing/`)

5 bills that only the tracker lists, of 7 looked for, added 31 December 2026 in the same format. The list is `output_missing/VT_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=VT/output_missing Rscript VT/code/scrape_bills.R
```

- **Source:** the act text we hold, which gives the title, act number and approval date. There are no sponsors or other actions.
- **Votes:** None. The House roll-call books list no vote on these bills, and Senate votes are unknown (`none`).
- **Not found:** VT2001S197 and VT2002HJR17. Neither is in the roll-call books, and there is no other source before 2009.
