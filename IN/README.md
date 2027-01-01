# IN Election Bill Records

`code/scrape_bills.py` builds records for the 224 Indiana election bills of 2001-2009 in `output/IN_bills_to_process.csv`.

```
python3 IN/code/scrape_bills.py    # from the repo root; needs requests, lxml, poppler (pdftotext, pdftoppm) and tesseract
```

Source: the legislature's archive, `archive.iga.in.gov`, retrieved 31 December 2026 and kept as text in `intermediate/archive` (one request a second):
- `/<year>/bills/bill_listing.html` and `/<year>/bills/joint_resolutions.html` (2001: `/2001/joint_resolutions.html`) link each bill page, which links its action list and roll calls.
- Roll calls: `/<year>/bills/PDF/<Hrollcal|Srollcal>/<number>.PDF.pdf`.
- Senate roll calls of 2001-2004 are not posted singly. They are scans at the back of `/<year>/<year>_House_Senate_Journal.pdf` (30-42 MB each), read with tesseract into `<year>_senate_sheets.txt`. The PDFs and images are not kept.
- The archive answers its index page with status 200 for anything it lacks, and for clients that send no browser-style User-Agent. The script treats that page as missing.

Output is `output/bill_metadata`, `bill_history`, `sponsors` and `votes`, as in `OUTPUT_FORMAT.md`; `output/IN_scrape_log.csv` has one row per bill.

- A vote is kept with names only if the sheet names the bill, agrees with the action list's tally, and its lists match that tally. A misread letter in a scanned name is repaired only when one senator missing from that sheet fits.
- Two votes are tally only: SB 403 of 2002 (Senate, 43-7; damaged scan) and SB 15 of 2005 (Senate roll call 112; no sheet).
- Committee votes (numbers from 5000) are scans and are left out.
- House sheets say "Mr. Speaker"; the script writes his surname. "Young, R" is written "Young, Richard", because R. Michael Young appears beside him as "Young, M".
- `SJRR4`, `SJRR2`, `SJRR5` and `H580` are not Indiana bill numbers. They are read as SJR 4 (2004), SJR 2 (2006), SJR 5 (2007) and SB 580 (2007), whose digests fit the tracker's topics. **The texts we hold for the three resolutions are of unrelated Senate bills.**

## Tracker-only bills (`output_missing/`)

4 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/IN_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=IN/output_missing python3 IN/code/scrape_bills.py
```

- **Source:** as above.
- **Votes:** 4, 4 with member lists.
