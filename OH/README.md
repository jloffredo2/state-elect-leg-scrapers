# OH Election Bill Records

`code/scrape_bills.py` builds records for the 46 Ohio election bills of 2001-2008 in `output/OH_bills_to_process.csv`.

```
python3 OH/code/scrape_bills.py    # from the repo root; needs requests, lxml and pdftotext (poppler)
```

Sources, all retrieved 31 December 2026 and kept as text in `intermediate/`:
- **Journals, 2003-2008** (votes, dated history): the State Library of Ohio's copies on OCLC's viewer. Folders are in `HARVESTS` in the script: 125th General Assembly (257 journals, House only), 126th (508) and 127th (487), both chambers.
- **Status reports** (dates, governor's action): `legislature.ohio.gov/files/lsc/statusreport<GA>/<GA>_<HB|SB|HJR>_<n>_statusreport.pdf`.
- **Document service** (sponsors, titles): `search-prod.lis.state.oh.us/api/v2/general_assembly_<GA>/legislation/<hb|sb|hjr><n>/`.

Output is `output/bill_metadata`, `bill_history`, `sponsors` and `votes`, as in `OUTPUT_FORMAT.md`; `output/OH_scrape_log.csv` has one row per bill. Each vote is tied to the measure named last before it in the journal, and names are kept only when the lists match the printed tally.

Limits:
- **2001-2002:** no journals are online. HB 5 and HB 406 became law, so their floor votes are missing and `votes_covered` is `none`. The status reports show the other 16 never reached the floor, so those are `member` with no votes.
- **2003-2004:** there are no Senate journals. HB 262 passed the Senate on 28 April 2004 and that vote is missing; its five House votes are kept and it is marked `member`. No other bill reached the Senate floor.
- SB 380 of 2008 was vetoed. The report gives no veto date, so the history ends when it was sent to the governor.
- Journals give surnames, with an initial only where members share one. House votes before 5 October 2005 print plain "McGregor", written here as "McGregor, J" because Ross McGregor had not yet joined.
- Several amendment votes on one bill can share a date and tally (HB 3, HB 312). They are separate votes.
- `description` is the act's long title; `title` is the status report's short one.

## Tracker-only bills (`output_missing/`)

1 bill that only the tracker lists, of 3 looked for, added 31 December 2026 in the same format. The list is `output_missing/OH_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=OH/output_missing python3 OH/code/scrape_bills.py
```

- **Source:** OH2003HJR12 is not on the site. Its title and sponsors are from the House Journal of 23 December 2003 and are stored in the script.
- **Votes:** None.
- **Not found:** OH2001HJR14 and OH2003SJRR11. The site has no documents for them, and the 2001-2002 journals and the 2003-2004 Senate journals are not available.
