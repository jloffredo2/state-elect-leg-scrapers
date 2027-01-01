# Oregon, 2001-2010

`code/scrape_bills.py` builds the records for the 163 bills in `output/OR_bills_to_process.csv`. Retrieved 31 December 2026.

**Sources** (site: https://www.oregonlegislature.gov/)

- 2007-2010: the OData API, https://api.oregonlegislature.gov/odata/ODataService.svc/ (floor and committee votes).
- 2005: measure histories for both chambers, printed in the House Journal, `chief-clerk/Documents/2005_RegularSession.pdf`.
- 2001: House Journal only, `chief-clerk/Documents/chiefclerk_2001finaljournal.pdf`. 2003: Senate Journal only, `secretary-of-senate/Documents/2003_04_final_journal.pdf`. The other chamber's journal is not online for either year.
- 2001 and 2003 also use the chapter tables in `citizen_engagement/Reports/{2001,2003}SummaryOfLegislation.pdf`, passage dates on enrolled bills (`bills_laws/archivebills/`) and three Oregon Laws chapters (`bills_laws/lawsstatutes/`).

The journal and summary PDFs (39 MB) were deleted after the checks; the script downloads them again if it is rerun.

| Years | Bills | `votes_covered` | Votes |
|---|---|---|---|
| 2001 | 53 | 44 `member`, 9 `none` | 17 House floor |
| 2003 | 24 | 15 `member`, 9 `none` | 9 Senate floor |
| 2005 | 17 | `member` | 14 floor |
| 2007-2010 | 69 | `member` (68) | 48 floor, 41 committee |

- **Votes in the missing chamber are absent in 2001 (Senate) and 2003 (House).** Bills from that chamber that never reached the other have an empty history and `none`.

**Conventions**

- Oregon names only members who did not vote aye. Ayes are the other seated members, kept only when they equal the printed count. HB 2674's vote of 3 May 2001 is a tally only, because members changed votes afterwards.
- "Excused for business" is `Excused`. The presiding officer is listed by surname.
- Each member sponsor has an extra `chamber` field, since members sponsor bills across chambers. Chapter entries taken from the summaries have no date.

## Tracker-only bills (`output_missing/`)

16 bills that only the tracker lists, of 17 looked for, added 31 December 2026 in the same format. The list is `output_missing/OR_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=OR/output_missing python3 OR/code/scrape_bills.py
```

- **Source:** as above.
- **Votes:** 7, 7 with member lists.
- **Not found:** OR2001HJR15. The House Journal gives only its number, never a title, so it could not be confirmed.
