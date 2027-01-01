# MS Election Bill Scraper

`code/scrape_bills.R` scrapes the 659 Mississippi election bills in `output/MS_bills_to_process.csv`, regular sessions 2001-2009.

```
Rscript --no-init-file MS/code/scrape_bills.R    # from the repo root; needs pdftotext
```

- **Source:** the Legislature's bill status system at its older public host, e.g. `https://billstatus.ls.state.ms.us/2009/pdf/history/HB/HB1137.xml` (`.htm` to 2007). Retrieved 31 December 2026, under one page a second. The newer host, billstatus.lbo.ms.gov, answers scripts with a 403 challenge and was not used. The script stops if the old host refuses or redirects.
- **Same-bill check:** 60% of the page title's words in our text, or the author in our record. All 659 passed.
- **Votes:** the roll-call PDFs linked from the history. Each must name the bill, and every printed total must equal the number of names; all 71 do.
- **Cache:** pages and PDFs are kept in `intermediate/`; delete one to fetch it again. Vote files that a rerun renumbers go to `intermediate/replaced_votes`.

| Years | Bills | `votes_covered` |
|---|---|---|
| 2001-2006 | 401 | `none`: the site has no roll calls before 2007 |
| 2007-2009 | 258 | `member`: every enacted bill has votes; most bills died in committee |

Limits:
- Members who share a surname are told apart only by `district`, in both `roll_call` and `sponsors`. Match on it, or the name looks repeated within a vote.
- "Mr. Speaker" is written as McCoy, Billy (Speaker 2004-2012).
- `NV` covers absent and not voting; the source does not separate them.
- Paired senators are not in the lists of three votes (MS2007S2617, MS2009S2482, MS2009S2548); see the log's `note`.
- One floor decision on MS2007S2823 has no linked roll call.
- SLES marks nine bills enacted that died in committee (MS2002H2, MS2005H74, MS2005H93, MS2005S2001, MS2005S2002, MS2005S2067, MS2006H6, MS2009H20, MS2009H51). Each shares its number with a special session bill that became law that year.

## Tracker-only bills (`output_missing/`)

18 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/MS_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=MS/output_missing Rscript MS/code/scrape_bills.R
```

- **Source:** as above.
- **Votes:** None. The 15 bills before 2008 are `none`, as above.
- **Wrong letters in the tracker:** MS2006S501 is SC 501 and MS2008H2691 is SB 2691.
