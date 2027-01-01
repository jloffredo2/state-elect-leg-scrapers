# NY Election Bill Scraper

`code/scrape_bills.R` builds records for 785 New York election bills (2001-2002 through 2009-2010 legislatures, plus one from 2026).

```
Rscript --no-init-file NY/code/scrape_bills.R    # from the repo root
```

- **Assembly site (all years):** bill pages at https://nyassembly.gov/leg/ give sponsors, both chambers' history and Assembly roll calls. One page a second.
- **Senate Open Legislation API (2009 on):** https://legislation.nysenate.gov/api/3/ gives titles, each bill's own history, and Senate floor and committee roll calls. It has no bills before 2009. Its floor transcripts go back further, and the 2001-2008 Senate counts are read from them (40 sittings): a count is used only when "the bill is passed" follows it, for the bill last read by print number, with the calendar number in our history. It needs a free key in `~/.Renviron` as `NYAPI`; without it only cached records are used. The key is never written to a file.
- **Retrieved:** 31 December 2026 and after. Pages and API records are cached in `intermediate`; delete one to fetch it again.
- **Same-bill check:** the sponsor must be in our text or record, with the introduction date or the print number and session. Committee-sponsored bills need number, session and date. All 785 passed.
- **Roll calls:** member lists must equal the printed Assembly tally. API votes have no printed tally (counts are summed from members), so the bill's Senate history must show an action that day.

Limits:
- **Senate votes before 2009 are counts only (58 bills).** They are the counts announced on the floor, and those bills are `votes_covered` `tally` even where the Assembly vote has members. `roll_call` is empty, since yes votes and absences are not named; `other` is 0 (unknown). Where the transcript names the no votes, they are in the description and in an extra field, `named_nays`.
- Senators may change to no by consent after the count is announced. The last announced count is used, and the log's `note` marks the three bills where a senator asked to change afterwards.
- `votes_covered` refers to floor passage votes. Lost Senate motions to amend have no count here (five bills, in the `note`). Assembly committee votes are never shown, and Senate committee votes only from 2010.
- A page continues with the other bill's history after "substituted by". The script keeps only our bill's own actions, so a substituted bill is not `Enacted`.
- 2009 S4960 became law (Chapter 97 of 2010); its companion A7347, which our record marks enacted, was substituted by it.
- "Mr. Speaker" is written as SILVER (HEASTIE from 2015). Excused codes `ER` and `EL` are `Excused`; "aye without recommendation" in committee is `Yea`.
- Cosponsors are the bill's combined cosponsors and multi-sponsors.

## Tracker-only bills (`output_missing/`)

4 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/NY_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=NY/output_missing Rscript NY/code/scrape_bills.R
```

- **Source:** as above.
- **Votes:** 1, 0 with member lists. NY2008S6337 is `tally`.
- The installed httr2 rejected the old way of building API addresses, so the script now joins the path first.
