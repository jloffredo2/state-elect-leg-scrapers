# CA Election Bill Scraper, 2026 additions

`code/scrape_bills_2026.py` fills 28 California bills that lacked member votes or any record, and rebuilds 166 bills whose earlier member lists did not add up to the printed tally (mostly 2010-2014, where members who did not vote had been recorded as Nay). It also replaces 26 constitutional amendments that the earlier scrape had read as the ordinary bill of the same number; 9 of these are among the bills above, so there were 211 of these. Another 539 bills were rescraped because their histories in `output/` carry wrong dates (see below), which makes 750. Output is in `output_2026/`. The earlier scrape (`output/`) is unchanged.

```
python3 CA/code/scrape_bills_2026.py            # from the repo root
python3 CA/code/scrape_bills_2026.py CA2009ACA2 # only the UUIDs named
```

- **Sources (no key):**
  - 1999 on: the legislature's bulk data, `https://downloads.leginfo.legislature.ca.gov/pubinfo_<year>.zip`, retrieved 2026-12-31. The script reads nine tables out of each zip by byte range.
  - 1995-1998, and gaps in the bulk files of 1999-2008 (last actions, some committee votes, some member lists): bill history and vote pages on `https://leginfo.ca.gov`.
- **Zip sizes in bytes:** 1995 86,492,314; 1997 91,281,389; 1999 231,635,587; 2001 224,115,454; 2003 203,112,573; 2005 222,372,590; 2007 356,027,364; 2009 355,550,504; 2011 511,365,005; 2013 514,835,580; 2017 1,222,693,499; 2019 817,820,837; 2025 1,292,419,663.
- **Cache:** the unpacked tables (975 MB in `intermediate/bulk/`) were deleted after the checks. A rerun fetches them again in a few minutes. The older site's pages are kept in `intermediate/legacy/`.
- **Coverage:** `member` for every year. Floor and committee votes are both included.
- **Checks:** every vote of eight bills compared with the older site, name by name; no differences apart from accents.

Limits:
- Eight votes from May 1995 have a tally only. The site prints "Vacancy" in place of one Yea voter who later left the Assembly: AB 830, 1140, 1701, 1702, 1703, 1705, 1708 and 1936.
- 1995-1998 votes give surnames only ("Valerie Brown" where two members share one).
- HR 12 (2017-2018) is listed under two UUIDs, `CA2017HR12` and `CA2018HR12`; both hold the same record.
- Two procedural votes on `CA2009SCA4` (2009-02-19, 27-9 and 66-2) and one on ACA 9 of 2013 (2013-05-31, 26-48) appear in the history only.
- Two votes on a bill with the same tally on one day are told apart by the time in `description`.

Constitutional amendments (26 UUIDs, `CONFIRMED` in the script):
- The records in `output/` under these UUIDs describe another bill (`CA2009ACA2` holds AB 2, for example) and should not be used. The script takes type and number from the UUID.
- Number, session, subject and author were read on leginfo.ca.gov. An amendment listed in both years of a session has the same record twice, with the other UUID in `note` in the log.
- ACA 6 of 2009-10 has the topic "Tax expenditures", but its amended text also sets up a single primary ballot.
- SB 329 (1999-2000) has one tally-only vote, its conference committee (2000-08-25, 5-1).

Wrong dates in the histories of `output/` (539 bills, sessions 1995-96 to 2013-14):
- **Cause:** the earlier scrape read two things on leginfo.ca.gov wrongly. Actions of a session's first year, or of the December before it, got a later year. And "Sept. N" became the 19th or 20th of month N (Sept. 12 became December 20).
- **Check:** every history in `output/` was compared with the official one, action by action. 505 bills had at least one date in the wrong year, 31 only the September fault or a similar error, and 3 no wrong date (rescraped while a vote date was checked).
- **Rule:** all dates are the official ones; none was shifted by arithmetic. December and second-year introductions stand where the official record has them.
- **Not replaced:** 341 other bills in `output/` agree with the official dates wherever the wording of an action matches. `CA1997GRP1`, a governor's reorganization plan, was not checked.
- **Votes:** the vote dates in `output/` were right. All 2,031 votes of the 539 bills are in the new records. Three Assembly votes (SB 329, SB 762 and SB 1979 of 1999-2000) now carry 2000-08-31, as in the official history, not 2000-09-01.
- **Cross-check:** for 1999-2008 the new records were compared with leginfo.ca.gov: 951 votes, none missing, and 3,969 actions, all with the same date apart from one wording that the bill repeats.
- 23 of these bills were rewritten under the same number, often on another subject (AB 487 of 2003 began as voter registration and ended as rental vehicle fees). The title is the final one; `text_file` in the input list is our latest version, which was used to confirm the match.

## Tracker-only bills (`output_missing/`)

One bill that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/CA_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=CA/output_missing python3 CA/code/scrape_bills_2026.py
```

- **Source:** the 2005-06 bill page and history on leginfo.ca.gov, read by hand; the bill is not in the bulk data. It is stored in `BY_HAND` in the script.
- **Votes:** None: the bill died at the desk.
- **CA2005AX18** is ABX1 8 (Umberg), written without the 1 and the space. There is no ABX1 18, and ABX2 18 (2006) is another bill.
