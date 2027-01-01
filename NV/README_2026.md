# NV Election Bill Scraper, 2026 additions

`code/scrape_bills_2026.py` adds four missing bills and rebuilds the 169 bills whose member votes were one short. Output is in `output_2026/`. The earlier scrape (`output/`) is unchanged.

```
python3 NV/code/scrape_bills_2026.py    # from the repo root
```

- **Source:** the legislature's archive, `https://archive.leg.state.nv.us/Session/<session>/Reports/`, no key. Bill lists (`HistListBills@DoctypeID=<n>.html`), bill pages (`history@ID=<n>.html`) and one page per floor vote (`BillVote@VoteID=<n>...html`). Retrieved 2026-12-31, one request a second.
- **The fault repaired:** `code/votes.py` skipped the first row of each vote table, so the first member was missing from every vote.
- **Matching:** a rebuilt bill is used only when every date and tally equals the earlier record's.
- **Coverage:** `member` for 1999, 2001, 2003, 2005, 2007 and 2011. All 312 votes have the full chamber, 42 in the Assembly and 21 in the Senate.
- **Cache:** `intermediate/archive/`; delete a file to fetch it again.

Limits:
- Floor votes only. The site has no committee tallies.
- `NV2011ACR8` and `NV2005A191` show no recorded vote. The first was adopted without one; the second died without reaching the floor.
- Joint resolutions sent to the Secretary of State are marked `Enacted`, which means adopted for that session, not ratified.
- The input file's `sponsor` is the word "Bolded" on many bills: the earlier scrape read a page note as a name. The sponsors written here are correct.
- On bills with many sponsors, names printed in bold are `sponsor` and the rest `cosponsor`.
