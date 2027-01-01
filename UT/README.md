# UT Election Bill Scraper

`code/scrape_bills_2026.py` scrapes the 1997-2001 Utah election bills our tables lack, and seven 2006 bills whose earlier member lists split "Fisher, J. M." into two people. Output is in `output_2026/`. The earlier scrape (`code/scrape_bills.py`, `output/`) is unchanged.

```
python3 UT/code/scrape_bills_2026.py    # from the repo root
```

- **Sources (le.utah.gov, no key):**
  - Bill status files, `/~<year>/status/<h|s>billsta/<bill>.txt`: title, sponsor, actions, tallies.
  - Daily House and Senate journals, `/~<year>/journal/<h|s><day>.txt`, indexed at `/asp/schedule/journal.asp?Session=<year>GS`: each member's vote. The day number counts calendar days from the start of the 45-day session.
  - 2006: the bill page and the vote file linked from each floor vote.
- **Matching:** a journal roll call is used when the bill, chamber, date and tally agree with the status file. Lists that do not add up to the tally are dropped; 5 of 7,074 journal roll calls fail that test.
- **Coverage:** `member` for every year. Every enacted bill has at least one floor vote.
- **Cache:** `intermediate/`; delete a file to fetch it again. One request every two seconds.

Limits:
- Substitutes have their own UUIDs (`UT1999H129S2`). The plain UUID holds the full history of the bill through its last substitute; the substitute's holds the history up to that version. The same votes therefore appear under each. The log's `note` names the twins.
- Committee votes (2000 on) are tallies only. Earlier files show no committee counts.
- One Senate vote, UT2001H29 on 2001-01-25, has a tally only: the journal lists no roll call that day.
- Votes on motions are kept only when the journal names the bill in the same paragraph.
- Only the lead sponsor is published for 1997-2001.
- A joint resolution sent to the Lieutenant Governor is marked `Enacted (resolution adopted)`.
