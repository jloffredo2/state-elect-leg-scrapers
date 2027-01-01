# GA Election Bill Scraper, 2026 additions

`code/scrape_bills_2026.py` adds 119 bills our tables lacked: 98 from 2001-2004 and 21 from 2005-2008. Output is in `output_2026/`. The earlier scrape (`code/scrape_bills.py`, `output/`) is unchanged.

```
python3 GA/code/scrape_bills_2026.py    # from the repo root
```

- **Source:** the General Assembly's public web service, `http://webservices.legis.ga.gov/GGAServices/<Legislation|Votes|Members>/Service.svc`, no key, retrieved 2026-12-31. Act and veto numbers give the final status.
- **Cache:** `intermediate/service/`; delete a file to ask again. One request a second.

| Years | History and sponsors | Votes |
|---|---|---|
| 2001-2004 | yes | `none`: the service lists no votes for these sessions |
| 2005-2008 | yes | floor votes; Senate with members, House mostly tally only |

Limits:
- **House votes, 2005-2008:** the service's member list is one to three Yeas short of its own tally on all 14 House votes here, so they have a tally only. The 56 short votes in `output/` have the same cause and could not be repaired.
- **Senate Bill 84 (2005):** the history shows Senate passage on 2005-03-11, but the service has no vote for it.
- **2001-2004 votes:** the printed House and Senate Journals are the next source. The Digital Library of Georgia asks for a security check, so nothing was fetched from it.
- Floor votes only. The service has no committee tallies.
- `GA2003S206` was vetoed (Veto V21); our record had it as enacted.

## Tracker-only bills (`output_missing/`)

3 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/GA_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=GA/output_missing python3 GA/code/scrape_bills_2026.py
```

- **Source:** as above.
- **Votes:** None on record for these three resolutions.
