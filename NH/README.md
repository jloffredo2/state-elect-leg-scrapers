# NH Election Bill Scraper

`code/scrape_bills.py` builds the 2001-2024 New Hampshire election bills in `output/NH_bills_to_process.csv`.

```
pip install pymssql certifi
python3 NH/code/scrape_bills.py    # from the repo root
```

- **Source:** the General Court's public SQL database (bills, docket, sponsors, roll calls by member, 1989 on; roll calls from 1999), retrieved 31 December 2026. The server and read-only login are published in the [data guide](https://gc.nh.gov/downloads/ODBC%20and%20Data%20Table%20Structure.pdf); set `NH_SQL_USER` and `NH_SQL_PASSWORD` from it. Only needed to download again: the query results are saved in `intermediate`.
- **Names:** from the members page (`gc.nh.gov/bill_Status/byAnyMember.aspx`), then the `Legislators` table. About 50 older House members have neither; they are named from the site's roll-call pages or the sponsor lines printed on their bills (surname only). gc.nh.gov asks for 11 seconds between pages.
- **Coverage:** every roll call in both chambers, all years (`votes_covered` = `member`). All roll calls in our bills' dockets are in the database.
- **Output:** the folders in `OUTPUT_FORMAT.md` and `output/NH_scrape_log.csv`.

Limits:
- Most bills pass or die on a voice vote or consent calendar, so many enacted bills have no roll call.
- House division votes are counted but not recorded by name. They come from the docket, as a tally with an empty `roll_call` and "(division vote)" in `description`.
- Committee report votes ("vote 16-0") stay in the history only: the docket gives the report's date, not the vote's.
- Not voting, conflict of interest and presiding are all `NV`.
- Sponsors can come from either chamber; each has a `chamber` field. Withdrawn sponsors are left out.
- Bills carried into a second year have one record, with votes and history from both years. The docket for NH2006H391 prints 206-138 for a vote the database has as 206-137.

## Tracker-only bills (`output_missing/`)

8 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/NH_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=NH/output_missing python3 NH/code/scrape_bills.py
```

- **Source:** as above.
- **Votes:** 7, 4 with member lists.
- **NH2005H347** (citizenship on driver licences, House Election Law Committee) is a borderline topic.
