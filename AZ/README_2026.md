# AZ Election Bill Scraper, 2026 additions

`code/scrape_bills_2026.py` adds `AZ2004H2110`, the one Arizona bill our tables lacked. Output is in `output_2026/`. The earlier scrape (`code/scrape_bills.py`, `output/`) is unchanged.

```
python3 AZ/code/scrape_bills_2026.py    # from the repo root
```

- **Source:** the legislature's public API, `https://apps.azleg.gov/api/` (`Bill`, `BillSponsor`, `BillStatusOverview`), no key, retrieved 2026-12-31.
- **Result:** the bill was filed 2004-01-12 and held before first reading, so it has one action and no vote. `scrape_bills.py` fails on a bill with no actions, which is why it was missing.

## Tracker-only bills (`output_missing/`)

4 bills that only the tracker lists, added 31 December 2026 in the same format. The list is `output_missing/AZ_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=AZ/output_missing python3 AZ/code/scrape_bills_2026.py
```

- **Source:** as above.
- **Votes:** None of the four resolutions had any action after filing.
