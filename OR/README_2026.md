# Oregon, 2026 addition

`code/scrape_bills_2026.py` builds the one bill missing from `output/`: SB 78 of the 2007 regular session (`OR2007S78`). The text on file had been SB 78 of 2015; it was replaced with the 2007 enrolled bill on 31 December 2026. Output is in `output_2026/`.

```
python3 OR/code/scrape_bills_2026.py    # from the repo root
```

- **Source and rules:** the OData API, as for 2007-2010 in `README.md` (the script reuses `scrape_bills.py`). Retrieved 31 December 2026.
- **Result:** enacted, chapter 570 of 2007; 3 floor and 2 committee votes, all with members.
- No member sponsors: the bill was filed by the Senate President at the request of the Secretary of State.
