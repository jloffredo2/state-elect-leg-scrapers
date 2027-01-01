# Tracker-only bills without a new record

The bills that were found are in each state's `output_missing/` folder. These lists cover the rest (31 December 2026):

- `missing_held.csv`: 52 bills we already hold, or write, under another UUID (`held_as`), with the evidence.
- `missing_notlisted.csv`: 15 bills left out because they are not about elections, with title and reason.
- `missing_notfound.csv`: 39 bills not found or not fetched, with the reason. 19 are Florida bills of 2001-2002 that flsenate.gov refused (429).
