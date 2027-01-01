# Output format for the bill scrapers (December 2026 on)

`MN/` is the model. Each state has `<ST>/code/scrape_bills.R` (or `.py`), `<ST>/README.md`, `<ST>/intermediate/` (cached downloads, not committed) and `<ST>/output/`. Older states (AZ, CA, FL, GA, IL, NC, NV, PA, TX, UT, WA, WI) have their own variants; their earlier output is left as it is and new scrapes for them go in `<ST>/output_2026/`.

## Input: `<ST>/output/<ST>_bills_to_process.csv`
Exported from election-roll-call. Columns: `uuid` (the key, never changed), `state`, `year`, `term` (two-year legislature), `bill_num`, `title` (SLES or tracker title), `sponsor` (SLES primary sponsor), `enacted`, `source_row` (`SLES`, `LegiScan`, or `missing` = not in the tables yet), `need` (`all` or `votes`).

## Output, one JSON file per bill (per vote for `votes/`)
Every file starts with `uuid`, `state`, `session`, `state_bill_id`.

- `bill_metadata/<uuid>.json`: plus `title`, `description`, `status`, `state_url`, `votes_covered`.
  - `status` starts with `Enacted` (became law, or a resolution finally adopted by every chamber it needs, or a constitutional amendment sent to voters), `Vetoed` (and not overridden), or is the last action.
  - `votes_covered`: `member` (this source would show the members' votes had there been a roll call), `tally` (would show only counts), `none` (cannot tell from this source whether there was a roll call).
- `bill_history/<uuid>.json`: plus `history`, an array of `{date: "YYYY-MM-DD", action}`; action starts `House: ` or `Senate: ` where known.
- `sponsors/<uuid>.json`: plus `sponsors`, an array of `{sponsor_name, sponsor_type}`, type `sponsor` (primary) or `cosponsor`; a committee is `{..., "sponsor_type": "committee"}`. Empty array when none.
- `votes/<uuid>_<YYYYMMDD>_<n>.json`: plus `chamber` (`H`/`S`, the chamber that VOTED), `date`, `description`, `yeas`, `nays`, `other`, `roll_call`, an array of `{name, response}` with response `Yea`, `Nay`, `NV`, `Absent` or `Excused`. Empty array when there is only a tally.

Names: `LAST`, `LAST, F` or `LAST, FIRST` (surname first; never "FIRST LAST"). Drop titles, party and district; add `"district"` to the roll-call entry if the source gives it.

Votes: recorded votes only (floor and, where the source has them, committee) with a tally. Voice votes, and "passed" without counts, are not votes. Amendment votes count. A vote that covers several bills at once (consent calendars) is written for each bill only if the source lists it on that bill's own history; say so in the README.

`<ST>/output/<ST>_scrape_log.csv`, one row per input bill: `uuid`, `found` (TRUE, FALSE = the source has no such bill, NA = fetch failed), `same_bill` (TRUE/FALSE/NA), `page_title`, `status`, `sponsors`, `actions`, `votes`, `member_votes`, `note`.

Bills that are not found, or `same_bill` is FALSE, get no JSON output.

Check with `Rscript --no-init-file validate_output.R <ST> [output_2026]`.
