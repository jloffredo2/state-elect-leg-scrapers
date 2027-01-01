# West Virginia, 2026 additions

`code/scrape_bills_2026.R` builds four special-session bills missing from `output/`. Output is in `output_2026/`.

```
Rscript --no-init-file WV/code/scrape_bills_2026.R    # from the repo root; needs pdftotext
```

- **Source and rules:** as in `README.md` (the script runs `scrape_bills.R` with its own output folder and session list). Retrieved 31 December 2026.

| UUID | Bill | Votes, all with members |
|---|---|---|
| WV2005S4003 | SB 4003, 2005 4th special session | 0, died in committee |
| WV2010H201 | HB 201, 2010 2nd special session, enacted | 11 |
| WV2010S2001 | SB 2001, 2010 2nd special session | 3 |
| WV2010S2011 | SB 2011, 2010 2nd special session | 0, died in committee |

- One procedural vote is not included: the Senate's suspension of the three-day rule on HB 201 (17 July 2010, Roll No. 7).
- The `sponsor` column of the input list for the three 2010 bills was filled from the sponsor line of our text.
