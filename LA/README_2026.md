# LA special-session repair

`code/scrape_bills_2026.py` writes `output_2026/`, which replaces the same bills in `output/`.

- **LA2002H83:** the tracker's bill is HB 83 of the 2002 First Extraordinary Session (Act 130, Bruneau, "Election Code: makes various changes"). `output/` holds HB 83 of the regular session (LeBlanc), a different bill.
- **Sources:** the same as `scrape_bills.py` (legis.la.gov bill page `s=021ES`, House and Senate Journals), retrieved 31 December 2026. The script reuses that parser.
- **Votes:** House passage 101-0, Senate passage 34-0 and House concurrence 102-0 with every member; House committee 13-0 as a tally.
- **Stored text:** the files in election_bill_text are also the regular-session bill. The right ones are on legis.la.gov, `ViewDocument.aspx?d=` 210340 (original), 210341 (engrossed), 210342 (enrolled) and 818059 (Act 130).
