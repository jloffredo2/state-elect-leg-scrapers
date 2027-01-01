# NC election bills with votes, 2026 scrape

`code/scrape_bills_2026.py` scrapes the bills in `output_2026/NC_bills_to_process.csv` (1995-2000, and 15 bills of 2004-2010). The earlier scrape in `output/` is unchanged.

```
python3 NC/code/scrape_bills_2026.py    # from the repo root
```

- **Sources (retrieved 2026-12-31, no key needed):**
  - Bill pages: `https://www.ncleg.gov/BillLookUp/{session}/{H|S}{number}` (sponsors, history). From 2001 on they link a list of each member's vote.
  - 1995-2000 votes: the Legislative Library's scanned vote sheets, indexed at `https://sites.ncleg.gov/library/roll-call-votes-by-bill-number-1995-1999/`. The PDFs are `https://webservices.ncleg.gov/ViewDocSiteFile/{n}`. Files used: 56311, 56314, 56315, 56316, 56317, 56318, 56322, 56323, 56324, 56325, 56326, 56330, 56331, 56334, 56335, 56336, 56337, 56338, 56339, 56343, 56344, 56345, 56346, 56347, 56350, 56351, 56352, 56355, 56356, 56357, 56358, 56359, 56360, 56363, 56364, 56365, 56366, 56367.
- **Reading the scans:** `tesseract` reads the pages (200 dpi, `--psm 6`). Most were read on the MIT cluster with the same settings. House names are matched to the members of that session. A seal is printed over the Senate names, so each name is compared with the page image instead. PDFs and images were deleted after reading; the page text is in `intermediate/ocr`.
- **Output:** the four folders in `OUTPUT_FORMAT.md`, and `NC_scrape_log.csv` with one row per bill.

| Session | Bills | Bills with votes | Votes | With member names | Sheets not usable |
|---|---|---|---|---|---|
| 1995-96 | 206 | 65 | 385 | 383 | 30 |
| 1997-98 | 166 | 61 | 266 | 264 | 37 |
| 1999-2000 | 117 | 34 | 156 | 150 | 16 |
| 2004-2010 | 15 | 5 | 14 | 14 | 0 |

Limits:
- `roll_call_source` gives the PDF and page of each scanned vote, or `page` from 2001 on. Sequence numbers in `description` are read by OCR and some have a wrong digit.
- A member list is kept only when it matches the printed counts. Otherwise the vote has counts only, or is left out. The log's `note` says how many sheets of a bill could not be used; `votes_covered` is still `member` for those bills if they have another vote.
- House sheets on which the clerk changed the count of ayes or noes by hand are left out. Misread dates are corrected from the legislative day and the bill's history.
- "Several bills together" is one House roll call on a group of bills. "Roll call (question not readable)" can be an amendment or a motion, so do not read it as passage.
- A bill without a vote sheet is taken to have passed by voice vote or had no floor vote; the library says nothing either way.
