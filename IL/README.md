
## 2001-2002 (92nd General Assembly)

`code/journals_2001_2002.py` builds the 65 election bills of 2001-2002 from the official final Digest. Output is in `output_2026/`.

```
python3 IL/code/journals_2001_2002.py    # from the repo root; needs pdftotext
```

- **Source:** Legislative Synopsis and Digest of the 92nd General Assembly, Final Issue No. 15 (actions through 2003-03-11), Legislative Reference Bureau, https://lrb.ilga.gov/ftp/Digest/92ndFinalDigest.pdf. Retrieved 2026-12-31. The PDF was deleted to save space; its text is in `intermediate/journals_2001_2002` and is enough to rerun.
- **Votes are counts only.** The Digest prints yeas, nays and present for each recorded floor and committee vote, but no names, so `votes_covered` is `tally` and every `roll_call` is empty. `other` is the number voting present.
- **No member votes:** the names are in the daily journals, which lrb.ilga.gov and lig.ilga.gov no longer serve (404 on every path tried, though search engines still list them). www.ilga.gov was not used.
- **Same-bill check:** number, primary sponsor, and the synopsis wording or cited sections against our copy of the text. IL2002H5646 was confirmed by title and sponsor: our text is its House-engrossed shell.
- **Sponsors** each have a `chamber`; those from the second chamber are `cosponsor`.
- **Committee votes** have a description starting `House ... Committee:` or `Senate ... Committee:`; all others are floor votes.
- HB 5647's Senate passage of 2002-05-31 (58-0-0) is printed twice in the Digest and kept once.
- The script writes only 2001-2002 files and log rows, and keeps the log's other rows.

## 2003-2018 additions

`code/scrape_bills_2026.py` adds 18 of the 19 later bills our tables lacked, from the final Digests of the 94th, 95th, 99th and 100th General Assemblies, and replaces five records that described another bill (see below). It keeps the 2001-2002 files and log rows.

```
python3 IL/code/scrape_bills_2026.py    # from the repo root; needs pdftotext
```

- **Source:** `https://lrb.ilga.gov/ftp/Digest/<93rd|94th|95th|97th|99th|100th>FinalDigest.pdf` (14,871,320; 13,388,820; 15,463,199; 14,262,603; 22,247,334; 25,092,696 bytes), retrieved 2026-12-31. The PDFs were deleted. The entries used are in `intermediate/digest/`, which is enough to rerun.
- **Votes are counts only** (`votes_covered` is `tally`), as in 2001-2002. `other` is the number voting present.
- **Two UUIDs, one bill:** IL2007HJRCA13 and IL2008HJRCA13; IL2015SCA9 and IL2016SCA9; IL2017SCA8 and IL2018SCA8. Both are written and the log's `note` names the twin.
- **Replaced records:** `output/` holds the bill of the same number from the next General Assembly under IL2004H1, IL2004H28, IL2004H29 (all 93rd), IL2008H22 (95th) and IL2012H27 (97th). Number, author and subject were matched to SLES and to our stored text. None of the five got a roll call.
- **Missing:** IL2026H5840, introduced 2026-11-18. The 104th General Assembly has no final Digest yet.

## Tracker-only bills (`output_missing/`)

1 bill that only the tracker lists, of 2 looked for, added 31 December 2026 in the same format. The list is `output_missing/IL_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=IL/output_missing python3 IL/code/scrape_bills_2026.py
```

- **Source:** the final Digest of the 96th General Assembly, as for the other years.
- **Votes:** None on record.
- **Not found:** IL2026H5840 (see Missing, above).
