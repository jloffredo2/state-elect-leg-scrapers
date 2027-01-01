# IA Election Bill Scraper

`code/scrape_bills.py` scrapes the 150 Iowa election bills of 2001-2008 listed in `output/IA_bills_to_process.csv`.

```
python3 -I IA/code/scrape_bills.py    # from the repo root; needs curl and pdftotext
```

- **Sources, all at www.legis.iowa.gov:** bill histories (`/legislation/billTracking/billHistory?billName=HF165&ga=79`) for title, sponsors, actions and passage tallies; House and Senate Journals (`/docs/publications/HJNL/20080324_HJNL.pdf`) for each member's vote. The 79th General Assembly (2001-2002) has no daily journals online, only year volumes (`YHJL/855148` for 2001, `YHJL/855150` for January-March 2002, `YSJL/855316`, `YSJL/855319`).
- **Coverage:** every bill was found. Roll calls are complete for 2001-2008 (`votes_covered` = `member`), except 2003 HJR3 (`tally`): the Senate Journal of 26 March 2003 is missing from the site, so its 49-0 Senate vote has no names.
- **Checks in the script:** a member list is kept only when its Yea and Nay names equal the printed counts, and every passage tally in a bill's history must match a journal roll call on that day.
- **Cache:** `intermediate/html` and `intermediate/journals`; delete a file to fetch it again.

Notes for users:
- Only record roll calls are votes here. House "non-record roll calls" on amendments print counts without names ("The ayes were 45, nays 50") and are left out, as are voice votes.
- Votes cover passage, amendments, and motions to suspend the rules; the description is the printed question.
- A joint resolution sent to the Secretary of State is `Enacted` here. Iowa constitutional amendments must pass two General Assemblies, so HJR3 (2003), HJR5 (2005-06) and HJR3 (2007) are successive passages, not each sent to voters.
- Bills run across a two-year General Assembly. Five are listed under two UUIDs; both are written, and the log's `note` names the twin.
- Bills often replace a study bill (HSB, SSB) or an earlier bill; the title names it ("Formerly SSB 1119"). Votes are for the listed bill number only.
- **Sponsors of 2001-2002 bills come from the journal's introduction entry, lead sponsor first, not from the bill page.** The legislature's pages for that General Assembly add people who were not House members then (Whitead on HF151; 13 names, from Doderer to Weigel, on HF204; Thomas, Jager and Sunderbruch on HF212; Doderer on HF304; Holveck, a senator, on HF2257), and five Senate pages print `$s.sponsor`. The other 2001-2002 bills have the same sponsors in both, and every sponsor written for 2001-2002 was a member of that chamber that year.
- Sponsors of 2003-2008 bills come from the page, corrected with the bill's own heading: the site prints "Young" for Hogg on HF94, HF248 (2003-04) and HF548 (2005). Initials in the heading are kept ("Taylor, T."). HF402 (2003) keeps Fallon, whom the page lists and the introduced bill does not. SF2279 (2004) has its sponsor only in the heading.
- The log's `note` gives the page's list wherever it differs from the sponsors written.
- SF2296 (2002): our text file is the study bill it replaced (SSB 3037), not the bill that passed the Senate.
- Journals use surnames, with initials only where two members share one ("Olson, D.").

## Tracker-only bills (`output_missing/`)

6 bills that only the tracker lists, of 7 looked for, added 31 December 2026 in the same format. The list is `output_missing/IA_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=IA/output_missing python3 IA/code/scrape_bills.py
```

- **Source:** as above.
- **Votes:** 25, 23 with member lists. IA2003H614 is `tally`, because one Senate journal is not online.
- **Not found:** IA2005HJR51. House joint resolutions of that assembly run 1-12 and 2001-2011.
