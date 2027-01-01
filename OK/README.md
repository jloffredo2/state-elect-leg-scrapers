# OK Election Bill Scraper

Builds records for the 199 Oklahoma election bills in `output/OK_bills_to_process.csv` (2001-2010, plus SJR13 of 2011).

```
python3 OK/code/get_senate_journals.py   # only if intermediate/senate_journals is empty; about 45 minutes
python3 OK/code/scrape_bills.py          # from the repo root; needs pdftotext (poppler)
```

- **House:** the older House site, `https://former.okhouse.gov/`, retrieved 31 December 2026. Votes: `Legislation/ShowVotes.aspx` and one text file per vote, e.g. `49LEG/okh01377.txt`. History and status: daily House Journals and the yearly numerical index (`Publications/HouseJournals.aspx`). Dates are those printed in the journal; the site's calendar is a day off for some days.
- **Senate:** daily Senate Journals, `https://oksenate.gov/sites/default/files/journals/sjYYYYMMDD.pdf`, 2003-2010, retrieved 31 December 2026 (direct PDFs only, one every 3 seconds or more; the site's other pages answer with a browser challenge). Only the text is kept, in `intermediate/senate_journals`. The printed legislative day numbers run without a gap to "sine die" in all eight regular sessions, so no day is missing. `no_journal.txt` lists the 29 days asked for on which no journal exists. 2001 and 2002 are not there under this name (three days tried).
- **Sponsors:** the author line of our own bill text, plus authors the journals add. Each has a `chamber`, because House and Senate authors share one list.
- **Same-bill check:** bill number, legislature, author and title must all agree. All 184 bills found passed.

Coverage: 184 bills found, 132 votes on 44 bills, all with members.
- House: 87 votes on 35 bills; 85 agree with the roll call printed in the House Journal, and the other two (HB1291 on 22 May 2001, HB1378 on 19 May 2005) fell on days whose journal the site does not link.
- Senate: 45 votes on 24 bills. A list is kept only if each group's names equal its printed count.
- `votes_covered` is `member` for every bill of 2003-2010: all floor votes of both chambers are in hand, and a bill without votes had none. For 2001-2002 it is `member` only for House bills that never left the House, and `none` for the other 14, whose Senate votes are missing. The validator's "votes on a bill marked votes_covered none" is this.
- Not found (15): 10 Senate bills of 2001 and 4 of 2002, which never reached the House, and SJR13 of 2011.

Limits:
- Committee votes are not written as votes, because the journal prints names without a tally. From 2007 or so the names are in the history's committee report entry.
- On two votes (SB1150 on 6 May 2008, HB2663 on 25 May 2004) the Chair then showed a senator first listed as excused as voting Nay. The tally and list follow the journal's restated result, and the description keeps the note.
- "Passed the Senate" entries are dated by the message to the House, or by the date printed on our enrolled or engrossed text.
- The House vote files name the Speaker only as "Mr. Speaker"; the script fills in the name (Adair, Hiett, Cargill, Benge, Steele). "Constitutional privilege" is `NV`.
- Some history entries of the House Journal have no date, because the journal day is missing or the bill is not near the page the index gives.

## Tracker-only bills (`output_missing/`)

5 bills that only the tracker lists, of 7 looked for, added 31 December 2026 in the same format. The list is `output_missing/OK_bills_to_process.csv`; run from the repo root:

```
BILL_FOLDER=OK/output_missing python3 OK/code/scrape_bills.py
```

- **Source:** as above.
- **Votes:** 1, 1 with member lists. OK2001H1784 is `none`: the Senate journals of 2001 are not in hand.
- **Not found:** OK2001SJRR2 and OK2012SJR13. Neither is in the House Journal index, and the Senate journals of those years are not in hand.
- **OK2001H1784** fills a vacancy in the office of Lieutenant Governor, a borderline topic.
