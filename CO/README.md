# Colorado

`code/scrape_bills.R` builds records for the 77 bills in `output/CO_bills_to_process.csv` (2001-2009), in the format of
`OUTPUT_FORMAT.md`. The Legislature's own pages for these years answer with a bot check, so the sources are:

- History and votes: Colorado House and Senate Journals (scans), University of Colorado Law School, Wise Law Library,
  `scholar.law.colorado.edu/colorado-house-and-senate-journals`, items 169, 167, 160, 157, 159, 542, 543, 180, 181 (House
  2001-2009) and 161, 162, 546, 163, 156, 540, 192, 179, 178 (Senate 2001-2009), downloaded in a browser 2026-12-31. Text in
  `intermediate/journals/`; the PDFs are not kept, only the page images that were read again.
- Outcome and date: *Digest of Bills Enacted by the General Assembly*, State Library, retrieved December 2026:
  `https://spl.cde.state.co.us/artemis/gaserials/ga61509internet/ga61509<year>internet.pdf`. Cached in `intermediate/`.
- Sponsors by chamber: the saved bill texts named in `text_file`.
- `output/CO_members.csv`: members by chamber and year, taken from election-roll-call's `all_legislators.rds`. Seat changes
  during a term are corrected in the script from the journals.

A member list is kept only if it equals the printed count and every name sat in that chamber that year. Where the library's
text fails this, the page image is read again with tesseract (R packages `tesseract`, `png`); the text read is kept in
`intermediate/journal_pages/`. `intermediate/vote_pages.csv` gives the PDF page of every vote and how it was read.

Coverage: all 77 bills, 273 votes, 269 with members. Committee of the Whole votes count for each bill named in them.

Limits:

- Regular sessions only. Second reading is by voice; the journals print no committee counts.
- The 2002 House Journal lacks pages 1572-1811 (April 25-May 3), so CO2002H1307 has no concurrence or repassage vote and is
  marked `votes_covered` `none`.
- Four votes have only a count, because their grids cannot be read in full (`tally only` in `vote_pages.csv`).
- A failed bill's end is given only when the journal states it; otherwise the status is `Did not become law`.
- CO2001H1135, H1309, S178, S51, S74, CO2002H1243, CO2002S93, CO2005S79 and CO2008S189 have no sponsor list in our text;
  their sponsor is the one in our own record. Link sponsors with `sponsor_chamber`, not the bill's chamber.

## Tracker-only bills (`output_missing/`)

4 bills that only the tracker lists, added 31 December 2026 in the same format.

- **Source:** the House and Senate Journals in `intermediate/journals`, read by hand.
- **Votes:** 3, 3 with member lists. SJR04-010 (Senate 35-0, House 59-6) and HR08-1006 (House 39-26). HCR06-1009 died in committee and HCR08-1001 was lost on second reading without a count.
- **Rebuild:** `BILL_FOLDER=CO/output_missing Rscript --no-init-file CO/code/scrape_bills.R`.
