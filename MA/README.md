# MA Election Bill Scraper

`code/scrape_bills.R` scrapes the four Massachusetts bills of the 186th General Court (2009-2010) that had no full record.

```
Rscript --no-init-file MA/code/scrape_bills.R    # from the repo root; needs pdftotext
```

- **Sources:** the Legislature's public API at malegislature.gov/api (bill, text, sponsors, history, session laws) and the House and Senate journals (PDF, malegislature.gov/Journal). No key needed; one request a second.
- **Same bill:** the API's text must match our copy.
- **Output:** the format in `OUTPUT_FORMAT.md`; `output/MA_scrape_log.csv` has one row per bill.
- **Cache:** downloads are kept in `intermediate/`.

Results and limits:
- None of the four had a roll call. Three never reached a floor. H632 became law (chapter 108 of 2010; our record said it did not), and the journals of its five floor days show no yeas and nays.
- The API's roll calls for 2009-2010 are incomplete (28 Senate votes, no House votes), so "no roll call" rests on the journals, not the API.
- The script stops if a journal shows a roll call on one of these bills; it does not parse member lists.
