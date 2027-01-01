# DE Election Bill Records

`code/scrape_bills.py` builds the 2001-2008 Delaware election bills from the official House and Senate Journals.

```
python3 DE/code/scrape_bills.py    # from the repo root; needs pdftotext, pdftoppm, tesseract
```

- **Source:** Journals of the Delaware General Assembly, 141st-144th (2001-2008), University of Delaware Library, https://udspace.udel.edu/communities/0f2c2616-8577-4fe4-8f44-ab2dfd9376fb. Retrieved 2026-12-31. Files and MD5 are below and in `code/journal_files.json`.
- **Member votes:** the journals print one side of each roll call as a count and name everyone else. The unnamed side is the rest of that day's roster (front of each journal, with resignations and special elections), kept only when its length equals the printed count. All 63 votes close.
- **Check on that method:** 200 House roll calls of 2001-02 compared with the legislature's own records: 12 were left as tallies, and in the other 188, 7,702 of 7,703 member votes agree.
- **Coverage:** every recorded vote is in the journals, so `votes_covered` is `member` for all years. Each passage or defeat the journal declares has its roll call.
- **Status** is the journal index's last action. Sponsors come from the sponsor line of our copy of the bill text; each has a `chamber`.
- **Cache:** the journal text is in `intermediate/text` and is enough to rerun. The PDFs were deleted to save space; the script downloads them again if the text is missing.

Limits:
- legis.delaware.gov was not used for any output: it refused requests (403) after about 500. `intermediate/rollcall` holds the 498 records it had served, used only for the check above.
- Substitutes (HS 1 for HB 19, SS 1 for SB 72, SS 1-2 for SB 43) are kept under the bill's number. HB 19 and SB 72 (2003) became law as substitutes, though our list has them as not enacted.
- HB 24, HB 172, HB 217 and SB 148 of 2001-02 are listed under two UUIDs; both have the same records.
- Consent agenda votes are included when the journal names the bill among those passed.
- Committee votes appear only as report counts in the history. Amendments adopted by voice have no vote.
- Senate Journal 2003 part 1 is a scan, read by OCR. A few action labels keep small OCR errors.

Journal files (`https://udspace.udel.edu/server/api/core/bitstreams/<id>/content`):

| File | id | MD5 |
|---|---|---|
| Delaware House Journal 2001Part1.pdf | 45752e20-a440-4437-8961-078eba6b3b7b | dd756a8069fc6f33704fd2a6976276d3 |
| Delaware House Journal 2001Part2.pdf | c18d0c18-5d9a-4e8c-9803-4e41bfdf9d94 | 978076a7868ff9139733d26413f30112 |
| Delaware House Journal 2001Part3.pdf | aaa78a8c-b98d-4f19-b52d-a9ceef9860b5 | 30097b733a3b8a4b48a5ded39ce961a2 |
| Delaware House Journal 2001Part4.pdf | c046e68f-019c-465c-802b-7f0bdbbf19c4 | b12563dfb69ff3c49a6814d3efed2f30 |
| Delaware Senate Journal 2001Part1.pdf | 096a2ebb-c76f-401e-9801-b4b212b75858 | 7c1bebb1372cfd786e944737c900d90c |
| Delaware Senate Journal 2001Part2.pdf | e8a71770-7014-4cc8-a787-afa61ced0b5b | fceb9ec370408d98ddf9170175c7904f |
| Delaware Senate Journal 2001Part3.pdf | 923e9186-ac52-41b7-af8c-8674c8d3bc94 | 20f2c5cf99d9a1730f8dfa519bee8ea4 |
| Delaware Senate Journal 2001Part4.pdf | 55c1018c-b74d-4da0-9711-fb71b8776574 | 5a78ae841919822e966d3eb0a7982c4f |
| Delaware House Journal 2003Part1.pdf | 7e90f496-fd55-48e8-8828-98858f327600 | 4507aa16f1a14ba1131628527b423780 |
| Delaware House Journal 2003Part2.pdf | 9c3c946a-104a-4a73-b05d-8e3c93ce7803 | 04e889a033c2d46c0cda4826d7674198 |
| Delaware House Journal 2003Part3.pdf | cff47482-b0b7-49db-a51e-14b82d539728 | 76eeb6a2502dd02a4ce42fab1d45272e |
| Delaware House Journal 2003Part4.pdf | 1ab816d7-8e85-4ec5-98fe-26d0c7103ecb | fd88140a3e12683f2fd3597c818bdc7b |
| Delaware Senate Journal 2003Part1_Redacted.pdf | 95577e7a-9099-48c7-84db-923710d7dbda | 89d4e31362e512b5fea8a37465e304f2 |
| Delaware Senate Journal 2003Part2.pdf | 605868ad-e640-4413-b556-c8b9db411019 | e70b05320347b990eedcb26a68eb25aa |
| Delaware Senate Journal 2003Part3.pdf | eadc1dc6-74a1-4084-a222-ead349557f36 | 9b6e10450c1f4793dab2e6f2ebe16cef |
| Delaware Senate Journal 2003Part4.pdf | f7e2aa92-dadb-4b7f-bb65-e91182e88bf2 | 02f82c63f24e1038df89db8292c06e88 |
| Delaware House Journal 2005.pdf | 7487bdc5-ec1f-4a7b-b9f5-83814168975c | 1d464e5b3e7cdd3c53808d4ec74bd838 |
| Delaware Senate Journal 2005Part1.pdf | 868fae97-b4c4-45b9-99ec-f7cf380c69c5 | 3ea327e2c855e18d6f6d707977a8bfa3 |
| Delaware Senate Journal 2005Part2.pdf | 001a8bd1-6247-49ef-9252-520afcf63a52 | 216a9ba066e62282a998c81304f848eb |
| Delaware Senate Journal 2005Part3.pdf | 1570ac00-8519-4627-8c84-28bf5acef82b | 11e34ed60e569f0fa6fef4af817d7b41 |
| Delaware Senate Journal 2005Part4.pdf | 04052a5a-0007-467d-b79d-68649a912ee5 | ea312d60d6010e5abfd2277cff86d400 |
| Delaware House Journal 2007.pdf | 631324d5-d0ca-4ff2-8df3-2ceb80b4a3ba | c88c7641b8fc876633fbd97d923bb5f5 |
| Delaware Senate Journal 2007_Redacted.pdf | 12ecf009-cf6e-4785-904d-f1187750010a | d7271facf1a9bae0611b9497057205d4 |
