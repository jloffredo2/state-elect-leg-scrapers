# WY Election Bill Scraper

`code/scrape_bills.R` scrapes the 37 Wyoming election bills of 2001-2009 in `output/WY_bills_to_process.csv`.

```
Rscript --no-init-file WY/code/scrape_bills.R    # from the repo root
```

- **Source:** the bill digests at `https://www.wyoleg.gov/<year>/Digest/<HB|SF><4-digit number>.htm` (retrieved December 2026). No key needed; one page a second. Each digest has the sponsors, every action with its date, and every roll call with the members' names.
- **Coverage:** all 37 bills found and matched to our title or text. 120 votes on 29 bills, all with members. The other 8 bills died or were withdrawn before any recorded vote. `votes_covered` is `member` for every year, 2001-2009; every enacted bill shows a third-reading roll call in both chambers.
- **Votes:** third reading, concurrence, introduction votes in budget sessions, votes to suspend the rules, and committee votes (description starts with the committee, such as `H07 Recommended Do Pass`). Passage on second reading and in Committee of the Whole is by voice unless the digest prints a roll call.
- **Cache:** pages are kept in `intermediate/html`; delete a page to fetch it again.

Limits:
- Members are printed by surname, with an initial only when two share it. `Zwonitzer, Dn.` and `Zwonitzer, Dv.` are written as Dan and Dave.
- Conflicts of interest are coded `NV`. `other` is excused + absent + conflicts.
- Sponsors come from both chambers, so a House bill can list senators: link names on the extra field `sponsor_chamber` (`H`/`S`), not on the bill's chamber. The first name is the `sponsor`. Committee bills have one `committee` entry and no members.
- A bill that failed has its last action as `status`, often `Died in Committee` or `Indefinitely Postponed`.
