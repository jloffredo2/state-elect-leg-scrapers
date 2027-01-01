##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build records for the WI bills with no vote file in WI/output
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Source: docs.legis.wisconsin.gov bill histories, and the daily journal page linked from each floor vote, which
# lists members by name. Pages are cached in WI/intermediate.
# Usage (from the repo root): python3 WI/code/scrape_bills_2026.py

import csv
import html
import json
import os
import re
import time
from pathlib import Path

import requests

SITE = "https://docs.legis.wisconsin.gov"
CACHE = Path("WI/intermediate")
# BILL_FOLDER=WI/output_missing runs the bill list in that folder and writes there
OUT = Path(os.environ.get("BILL_FOLDER", "WI/output_2026"))
OLD = Path("WI/output")
ROLL = re.compile(r"Ayes - (.*?) ?- (\d+)\. Noes - (?:None|(.*?) ?- (\d+))\. (.*?)(?=Ayes - |$)")


def fetch(link, name):
    file = CACHE / f"{name}.html"
    if not file.exists():
        file.parent.mkdir(parents=True, exist_ok=True)
        for attempt in range(3):
            time.sleep(1 + 10 * attempt)
            try:
                reply = requests.get(link, headers={"User-Agent": "Mozilla/5.0"}, timeout=60)
            except requests.RequestException:
                continue
            if reply.status_code in (403, 429):
                raise SystemExit(f"{link} refused with HTTP {reply.status_code}")
            if reply.status_code == 200:
                file.write_bytes(reply.content)
                break
        else:
            raise RuntimeError(f"no answer: {link}")
    return file.read_text(encoding="utf-8", errors="replace")


def plain(text):
    return " ".join(html.unescape(re.sub(r"<[^>]+>", " ", text)).split())


def names(text):
    """"Representatives Albers, J. Lehman and Speaker Gard" -> ["Albers", "Lehman, J", "Gard"]"""
    if text.strip() == "None":
        return []
    people = re.split(r", (?:and )?| and ", re.sub(r"^(Representatives?|Senators?) ", "", text.strip()))
    people = [re.sub(r"^(?:Mr\. |Madam )?(?:Speaker|President) ", "", p).strip(" .") for p in people]
    return [re.sub(r"^((?:[A-Z]\. ?)+)(.+)$", lambda m: f"{m[2]}, {m[1].strip(' .')}", p) for p in people]


def journal_rolls(link, bill):
    """Roll calls on a journal page whose lead-in names the bill: {(yeas, nays): [members, ...]} in page order."""
    text = re.sub(r"\s+([.,;])", r"\1", plain(fetch(link, "journal_" + "_".join(link.split("/")[-2:]))))
    found, start = {}, 0
    for m in ROLL.finditer(text):
        kind = "Joint Resolution" if "J" in bill[0] else "Bill"
        named = re.findall(rf"(?:Assembly|Senate) (?:Bill|Joint Resolution) \d+", text[start:m.start()][-3000:])
        start = m.start(5)
        if not named or named[-1] != f"{'Assembly' if bill[0][0] == 'A' else 'Senate'} {kind} {bill[1]}":
            continue
        yeas, nays = int(m.group(2)), int(m.group(4) or 0)
        members = [(n, "Yea") for n in names(m.group(1))] + [(n, "Nay") for n in names(m.group(3) or "None")]
        if (sum(r == "Yea" for _, r in members), sum(r == "Nay" for _, r in members)) != (yeas, nays):
            continue
        for others in re.findall(r"(?:Paired for|Paired against|Absent or not voting|Absent with leave|Absent|Not voting) - ((?:Representative|Senator)s? .*?) ?- \d+\.", m.group(5)[:1500]):
            members += [(n, "NV") for n in names(others)]
        if len({n for n, _ in members}) == len(members):
            found.setdefault((yeas, nays), []).append([{"name": n, "response": r} for n, r in members])
    return found


def sponsor_rows(entry, chamber):
    entry = re.sub(r",? by request of .*", "", re.sub(r"^Introduced by ", "", entry)).strip(" .")
    if re.match(r"(?:the )?(?:joint )?(?:committee|legislative council|law revision)", entry, re.I):
        return [{"sponsor_name": entry, "sponsor_type": "committee", "chamber": chamber}]
    rows = []
    for part in re.split(r"[;,] ?(?:co-?sponsored) by ", entry, flags=re.I):
        side = "H" if part.startswith("Rep") else "S" if part.startswith("Sen") else chamber
        rows += [{"sponsor_name": n, "sponsor_type": "cosponsor" if rows or i else "sponsor", "chamber": side} for i, n in enumerate(names(part))]
    return rows


def final_status(actions):
    said = " | ".join(a for _, _, a, _ in actions)
    act = re.search(r"\d{4} Wisconsin Act \d+", said)
    if act:
        return f"Enacted - {act.group(0)}"
    if re.search(r"\bvetoed\b", said, re.I):
        return "Vetoed"
    enrolled = re.search(r"Enrolled Joint Resolution \d+|Deposited in the office of the Secretary of State", said)
    return f"Enacted (resolution adopted) - {enrolled.group(0)}" if enrolled else actions[-1][2]


def write(folder, name, content):
    (OUT / folder / f"{name}.json").write_text(json.dumps(content, indent=2, ensure_ascii=False), encoding="utf-8")


def scrape_bill(row):
    uuid, year = row["uuid"], int(row["term"][:4])
    house, kind, number = re.match(r"([AS])(B|JR|R)?0*(\d+)$", row["bill_num"].replace(" ", "")).groups()
    label = (house + (kind or "B"), int(number))
    url = f"{SITE}/{year}/proposals/{label[0].lower()}{label[1]}"
    page = fetch(url, f"{uuid}")
    log = {"uuid": uuid, "found": "FALSE"}
    if "<h2>History</h2>" not in page:
        return log | {"note": f"no history at {url}"}
    title = re.sub(r"^Relating to:\s*", "", plain(re.search(r'name="Description" content="([^"]*)"', page).group(1)), flags=re.I)
    actions = []
    for part in re.findall(r'<tr class="historyRow">(.*?)</tr>', page[page.index("<h2>History</h2>"):], re.S):
        when = re.search(r"(\d+)/(\d+)/(\d{4})", part)
        entry = re.sub(r"\s+([.,;])", r"\1", plain(re.search(r'<td class="entry">(.*?)</td>', part, re.S).group(1)))
        link = re.search(r'href="([^"]*/journals/[^"]*)"', part)
        actions.append((f"{when[3]}-{int(when[1]):02d}-{int(when[2]):02d}", "H" if "Asm." in part else "S", entry, link and link.group(1)))
    introduced = next((a for _, _, a, _ in actions if a.startswith("Introduced by")), "")
    sponsors = sponsor_rows(introduced, "H" if house == "A" else "S")
    surname, text = (row["sponsor"] or "").split(",")[0].lower(), (row["title"] + " " + (row["text_start"] or "")).lower()
    stems = lambda x: {w[:6] for w in re.findall(r"[a-z]{5,}", x.lower())}
    alike = len(stems(title) & stems(text)) / max(1, len(stems(title)))
    lead = sponsors[0]["sponsor_name"].split(",")[0].lower() if sponsors else ""
    if not (alike >= 0.5 or surname and surname == lead or lead and lead in text[:900]):
        return log | {"found": "TRUE", "same_bill": "NA", "page_title": title, "note": "neither sponsor nor subject fits"}

    votes, used = [], {}
    for date, chamber, entry, link in actions:
        tally = re.search(r"Ayes:? (\d+),? Noes:? (\d+)(?:,? Paired:? (\d+))?", entry, re.I)
        if not tally:
            continue
        yeas, nays = int(tally[1]), int(tally[2])
        members, other = [], int(tally[3]) if tally[3] else None
        if "committee" not in entry.lower() and link:
            rolls = journal_rolls(link, label).get((yeas, nays), [])
            place = used.get((link, yeas, nays), 0)
            same = sum(1 for a in actions if a[3] == link and re.search(rf"Ayes:? {yeas},? Noes:? {nays}\b", a[2]))
            if len(rolls) == same:
                members, used[(link, yeas, nays)] = rolls[place], place + 1
                other = sum(m["response"] == "NV" for m in members)
        votes.append({"chamber": chamber, "date": date, "description": entry, "yeas": yeas, "nays": nays, "other": other, "roll_call": members})
    ids = {"uuid": uuid, "state": "WI", "session": str(year), "state_bill_id": f"{label[0]}{label[1]}"}
    status = final_status(actions)
    write("bill_metadata", uuid, ids | {"title": title, "description": title, "status": status, "state_url": url, "votes_covered": "member"})
    write("bill_history", uuid, ids | {"history": [{"date": d, "action": f"{'House' if c == 'H' else 'Senate'}: {a}"} for d, c, a, _ in actions]})
    write("sponsors", uuid, ids | {"sponsors": sponsors})
    for stale in (OUT / "votes").glob(f"{uuid}_*.json"):
        stale.unlink()
    for n, vote in enumerate(votes, 1):
        write("votes", f"{uuid}_{vote['date'].replace('-', '')}_{n}", ids | vote)
    return log | {"found": "TRUE", "same_bill": "TRUE", "page_title": title, "status": status, "sponsors": len(sponsors), "actions": len(actions),
                  "votes": len(votes), "member_votes": sum(bool(v["roll_call"]) for v in votes), "note": ""}


# Bills to scrape ---------------------------------------------------------
if __name__ == "__main__":
    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        (OUT / folder).mkdir(parents=True, exist_ok=True)
    have = {f.name.split("_")[0] for f in (OLD / "votes").glob("*.json")}
    log = []
    for row in csv.DictReader(open(OUT / "WI_bills_to_process.csv", encoding="utf-8")):
        if row["uuid"] in have:
            log.append({"uuid": row["uuid"], "found": "NA", "note": "has votes in WI/output; not scraped again"})
            continue
        try:
            log.append(scrape_bill(row))
        except RuntimeError as problem:
            log.append({"uuid": row["uuid"], "found": "NA", "note": str(problem)})
    with open(OUT / "WI_scrape_log.csv", "w", newline="", encoding="utf-8") as out:
        writer = csv.DictWriter(out, ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"], restval="NA")
        writer.writeheader()
        writer.writerows(log)
    print(sum(r["found"] == "TRUE" for r in log), "of", len(log) - sum("has votes" in r.get("note", "") for r in log), "bills found")
