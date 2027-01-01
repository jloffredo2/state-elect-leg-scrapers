##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape IN bills (metadata, history, sponsors, votes) from the legislature's archive, 2001-2009
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Source: https://archive.iga.in.gov, which serves its index page with status 200 for anything it does not hold.
# Roll calls are PDFs with text, except Senate roll calls of 2001-2004: those are scans at the back of each year's journal,
# read here with tesseract. Needs pdftotext, pdftoppm and tesseract. Pages are cached as text in IN/intermediate.
# Usage (from the repo root): python3 IN/code/scrape_bills.py

import csv
import json
import os
import re
import subprocess
import tempfile
import time
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime
from difflib import get_close_matches
from functools import lru_cache
from pathlib import Path

import requests
from lxml import html

ARCHIVE = "https://archive.iga.in.gov"
JOURNAL = ARCHIVE + "/{0}/{0}_House_Senate_Journal.pdf"
SCANNED_YEARS = range(2001, 2005)
# tracker numbers that are not real bill numbers: the bill that the tracker's topics describe
RENUMBERED = {"IN2004SJRR4": ("SJR", 4), "IN2006SJRR2": ("SJR", 2), "IN2007SJRR5": ("SJR", 5), "IN2007H580": ("SB", 580)}
# sheets list the Speaker by title
SPEAKERS = {2001: "Gregg", 2002: "Gregg", 2003: "Bauer", 2004: "Bauer", 2005: "Bosma", 2006: "Bosma", 2007: "Bauer", 2008: "Bauer", 2009: "Bauer"}
# Senators Richard Young and R. Michael Young are both on every Senate sheet, the latter as "Young, M"
SAME_INITIAL = {"Young, R": "Young, Richard"}
# BILL_FOLDER=IN/output_missing runs the bill list in that folder and writes there
OUT = Path(os.environ.get("BILL_FOLDER", "IN/output"))
CACHE = Path("IN/intermediate/archive")
DELAY = 1.1
for folder in [CACHE] + [OUT / f for f in ["bill_metadata", "bill_history", "sponsors", "votes"]]:
    folder.mkdir(parents=True, exist_ok=True)

web = requests.Session()
web.headers["User-Agent"] = "Mozilla/5.0"


def squish(text):
    return re.sub(r"\s+", " ", (text or "").replace("\xa0", " ")).strip()


def save(path, data):
    temp = path.with_name(path.name + ".tmp")
    temp.write_bytes(data)
    os.replace(temp, path)


# Downloads ----
def get(url):
    """The file, or None when the archive does not hold it"""
    for attempt in range(4):
        time.sleep(DELAY)
        try:
            response = web.get(url, timeout=300)
            if response.status_code in (403, 429):
                raise SystemExit(f"refused ({response.status_code}): {url}")
            if response.status_code == 200:
                return None if b"<title>IGA Archives</title>" in response.content else response.content
        except requests.RequestException:
            pass
        time.sleep(10 * (attempt + 1))
    raise RuntimeError(f"no answer: {url}")


def page(address):
    """A page, or the text of a PDF"""
    pdf = address.endswith(".pdf")
    path = CACHE / (address.replace("/", "_").removesuffix(".pdf") + (".txt" if pdf else ""))
    if not path.exists():
        data = get(f"{ARCHIVE}/{address}")
        if data is None or (pdf and b"%PDF" not in data[:1024]):
            return None
        save(path, subprocess.run(["pdftotext", "-layout", "-", "-"], input=data, capture_output=True).stdout if pdf else data)
    return path.read_text("utf-8", "replace")


@lru_cache
def scanned_sheets(year):
    """The scanned Senate sheets in the year's journal, and the senators named on many of them"""
    path = CACHE / f"{year}_senate_sheets.txt"
    if not path.exists():
        with tempfile.TemporaryDirectory() as folder:
            pdf = Path(folder) / "journal.pdf"
            pdf.write_bytes(get(JOURNAL.format(year)))
            text = subprocess.run(["pdftotext", "-layout", pdf, "-"], capture_output=True, check=True).stdout.decode("utf-8", "replace")
            scans = [i for i, x in enumerate(text.split("\f")[:-1], 1) if len(x.strip()) < 60]

            def read(number):
                part = CACHE / f"{year}_sheet_{number}.part"  # so that a stopped run resumes
                if part.exists():
                    return part.read_text("utf-8")
                image = subprocess.run(["pdftoppm", "-r", "200", "-gray", "-f", str(number), "-l", str(number), "-png", pdf], capture_output=True).stdout
                words = subprocess.run(["tesseract", "-", "-", "--psm", "6", "-c", "preserve_interword_spaces=1"], input=image, capture_output=True,
                                      env=os.environ | {"OMP_THREAD_LIMIT": "1"}).stdout
                save(part, words)
                return words.decode("utf-8", "replace")

            with ThreadPoolExecutor(3) as pool:
                save(path, "\f".join(pool.map(read, scans)).encode())
            for part in CACHE.glob(f"{year}_sheet_*.part"):
                part.unlink()
    sheets = [x for x in path.read_text("utf-8").split("\f") if re.search(r"\byeas?\b", x, re.I)]
    seen = Counter(x for text in sheets for x in {sheet_name(y) for line in text.splitlines() for y in re.split(r"\s{2,}", line)})
    roster = {x for x, n in seen.items() if n >= 0.1 * len(sheets) and re.fullmatch(r"[A-Z][a-z][A-Za-z'-]+(?:, [A-Z])?", x) and x != "President"}
    return sheets, roster


def repair(members, roster):
    """Scanned names with a misread letter become the one close senator not already on the sheet; stray marks are dropped"""
    present = {x for x, _ in members}
    fixed = []
    for name, response in members:
        if name not in roster:
            close = get_close_matches(name, roster - present, 2, 0.75)
            if len(close) == 1 or (len(close) == 2 and close[0].split(",")[0] != close[1].split(",")[0]):
                name = close[0]
                present.add(name)
            elif not re.search(r"[A-Z][a-z]{2,}", name):
                continue
        fixed.append((name, response))
    return fixed


# Roll call sheets ----
HEADS = {"yea": "Yea", "yeas": "Yea", "nay": "Nay", "nays": "Nay", "excused": "Excused", "excused from voting": "Excused", "not voting": "NV"}


def sheet_name(raw):
    """'Brown,T' and 'Young, R.' to 'Brown, T' and 'Young, R'"""
    return re.sub(r"\s*,\s*", ", ", squish(raw)).strip(" .,|_")


def read_sheet(text, year, roster=None):
    """Date, tally, members and the lines that say what was voted on"""
    lines = [x.rstrip() for x in text.replace("\f", "\n").splitlines()]
    tally = {}
    for response, pattern in [("Yea", r"\byeas?\s*[:\-–—]\s*(\d+)"), ("Nay", r"\bnays?\s*[:\-–—]\s*(\d+)"),
                              ("Excused", r"\bexcused\s*[:\-–—]\s*(\d+)"), ("NV", r"\b(?:n/voting|not voting)\s*[:\-–—]\s*(\d+)")]:
        found = re.search(pattern, text, re.I)
        tally[response] = int(found[1]) if found else (None if response in ("Yea", "Nay") else 0)
    date = re.search(r"(\d\d)[-/](\d\d)[-/](\d{4}|\d\d)\b", text)
    members, now, start = [], None, None
    for i, line in enumerate(lines):
        head = re.fullmatch(r"(?:VOTING )?(YEAS?|NAYS?|EXCUSED(?: FROM VOTING)?|NOT VOTING)\s*[:\-–—]?\s*(?:\d*|NONE|None)", squish(line))
        if head:
            now, start = HEADS[head[1].lower()], i if start is None else start
        elif now and line.strip():
            line = line.replace("Candelaria Reardon ", "Candelaria Reardon   ")  # fills its column
            members += [(sheet_name(x), now) for x in re.split(r"\s{2,}", line.strip()) if sheet_name(x)]
    members = [(SPEAKERS[year] if re.fullmatch(r"(Mr|Madam)\.? Speaker", name) else name, response) for name, response in members]
    if roster:
        members = repair(members, roster)
    counts = {r: sum(x[1] == r for x in members) for r in tally}
    names = [x[0] for x in members]
    good = all(counts[r] == (tally[r] or 0) for r in ("Yea", "Nay")) and len(set(names)) == len(names) and len(names) <= 100
    good = good and (not roster or set(names) <= roster) and all(re.fullmatch(r"[A-Z][A-Za-z'’. -]+(?:, [A-Z][A-Za-z.]*)?(?:,? Jr)?", x) and len(x) < 24 for x in names)
    about = squish(" ".join(lines[:start]))
    return {"date": f"20{date[3][-2:]}-{date[1]}-{date[2]}" if date else None,
            "yeas": tally["Yea"], "nays": tally["Nay"], "other": counts["Excused"] + counts["NV"] if good else tally["Excused"] + tally["NV"],
            "roll_call": [{"name": SAME_INITIAL.get(n, n), "response": r} for n, r in members] if good else [], "about": about, "lines": lines[:start]}


def sheet_question(sheet, kind, number):
    """What a sheet says was voted on: the words after the bill's number and title, and the result"""
    about = squish(re.sub(r"\b(Yeas|Nays|Excused|N/Voting):\s*\d+", "", sheet["about"]))
    rest = re.search(rf"\b{kind} 0*{number}\b[^.]*\.\s*(.*)", about)
    result = re.search(r"Roll Call \d+:\s*([A-Z]+)", about)
    return ", ".join(x for x in [rest[1].strip(" .") if rest else "", result[1].lower() if result else ""] if x) or None


# Bills ----
def listing(year):
    """{(kind, number): (address, title)} of the year's bills and joint resolutions"""
    links = {}
    for address in [f"{year}/bills/bill_listing.html", f"{year}/joint_resolutions.html" if year == 2001 else f"{year}/bills/joint_resolutions.html"]:
        for href, kind, number, title in re.findall(r'href="([^"]+)"[^>]*>\s*([HS](?:B|JR))\s+0*(\d+)\s*</a>\s*-*\s*([^<]*)', page(address) or ""):
            links[kind, int(number)] = (f"{year}/bills/{re.split('[?#]', href)[0].split('/')[-1]}", squish(title).rstrip("."))
    return links


TITLES = r"(?:Senator\(s\)|Representative\(s\)|Senators?|Representatives?|Sens?\.?|Reps?\.?)"


def person(raw):
    """'T. Brown' to 'Brown, T'; 'R. Michael Young' to 'Young, R Michael'"""
    raw = re.sub(rf"\b{TITLES}\s*", "", squish(raw)).strip(" .,;")
    words = re.fullmatch(r"((?:[A-Z](?:\. ?| ))+(?:Michael )?)(\S.*)", raw)
    swapped = re.fullmatch(r"(\S{3,}) ([A-Z])\.?", raw)
    if words:
        return f"{words[2]}, {squish(words[1].replace('.', ''))}"
    return f"{swapped[1]}, {swapped[2]}" if swapped else raw


def people_in(text):
    text = re.sub(r",?\s*\b(?:Jr|Sr|M\.D|III)\b\.?", "", squish(text))
    names = [person(x) for x in re.split(r",\s*(?:and\s+)?|\s+and\s+|;\s*", text)]
    return [SAME_INITIAL.get(x, x) for x in names if x]


def sponsor_list(authors, actions):
    """First author, then everyone else who signed on and was not removed. The page's author line is not always in order."""
    names = [x for _, _, action in actions for x in people_in((re.match(r"Authored by (.*)", action) or ["", ""])[1])]
    names += [x for x in people_in(authors) if x not in names]
    for _, _, action in actions:
        joined = re.match(r"(?:Co-?authored|Authored) by (.*)|(?:(?:House|Senate) )?(?:co-?sponsors?|sponsors?|co-?authors?)\s*:\s*(.*)|(.*?) added as (?:\w+ )?(?:co-?)?(?:author|sponsor)s?", action, re.I)
        left = re.match(r"(.*?) removed as (?:\w+ )?(?:co-?)?(?:author|sponsor)s?", action, re.I)
        if joined and re.search(r"added as first author", action):
            names = people_in(joined[3]) + [x for x in names if x not in people_in(joined[3])]
        elif joined:
            names += [x for x in people_in(next(g for g in joined.groups() if g is not None)) if x not in names]
        elif left:
            gone = people_in(left[1])
            on_line = [x.split(",")[0] for x in people_in(authors)]
            names = [x for x in names if x not in gone or x.split(",")[0] in on_line]
    # the author line drops initials that the action list gives
    return [x for x in names if not any(y != x and y.startswith(x + ",") for y in names)]


def words_of(text):
    return set(re.findall(r"[a-z]{5,}", text.lower()))


def scrape_bill(bill):
    uuid, year = bill["uuid"], int(bill["year"])
    letter, number = re.fullmatch(r"([HS])[A-Z]*?0*(\d+)", bill["bill_num"]).groups()
    kind, number = RENUMBERED.get(uuid, (letter + "B", int(number)))
    address, title = listing(year).get((kind, number), (None, None))
    if not address:
        return {"uuid": uuid, "found": "FALSE", "same_bill": "NA", "note": "not in the year's listing"}
    info = page(address)
    actions_link = re.search(r'href="([^"]+)"[^>]*>\s*Action List', info or "")
    action_page = page(f"{year}/bills/{actions_link[1]}") if actions_link else None
    if not info or not action_page:
        return {"uuid": uuid, "found": "NA", "same_bill": "NA", "note": "bill page or action list missing from the archive"}
    notes = []
    digest = re.search(r"DIGEST OF [^<]*</div>\s*<br>(.*?)</td>", info, re.S)
    digest = squish(html.fromstring(f"<p>{digest[1]}</p>").text_content()) if digest else title
    authors = squish(re.sub(r"<[^>]*>|&nbsp;", " ", (re.search(r"Authors?:</strong>(.*?)<br>", action_page, re.S) or ["", ""])[1]))
    row = {"uuid": uuid, "found": "TRUE", "same_bill": "TRUE", "page_title": title}

    path = Path(bill["text_file"])
    text = squish(re.sub(r"<[^>]*>", "", path.read_text("utf-8", "replace"))) if path.exists() else bill["text_start"]
    surname = re.sub(r"[^a-z]", "", bill["sponsor"].split(",")[0].lower())
    sponsor_ok = not surname or surname in re.sub(r"[^a-z]", "", (authors + action_page).lower())
    share = len(words_of(digest) & words_of(text)) / max(1, len(words_of(digest)))
    if uuid in RENUMBERED:
        notes.append(f"{bill['bill_num']} is not an Indiana bill number: read as {kind} {number}, which fits the tracker's topics" + ("" if share > 0.6 else "; the text we hold is another bill"))
    elif not (sponsor_ok and (title.lower() == bill["title"].lower().rstrip(". ") or title.lower() in text.lower() or share > 0.6)):
        return row | {"same_bill": "NA", "note": f"cannot confirm the bill: sponsor {sponsor_ok}, text overlap {share:.2f}"}

    actions = []
    for date, side, action in re.findall(r"<tr>\s*<td[^>]*>\s*(\d\d/\d\d/\d{4})\s*</td>\s*<td[^>]*>\s*(\w?)\s*</td>\s*<td>[^<]*</td>\s*<td[^>]*>(.*?)</td>", action_page, re.S):
        action = squish(html.fromstring(f"<p>{action}</p>").text_content())
        if action:
            actions.append((datetime.strptime(date, "%m/%d/%Y").strftime("%Y-%m-%d"), side, action))
    status = squish((re.search(r"Current Status:.*?<td>&nbsp;</td>\s*<td>(.*?)</td>", info, re.S) or ["", actions[-1][2]])[1])
    law = next((re.search(r"Public Law \d+", x[2])[0] for x in actions if re.search(r"Public Law \d+", x[2])), None)
    if status == "Law Enacted" or law:
        status = "Enacted" + (f", {law}" if law else "")
    elif re.search(r"veto", status, re.I) or any(re.search(r"vetoed by the governor", x[2], re.I) for x in actions):
        status = "Vetoed"

    # votes: what the action list names, and every sheet the bill page links (numbers from 5000 are committee votes, scanned)
    wanted = {}
    for date, side, action in actions:
        for found in re.finditer(r"Roll Call (\d+) ?: ?Yeas (\d+),? ?(?:and )?Nays (\d+)", action, re.I):
            named = re.search(r"(?:by the|^) ?(House|Senate)(?: concurred)?", action[:found.start()])
            chamber = named[1][0] if named and re.search(r"adopted by the|concurred", action) else side
            wanted[chamber, int(found[1])] = {"date": date, "description": action[:found.start()].strip(" ;,."), "yeas": int(found[2]), "nays": int(found[3])}
    sheets = {}
    for chamber, sheet_number, link in re.findall(r'href="[^"]*?(?:PDF/)([HS])rollcal/0*(\d+)([^"]*)"', info):
        if int(sheet_number) < 5000:
            sheets[chamber, int(sheet_number)] = f"{year}/bills/PDF/{chamber}rollcal/{sheet_number.zfill(4)}{link}"
    votes = []
    for key in sorted(set(wanted) | set(sheets)):
        chamber, roll = key
        said, texts, roster = wanted.get(key), [], None
        if key in sheets:
            texts = [page(sheets[key])]
        elif chamber == "S" and year in SCANNED_YEARS:
            # the number is often misread, so take the sheets with this bill, date and tally, and the number only between equals
            scans, roster = scanned_sheets(year)
            texts = [x for x in scans if re.search(rf"\b{kind[0]}[A-Z]* ?0*{number}\b", x[:600])]
            texts = [x for x in texts for y in [read_sheet(x, year)] if said and (y["date"], y["yeas"], y["nays"]) == (said["date"], said["yeas"], said["nays"])]
            if len(texts) > 1:
                texts = [x for x in texts if re.search(rf"Number\W*{roll}\b", x[:600])]
        else:
            texts = [page(f"{year}/bills/PDF/{chamber}rollcal/{roll:04}.PDF.pdf")]
        seen = None
        for sheet in (read_sheet(x, year, roster) for x in texts if x):
            named = re.search(rf"\b[E]?{kind[0]}[A-Z]*\.? ?0*{number}\b", sheet["about"])
            agrees = not said or ((sheet["yeas"], sheet["nays"]) == (said["yeas"], said["nays"]))
            if named and agrees and sheet["yeas"] is not None and sheet["nays"] is not None and sheet["date"]:
                seen = sheet
        if not seen and not said:
            if (("S" if chamber == "H" else "H"), roll) in wanted:  # some Senate votes are linked at House addresses
                continue
            notes.append(f"{CHAMBER[chamber]} roll call {roll} is linked but could not be read or names another bill")
            continue
        if seen and said and abs((datetime.fromisoformat(seen["date"]) - datetime.fromisoformat(said["date"])).days) > 3:
            notes.append(f"{CHAMBER[chamber]} roll call {roll}: sheet dated {seen['date']}, action {said['date']}")
        described = (said or {}).get("description") or (sheet_question(seen, kind, number) if seen else None) or f"Roll call {roll}"
        if not seen:
            notes.append(f"{CHAMBER[chamber]} roll call {roll}: tally only, no readable sheet")
        elif not seen["roll_call"]:
            notes.append(f"{CHAMBER[chamber]} roll call {roll}: tally only, names do not match the tally")
        source = seen or said
        votes.append({"chamber": chamber, "date": said["date"] if said else seen["date"], "number": roll, "description": described, "yeas": source["yeas"], "nays": source["nays"],
                      "other": seen["other"] if seen else 0, "roll_call": seen["roll_call"] if seen else []})
    votes.sort(key=lambda v: (v["date"], v["number"]))
    members = sum(bool(v["roll_call"]) for v in votes)
    covered = "member" if not votes or members else "tally"

    session = f"{year} session"
    ids = {"uuid": uuid, "state": "IN", "session": session, "state_bill_id": f"{kind} {number}"}
    people = sponsor_list(authors, actions)
    write_json("bill_metadata", uuid, ids | {"title": title, "description": digest, "status": status, "state_url": f"{ARCHIVE}/{address}", "votes_covered": covered})
    write_json("bill_history", uuid, ids | {"history": [{"date": d, "action": f"{CHAMBER[s]}: {a}" if s in CHAMBER else a} for d, s, a in actions]})
    write_json("sponsors", uuid, ids | {"sponsors": [{"sponsor_name": x, "sponsor_type": "sponsor" if i == 0 else "cosponsor"} for i, x in enumerate(people)]})
    for vote in votes:
        write_json("votes", f"{uuid}_{vote['date'].replace('-', '')}_{vote['chamber']}{vote.pop('number')}", ids | vote)
    return row | {"status": status, "sponsors": len(people), "actions": len(actions), "votes": len(votes), "member_votes": members, "note": "; ".join(notes)}


CHAMBER = {"H": "House", "S": "Senate"}


def write_json(folder, name, record):
    save(OUT / folder / f"{name}.json", json.dumps(record, indent=2, ensure_ascii=False).encode("utf-8"))


# Run ----
if __name__ == "__main__":
    with open(OUT / "IN_bills_to_process.csv", encoding="utf-8") as f:
        bills = list(csv.DictReader(f))
    log = []
    for bill in bills:
        log.append({"note": ""} | scrape_bill(bill))
        if log[-1]["note"] or log[-1]["same_bill"] != "TRUE":
            print(log[-1]["uuid"], log[-1]["same_bill"], log[-1]["note"][:400], flush=True)
    fields = ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"]
    with open(OUT / "IN_scrape_log.csv", "w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(f, fields, restval="NA")
        writer.writeheader()
        writer.writerows(log)
    print(len(log), "bills,", sum(r["same_bill"] == "TRUE" for r in log), "confirmed,", sum(r.get("votes", 0) for r in log), "votes,", sum(r.get("member_votes", 0) for r in log), "with members")
