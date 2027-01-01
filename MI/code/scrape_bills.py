##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape MI bills (metadata, history, sponsors, votes), 2001-2008 and 2026
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Bill pages give sponsors, history and tallies; the House and Senate Journal PDFs give each member's vote.
# Downloads are cached in MI/intermediate, so a rerun only fetches what is missing. Needs pdftotext (poppler).
# Usage (from the repo root): python3 MI/code/scrape_bills.py

import csv
import json
import os
import re
import subprocess
import time
from collections import Counter
from pathlib import Path

import requests
from lxml import html

SITE = "https://www.legislature.mi.gov"
OUT = Path("MI/output")
BILL_CACHE = Path("MI/intermediate/bills")
JOURNAL_CACHE = Path("MI/intermediate/journals")
DELAY = 1.1  # the site's policy allows one request a second
FOLDERS = ["bill_metadata", "bill_history", "sponsors", "votes"]
for folder in [BILL_CACHE, JOURNAL_CACHE] + [OUT / f for f in FOLDERS]:
    folder.mkdir(parents=True, exist_ok=True)

web = requests.Session()
last_request = 0.0


# Downloads ----
def get(url, **kwargs):
    """Response, None for a 404, or an error after four tries."""
    global last_request
    for attempt in range(4):
        time.sleep(max(0, last_request + DELAY - time.time()))
        try:
            response = web.get(url, timeout=90, **kwargs)
            last_request = time.time()
            if response.status_code == 404:
                return None
            if response.status_code == 200:
                return response
        except requests.RequestException:
            last_request = time.time()
        time.sleep(10 * (attempt + 1))
    raise RuntimeError(f"no answer from {url}")


def save(path, data):
    temp = path.with_name(path.name + ".tmp")
    temp.write_bytes(data)
    os.replace(temp, path)


def bill_page(object_name):
    path = BILL_CACHE / f"{object_name}.html"
    if not path.exists():
        response = get(f"{SITE}/Bills/Bill", params={"ObjectName": object_name})
        if response is None or "BillHeading" not in response.text:
            return None
        save(path, response.text.encode("utf-8"))
    return html.fromstring(path.read_text("utf-8"))


def journal_text(name):
    """Layout text of a journal such as 2001-HJ-12-06-085; None when the site has no such file."""
    path = JOURNAL_CACHE / f"{name}.pdf"
    if not path.exists():
        year = int(name[:4])
        start = year - (year % 2 == 0)
        chamber = "House" if "-HJ-" in name else "Senate"
        response = get(f"{SITE}/documents/{start}-{start + 1}/journal/{chamber}/pdf/{name}.pdf")
        # files from 2001-2002 have a short MacBinary header before the PDF
        if response is None or b"%PDF" not in response.content[:1024]:
            return None
        save(path, response.content)
    return subprocess.run(["pdftotext", "-layout", str(path), "-"], capture_output=True, check=True).stdout.decode("utf-8", "replace")


# Parsing ----
def squish(text):
    return re.sub(r"\s+", " ", text or "").strip()


def object_name(bill):
    legacy = re.fullmatch(r"(\d{4})-([HS])-(\d+)", bill["bill_num"])
    if legacy:
        return f"{legacy[1]}-{legacy[2]}B-{legacy[3]}"
    kind, number = re.fullmatch(r"([A-Z]+)(\d+)", bill["bill_num"]).groups()
    if kind.endswith("JR"):  # joint resolutions are lettered A-Z, then AA, BB, ...
        letter = chr(65 + (int(number) - 1) % 26) * ((int(number) - 1) // 26 + 1)
        return f"{bill['year']}-{kind}-{letter}"
    return f"{bill['year']}-{kind}B-{int(number):04d}"


def last_first(name):
    """'Bill Bullard Jr.' to 'Bullard, Bill'"""
    words = squish(re.sub(r"\(District.*", "", name)).replace(",", "").split(" ")
    suffix = [words.pop()] if len(words) > 1 and re.fullmatch(r"(Jr|Sr|II|III|IV)\.?", words[-1]) else []
    if words[-1] != "Lemmons":  # father and son both served; elsewhere the suffix only blocks name matching
        suffix = []
    start = len(words) - 1
    while start > 1 and words[start - 1].lower() in {"van", "vander", "von", "der", "de", "la", "st.", "ver"}:
        start -= 1
    return ", ".join(x for x in [" ".join(words[start:]), " ".join(words[:start] + suffix)] if x)


TALLY = re.compile(r"roll call\s*#?\s*(\d+)\s+yeas\s+(\d+)\s+nays\s+(\d+)(?:\s+exc\w*\s+(\d+))?(?:\s+not voting\s+(\d+))?", re.I)


def parse_history(page):
    rows = []
    for tr in page.xpath('//div[@id="History"]//tbody/tr'):
        date, journal, action = tr.xpath("./td")[:3]
        text = squish(action.text_content()).rstrip("\\").strip()
        if not squish(date.text_content()) and rows:  # an undated row continues the action above it
            rows[-1]["action"] = squish(f"{rows[-1]['action']} {text}")
            continue
        month, day, year = squish(date.text_content()).split("/")
        link = "".join(journal.xpath(".//a/@href"))
        journal_name = re.search(r"\d{4}-([HS])J-[\d-]+", link)
        journal_label = re.match(r"\s*([HS])J", journal.text_content())
        side = journal_label[1] if journal_label else ("S" if text == text.upper() else "H")
        rows.append({"date": f"{year}-{int(month):02d}-{int(day):02d}", "chamber": side, "action": text,
                     "journal": journal_name[0] if journal_name else None})
    return rows


def final_status(history):
    text = " | ".join(row["action"] for row in history).lower()
    if re.search(r"assigned pa|filed with secretary of state|approved by (the )?governor", text):
        return "Enacted"
    if "veto" in text and not re.search(r"overrid|notwithstanding", text):
        return "Vetoed"
    return history[-1]["action"] if history else None


def parse_votes(history):
    votes = []
    for i, row in enumerate(history):
        tally = TALLY.search(row["action"])
        if not tally:
            continue
        words = squish(re.sub(r"^roll call\b", "", row["action"][:tally.start()], flags=re.I)).strip(" :\\")
        if not words and i > 0 and (history[i - 1]["chamber"], history[i - 1]["date"]) == (row["chamber"], row["date"]):
            words = history[i - 1]["action"]
        number, yeas, nays, excused, silent = (int(x or 0) for x in tally.groups())
        votes.append({"chamber": row["chamber"], "date": row["date"], "description": f"{words} (Roll Call {number})".strip(),
                      "yeas": yeas, "nays": nays, "other": excused + silent, "number": number, "journal": row["journal"]})
    return votes


SIDE = re.compile(r"^\s*(?:Roll Call No\.?\s*\d+\s+)?(Yeas|Nays|Excused|Not Voting)\s*[—–-]+\s*(\d+)\s*$")
RESPONSE = {"Yeas": "Yea", "Nays": "Nay", "Excused": "Excused", "Not Voting": "NV"}


HEADING = re.compile(r"((?:House|Senate) (?:Bill No\. \d+|Joint Resolution [A-Z]+)),\s+entitled")


def member_votes(text, vote, bill_label):
    """(roll call, reason it is empty) for one vote, checked against the printed tally and the bill named above it"""
    start = re.search(rf"^\s*Roll Call No\.?\s*{vote['number']}\s+Yeas", text, re.M)
    if not start:
        return [], "roll call not in journal"
    named = HEADING.findall(text[:start.start()])
    if not named or named[-1] != bill_label:
        return [], f"journal names {named[-1] if named else 'no bill'} above the roll call"
    sides, printed, side = {}, {}, None
    for line in text[start.start():].splitlines():
        line = line.replace("\f", "")
        head = SIDE.match(line)
        if head:
            if head[1] in sides:
                break
            side = head[1]
            sides[side], printed[side] = [], int(head[2])
            continue
        if re.match(r"\s*(In The Chair|Roll Call No)", line):
            break
        if not line.strip() or "JOURNAL OF THE" in line:
            continue
        names = [squish(x) for x in re.split(r"\s{2,}", line.strip())]
        if any(len(x) > 25 or re.search(r"\d", x) for x in names):
            break
        sides[side] += names
    if printed.get("Yeas") != vote["yeas"] or printed.get("Nays") != vote["nays"]:
        return [], "journal tally differs from the bill page"
    for side in sides:
        if len(sides[side]) != printed[side]:
            return [], f"{side}: {len(sides[side])} names for a printed {printed[side]}"
    roll = [{"name": name, "response": RESPONSE[side]} for side in sides for name in sides[side]]
    if max(Counter(x["name"] for x in roll).values()) > 1:
        return [], "a name appears twice"
    return roll, None


def journal_only_votes(text, journal, date, bill_label, cited):
    """Recorded amendment, reconsideration and immediate-effect votes under this bill that its history does not number"""
    votes = []
    rolls = list(re.finditer(r"^\s*Roll Call No\.?\s*(\d+)\s+Yeas\W+(\d+)\s*$", text, re.M))
    for i, roll in enumerate(rolls):
        headings = list(HEADING.finditer(text[:roll.start()]))
        if int(roll[1]) in cited or not headings or headings[-1][1] != bill_label:
            continue
        start = max(headings[-1].end(), rolls[i - 1].end() if i > 0 else 0)
        before = "\n".join(x for x in text[start:roll.start()].splitlines() if "JOURNAL OF THE" not in x)
        # another measure came up between this bill's heading and the vote
        others = re.findall(r"^\s*((?:House|Senate) (?:Concurrent |Joint )?(?:Bill|Resolution) No\. \d+)[.,]?(?: entitled.*)?$", text[headings[-1].end():roll.start()], re.M)
        flat = squish(before)
        nays = re.search(r"^\s*Nays\W+(\d+)\s*$", text[roll.end():], re.M)
        result = re.search(r"(?:The )?(amendments?|substitute|motion)\b[^.]{0,60}?(was|were|did|prevailed)( not)?[^.]*as follows:$", flat, re.I)
        if set(others) - {bill_label} or not nays or not result:
            continue
        outcome = ("not " if result[3] else "") + ("adopted" if result[1].lower() != "motion" else "agreed to")
        if result[1].lower() == "motion":
            moved = re.findall(r"moved (that the bill be given immediate effect|to reconsider the vote by which [^.]*)", text_tail(text, headings[-1].start(), roll.start()))
            if not moved:
                continue
            what = "Motion for immediate effect" if "immediate" in moved[-1] else "Motion " + moved[-1].split(", entitled")[0]
        else:
            offered = re.findall(r"(?:offered by |)((?:Rep|Senator|Senators|Reps)\.? [^.,;]{3,60}?)(?: offered the following| moved to substitute|,)", flat)
            named = re.findall(r"question being on the adoption of the (?:amendments?|substitute)[^,]*?offered by ((?:Rep|Reps)\. [^,]+),", flat)
            who = named[-1] if named else ([x for x in offered if "offered" not in x] or [""])[-1]
            what = result[1].capitalize() + (f" offered by {who}" if who else "")
        votes.append({"chamber": "H" if "-HJ-" in journal else "S", "date": date, "description": f"{what}: {outcome} (Roll Call {roll[1]})",
                      "yeas": int(roll[2]), "nays": int(nays[1]), "other": 0, "number": int(roll[1]), "journal": journal})
    return votes


def text_tail(text, start, end):
    """The last paragraph or so before a roll call, where the motion is stated"""
    return squish("\n".join(x for x in text[start:end].splitlines() if "JOURNAL OF THE" not in x))[-700:]


FLOOR = re.compile(r"roll call|passed|passage|adopted|defeated|concurred|amend|reconsider|postponed|laid|third reading|read a (second|third) time|immediate effect|discharge committee", re.I)


# Same-bill check ----
def check_same(bill, sponsors, history, title, name):
    """Sponsor, and introduction date or (for later versions) bill number and amended act, against our text of the bill"""
    ours = bill["sponsor"].split(",")[0].lower().strip() if bill["sponsor"] else ""
    text = bill["text_start"] + " " + (Path(bill["text_file"]).read_text("utf-8", "replace")[:3000] if Path(bill["text_file"]).exists() else "")
    flat = re.sub(r"[^a-z]", "", text.lower())
    surnames = [re.sub(r"[^a-z]", "", s["sponsor_name"].split(",")[0].lower()) for s in sponsors]
    primary_ok = bool(surnames) and (surnames[0] == re.sub(r"[^a-z]", "", ours) or surnames[0] in flat)
    introduced = re.search(r"([A-Z][a-z]+ \d{1,2}, \d{4}),? Introduced", squish(text))
    date_ok = None
    if introduced and history:
        try:
            first = time.strftime("%Y-%m-%d", time.strptime(introduced[1], "%B %d, %Y"))
            date_ok = first in {row["date"] for row in history}
        except ValueError:
            pass
    if date_ok is None:
        number = str(int(name[-4:])) if name[-4:].isdigit() else name.split("-")[-1]
        act = re.search(r"(\d{4}) (PA|RS) (\d+)", title)
        date_ok = bool(re.search(rf"(?:BILL NO\.|RESOLUTION) {number}\b", squish(text), re.I)) and (act is None or act[0] in squish(text))
    return primary_ok, date_ok


def write_json(folder, name, record):
    save(OUT / folder / f"{name}.json", json.dumps(record, indent=2, ensure_ascii=False).encode("utf-8"))


def scrape_bill(bill):
    uuid, name = bill["uuid"], object_name(bill)
    row = {"uuid": uuid, "found": "TRUE", "same_bill": "NA", "note": ""}
    page = bill_page(name)
    if page is None:
        return row | {"found": "FALSE"}
    heading = squish(page.xpath('string(//h1[@id="BillHeading"])'))
    title = squish(page.xpath('string(//div[@id="ObjectSubject"])'))
    people = page.xpath('//div[@id="SponsorList"]//li/a')
    sponsors = [{"sponsor_name": last_first(a.text_content()), "sponsor_type": "sponsor" if "primarySponsor" in (a.get("class") or "") else "cosponsor"} for a in people]
    history = parse_history(page)
    status = final_status(history)
    votes = parse_votes(history)
    row |= {"page_title": title, "status": status, "sponsors": len(sponsors), "actions": len(history), "votes": len(votes), "member_votes": 0}
    primary_ok, date_ok = check_same(bill, sponsors, history, title, name)
    if not (primary_ok and date_ok):
        row["note"] = f"cannot confirm the bill: sponsor match {primary_ok}, date or number match {date_ok}"
        if (uuid, name) not in CONFIRMED:
            return row
        row["note"] = CONFIRMED[(uuid, name)]
    row["same_bill"] = "TRUE"

    number = re.match(r"((?:House|Senate) )(Bill|Joint Resolution) (\w+)", heading)
    label = f"{number[1]}{number[2]} {'No. ' if number[2] == 'Bill' else ''}{number[3]}"
    notes = [row["note"]] if row["note"] else []
    # journals to read: every day with floor action, since a history does not number amendment votes
    wanted = {h["journal"]: h["date"] for h in history if h["journal"] and FLOOR.search(h["action"])}
    for journal, date in wanted.items():
        text = journal_text(journal)
        if text:
            votes += journal_only_votes(text, journal, date, label, {v["number"] for v in votes if v["journal"] == journal})
    votes.sort(key=lambda v: (v["date"], v["chamber"] != name[5], v["number"]))
    row["votes"] = len(votes)
    records = []
    for vote in votes:
        text = journal_text(vote["journal"]) if vote["journal"] else None
        roll, why = member_votes(text, vote, label) if text else ([], "no journal file")
        if why:
            notes.append(f"{vote['chamber']} roll call {vote['number']} {vote['date']}: {why}")
        if roll and vote["other"] == 0:
            vote["other"] = sum(x["response"] not in ("Yea", "Nay") for x in roll)
        records.append(vote | {"roll_call": roll})
    row["member_votes"] = sum(len(v["roll_call"]) > 0 for v in records)
    row["note"] = "; ".join(notes)

    term = bill["term"].replace("_", "-")
    ids = {"uuid": uuid, "state": "MI", "session": term, "state_bill_id": name}
    write_json("bill_metadata", uuid, ids | {"title": title, "description": title, "status": status,
               "state_url": f"{SITE}/Bills/Bill?ObjectName={name}", "votes_covered": "member"})
    write_json("bill_history", uuid, ids | {"history": [{"date": h["date"], "action": f"{'House' if h['chamber'] == 'H' else 'Senate'}: {h['action']}"} for h in history]})
    write_json("sponsors", uuid, ids | {"sponsors": sponsors})
    for i, v in enumerate(records, 1):
        fields = ["chamber", "date", "description", "yeas", "nays", "other", "roll_call"]
        write_json("votes", f"{uuid}_{v['date'].replace('-', '')}_{i}", ids | {f: v[f] for f in fields})
    return row


# Bills confirmed by hand where the automatic check fails: (uuid, page) to reason
CONFIRMED = {
    ("MI2008S625", "2007-SB-0625"): "confirmed by hand: same act, sections and sponsor",
    ("MI2026H6495", "2026-HB-6495"): "confirmed by hand: same number, act and sections",
    ("MI2026HJR28", "2026-HJR-BB"): "confirmed by hand: same letter and subject (HJR BB is the 28th resolution)",
    ("MI2026S1246", "2026-SB-1246"): "confirmed by hand: same number and subject",
    ("MI2026S1247", "2026-SB-1247"): "confirmed by hand: same number, act and sections",
}

# Run ----
with open(OUT / "MI_bills_to_process.csv", encoding="utf-8") as f:
    bills = list(csv.DictReader(f))
twins = {}
for bill in bills:
    twins.setdefault(object_name(bill), []).append(bill["uuid"])

log = []
for bill in bills:
    try:
        row = scrape_bill(bill)
    except Exception as error:
        row = {"uuid": bill["uuid"], "found": "NA", "same_bill": "NA", "note": f"failed: {error!r}"}
    others = [x for x in twins[object_name(bill)] if x != bill["uuid"]]
    if others:
        row["note"] = "; ".join(x for x in [row["note"], "same bill as " + ", ".join(others)] if x)
    print(row["uuid"], row["found"], row["same_bill"], row.get("votes"), row.get("member_votes"), row["note"], flush=True)
    log.append(row)

fields = ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"]
with open(OUT / "MI_scrape_log.csv", "w", newline="", encoding="utf-8") as f:
    writer = csv.DictWriter(f, fields, restval="NA")
    writer.writeheader()
    writer.writerows(log)
