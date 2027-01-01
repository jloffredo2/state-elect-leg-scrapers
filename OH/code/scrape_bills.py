##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape OH bills (metadata, history, sponsors, votes), 2001-2008
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Sources: the State Library of Ohio's harvested copies of the daily House and Senate journals, 2003-2008 (the legislature's
# old site is gone), for votes and history; the Legislative Service Commission's status report and the legislature's document
# service for dates, final action and sponsors. All are kept in OH/intermediate. Needs pdftotext.
# Usage (from the repo root): python3 OH/code/scrape_bills.py

import csv
import json
import os
import re
import subprocess
import time
from collections import Counter
from datetime import datetime
from pathlib import Path

import requests
from lxml import html

VIEWER = "http://worldcat.org/arcviewer"
# General Assembly: (harvest folder, index page)
HARVESTS = {
    125: (f"{VIEWER}/1/OHI/2005/05/04/0000010736/viewer", "file1.html"),
    126: (f"{VIEWER}/2/OHI/2009/05/18/H1242659697344/viewer", "file2.cfm"),
    127: (f"{VIEWER}/2/OHI/2009/05/19/H1242745651381/viewer", "file2.cfm"),
}
REPORT = "https://legislature.ohio.gov/files/lsc/statusreport{0}/{0}_{1}_{2}_statusreport.pdf"
DOCUMENTS = "https://search-prod.lis.state.oh.us/api/v2/general_assembly_{0}/legislation/{1}{2}/"
COMMITTEES = {"SG": "State Government", "SLG": "State and Local Government and Veterans Affairs"}
# BILL_FOLDER=OH/output_missing runs the bill list in that folder and writes there
OUT = Path(os.environ.get("BILL_FOLDER", "OH/output"))
CACHE = Path("OH/intermediate/journals")
STATUS_CACHE = Path("OH/intermediate/status")
DELAY = 1.1
for folder in [CACHE, STATUS_CACHE] + [OUT / f for f in ["bill_metadata", "bill_history", "sponsors", "votes"]]:
    folder.mkdir(parents=True, exist_ok=True)

web = requests.Session()
web.headers["User-Agent"] = "Mozilla/5.0"
last_request = 0.0


# Downloads ----
def get(url):
    global last_request
    for attempt in range(4):
        time.sleep(max(0, last_request + DELAY - time.time()))
        try:
            response = web.get(url, timeout=120)
            last_request = time.time()
            if response.status_code == 200:
                return response
            if response.status_code in (403, 429):
                raise SystemExit(f"refused ({response.status_code}): {url}")
        except requests.RequestException:
            last_request = time.time()
        time.sleep(10 * (attempt + 1))
    return None


def save(path, data):
    temp = path.with_name(path.name + ".tmp")
    temp.write_bytes(data)
    os.replace(temp, path)


def fetch_journals(assembly):
    """One text file per journal, named by assembly, index order and date"""
    folder, index = HARVESTS[assembly]
    index_file = CACHE / f"{assembly}_index.html"
    if not index_file.exists():
        response = get(f"{folder}/{index}")
        if response is None or f"Journals from the {assembly}th" not in response.text:
            raise RuntimeError(f"no journal index for the {assembly}th")
        save(index_file, response.content)
    links = html.fromstring(index_file.read_bytes()).xpath('//a[contains(@href, ".pdf")]')
    missing = []
    for link in links:
        label = re.sub(r"\s+", " ", link.text_content()).strip()
        name = Path(link.get("href")).stem
        path = CACHE / f"{assembly}_{name}.txt"
        if path.exists():
            continue
        response = get(f"{folder}/{name}.pdf")
        if response is None or b"%PDF" not in response.content[:1024]:
            missing.append(f"{label} ({name})")
            continue
        done = subprocess.run(["pdftotext", "-layout", "-", "-"], input=response.content, capture_output=True)
        if done.returncode != 0 or len(done.stdout) < 200:
            missing.append(f"{label} ({name}, unreadable)")
            continue
        save(path, f"{label}\n".encode() + done.stdout)
    print(assembly, len(links), "journals listed,", len(missing), "not available", missing, flush=True)


# Not on the legislature's site: title and sponsors of HJR 12 of 2003-04 as introduced (House Journal, 23 December 2003)
HJR_12 = (125, "HJR", "12")
HJR_12_TITLE = ("Proposing to amend Section 1 of Article V of the Constitution of the State of Ohio"
                " to eliminate the requirement that a person be registered to vote for thirty days in order to have the qualifications of an elector and be eligible to vote")
HJR_12_SPONSORS = ["Mason", "Miller", "Redfern", "Sferra", "Smith, S.", "Key", "Ujvagi", "Carano", "Harwood", "Strahorn", "Seaver"]


def documents(assembly, kind, number):
    """Every printed version of the bill, oldest first, with its sponsors and title"""
    if (assembly, kind, number) == HJR_12:
        people = [dict(zip(("last_name", "first_name"), (*x.split(", "), ""))) for x in HJR_12_SPONSORS]
        return [{"sponsors": people[:1], "cosponsors": people[1:], "short_title": HJR_12_TITLE, "long_title": HJR_12_TITLE}]
    path = STATUS_CACHE / f"{assembly}_{kind}_{number}.json"
    if not path.exists():
        response = get(DOCUMENTS.format(assembly, kind.lower(), number))
        if response is None or not isinstance(response.json(), list):
            raise RuntimeError(f"no documents for {kind} {number}")
        save(path, response.content)
    return json.loads(path.read_text("utf-8"))


def status_report(assembly, kind, number):
    """{row label: {chamber: value}} from the one-page status report"""
    if (assembly, kind, number) == HJR_12:
        return {}
    path = STATUS_CACHE / f"{assembly}_{kind}_{number}.txt"
    if not path.exists():
        response = get(REPORT.format(assembly, kind, number))
        if response is None or b"%PDF" not in response.content[:1024]:
            raise RuntimeError(f"no status report for {kind} {number}")
        save(path, subprocess.run(["pdftotext", "-layout", "-", "-"], input=response.content, capture_output=True, check=True).stdout)
    text = path.read_text("utf-8", "replace")
    if not re.search(rf"^{kind[0]}\.?{r'\.?'.join(kind[1:])}\.?\s+0*{number}\b", text, re.M):
        raise RuntimeError(f"{path} is for another bill")
    head = re.search(r"^Actions?\b(?: by Chamber)?\s+(House|Senate)\s+(House|Senate)", text, re.M)
    middle = (head.start(1) + head.start(2)) / 2 - head.start()
    rows = {}
    for line in text[head.end():].splitlines():
        row = re.match(r"(Introduced|Committee Assigned|Committee Report|Passed 3rd Consideration|To Conference Committee|Concurrence|Sent to Governor|Governor's Action|Effective Date)\s+(\S.*)", line)
        if row:
            for value in re.finditer(r"\S+(?: \S+)*", line[row.start(2):]):
                side = head[1] if row.start(2) + value.start() < middle else head[2]
                rows.setdefault(row[1], {})[side[0]] = value[0]
    return rows


def report_date(value):
    found = re.search(r"(\d\d)/(\d\d)/(\d\d)", value or "")
    return f"20{found[3]}-{found[1]}-{found[2]}" if found else None


REPORT_MARKS = {"A": " with amendments", "S": " as a substitute bill", "P": " (postponed)", "F": " (failed)"}


def report_events(rows, sides):
    """History lines for the given chambers; the committee has no date of its own, so it joins the introduction"""
    events = []
    for side in sides:
        for label, words in [("Introduced", "Introduced"), ("Committee Report", "Reported by committee"), ("Passed 3rd Consideration", "Passed"), ("Concurrence", "Concurred in the other chamber's amendments")]:
            value = rows.get(label, {}).get(side)
            if report_date(value):
                committee = rows.get("Committee Assigned", {}).get(side, "").strip("* ")
                extra = f"; assigned to the committee on {COMMITTEES.get(committee, committee)}" if label == "Introduced" and committee else REPORT_MARKS.get(value[0], "")
                events.append((side, report_date(value), words + extra))
    return events


def governor_events(rows):
    """Steps after both chambers, which the journals do not show"""
    first = lambda label: next(iter(rows.get(label, {}).values()), "")
    vetoed, sent = first("Governor's Action").startswith("V"), report_date(first("Sent to Governor"))
    events = [(None, sent, "Sent to the Governor")] if sent else []
    if report_date(first("Governor's Action")):
        events.append((None, report_date(first("Governor's Action")), "Signed by the Governor"))
    if report_date(first("Effective Date")) and not vetoed:
        events.append((None, report_date(first("Effective Date")), "Effective date"))
    return events, vetoed


# Names ----
def squish(text):
    return re.sub(r"\s+", " ", text or "").strip()


def one_name(raw):
    """'Patton S.', 'S. Patton' and 'Patton, S.' to 'Patton, S'"""
    raw = squish(raw).strip(" .,-–—")
    first = re.fullmatch(r"([A-Z])\. ?([A-Z].+)", raw)
    last = re.fullmatch(r"(.+?),? ([A-Z])\.?", raw)
    if first:
        return f"{first[2]}, {first[1]}"
    if last:
        return f"{last[1]}, {last[2]}"
    full = re.fullmatch(r"(Randy|Robert|Ray|Dale|Ron) (\w+)", raw)
    return f"{full[2]}, {full[1]}" if full else raw


def listed_names(text):
    """Names from a running list such as 'DeWine, McGregor, J., and Patton, T.'"""
    text = re.sub(r",?\s+and\s+", ", ", re.sub(r"\.?\s*Co-?sponsors?:\s*", ", ", squish(text)))
    text = re.sub(r"\.?\s*-?\s*\b(Speaker|Representatives?|Senators?|Reps?\.|Sens?\.)\s+", ", ", " " + text)
    names = []
    for part in (x.strip(" -–—") for x in text.split(",")):
        if re.fullmatch(r"[A-Z]\.?", part) and names:
            names[-1] += " " + part
        elif part.strip(". "):
            names.append(part)
    return [one_name(x) for x in names if x not in ("et al", "et al.")]


# Roll calls ----
VOTE = re.compile(r"yeas\s+and\s+nays\s+were\s+taken\s+and\s+resulted\s*[-–—]+\s*yeas\s+(\d+),?\s*(?:and\s+)?nays\s+(\d+|none)", re.I)
PAGE_HEADER = re.compile(r"^\s*(\d+\s+)?(HOUSE|SENATE) JOURNAL,? +[A-Z]+DAY,.*$")


def one_side(text, word):
    """(names, printed count) of the members who voted in the affirmative or the negative"""
    table = re.search(rf"Those\s+who\s+voted\s+in\s+the\s+{word}\s+were:?\s*(?:Representatives?|Senators?)?\s*(.*?)[-–—]\s*(\d+)\s*\.", text, re.S)
    line = re.search(rf"voted\s+in\s+the\s+{word}\s*[-–—]\s*(\d+)\s*\.", text)
    if table and (not line or table.start() < line.start()):
        names = [one_name(x) for row in table[1].splitlines() for x in re.split(r"\s{2,}", row.strip()) if x]
        return names, int(table[2])
    if line:
        before = re.split(r"[-–—]\s*\d+\s*\.", text[:line.start()])[-1]
        start = re.search(r"\b(Representatives?|Senators?|Speaker)\b", before)
        return (listed_names(before[start.start():]) if start else []), int(line[1])
    return [], 0


def roll_call(text, yeas, nays):
    yea, yea_count = one_side(text, "affirmative")
    nay, nay_count = one_side(text, "negative")
    good = (len(yea), yea_count, len(nay), nay_count) == (yeas, yeas, nays, nays)
    names = yea + nay
    if not good or len(set(names)) != len(names) or any(len(x) > 22 or re.search(r"\d", x) for x in names):
        return []
    return [{"name": x, "response": "Yea"} for x in yea] + [{"name": x, "response": "Nay"} for x in nay]


# Journals ----
PREFIX = r"(?:(?:Am|Sub)\.?\s*)*"
MEASURE = re.compile(r"\b([HS])\.\s?(B|J\.\s?R|C\.\s?R|R)\.\s?(?:No\.)?\s*(\d+)(?=\s*[-–—]|,\s+pass|,\s+be\s+(?:passed|adopted)|,\s+(?:Representative|Senator)s?\s|,?\s+was\s+(?:passed|adopted))")
SECTION = re.compile(
    r"(?P<introduced>(?:bills?|joint resolutions?|resolutions?) (?:was|were) introduced|INTRODUCTION (?:AND FIRST CONSIDERATION )?OF (?:BILLS|JOINT|RESOLUTIONS))"
    r"|(?P<referred>considered (?:for )?the second time and referred|be referred to committee as recommended|RULES AND REFERENCE|BILLS FOR SECOND CONSIDERATION Representative \w+ reported)"
    r"|(?P<reported>to which was referred)"
    r"|(?P<third>BILLS FOR THIRD CONSIDERATION|taken up for (?:immediate )?consideration|CONSIDERATION OF (?:SENATE|HOUSE) AMENDMENTS)"
    r"|(?P<passed>has passed the following)"
    r"|(?P<concurred>has concurred in the passage of the following)"
    r"|(?P<amendments>has (?P<not1>not |refused to )?concur(?:red)? in the (?:Senate|House) amendments)"
    r"|(?P<insists>insists on its amendments)"
    r"|(?P<managers>(?:appointed as managers|members of the (?:House|Senate) to the Committee of Conference)[^.]{0,160}?)"
    r"|(?P<conference>has (?:agreed to|adopted) the report of the Committee of Conference)"
    r"|(?P<signed>(?:has )?signed the following)"
    r"|(?P<presented>presented to the Governor|delivered to the Governor)"
    r"|(?P<veto>veto)"
    r"|(?P<other>MOTIONS AND RESOLUTIONS|MESSAGE FROM THE|Message from the|REPORTS OF STANDING|was read and approved)")


def load_journals(assembly):
    journals = []
    for path in sorted(CACHE.glob(f"{assembly}_*.txt")):
        raw = path.read_text("utf-8", "replace")
        date = datetime.strptime(re.match(r"\s*([A-Z][a-z]+ \d{1,2}, \d{4})", raw)[1], "%B %d, %Y").strftime("%Y-%m-%d")
        chamber = "S" if raw.count("SENATE JOURNAL,") > raw.count("HOUSE JOURNAL,") else "H"
        text = "\n".join(x for x in raw.replace("\f", "\n").splitlines()[1:] if not PAGE_HEADER.match(x))
        journals.append({"date": date, "chamber": chamber, "file": path.stem, "text": text, "flat": squish(text)})
    return sorted(journals, key=lambda j: (j["date"], j["chamber"], j["file"]))


def kind_of(groups):
    return groups[0] + groups[1].replace(".", "").replace(" ", "").replace("\n", "")


def find_votes(journals):
    """Every recorded vote, tied to the measure named last before it"""
    votes = []
    for journal in journals:
        text = journal["text"]
        found = list(VOTE.finditer(text))
        measures = list(MEASURE.finditer(text))
        for i, vote in enumerate(found):
            named = [m for m in measures if m.start() < vote.start()]
            if not named:
                continue
            bill = named[-1]
            # the Senate names the bill inside the question: "Shall the bill, Sub. H. B. No. 312, pass?"
            since = max(bill.start() - 60, found[i - 1].end() if i > 0 else 0)
            between, before = squish(text[since:vote.start()]), squish(text[bill.end():vote.start()])
            # the title comes last, and a new order of business ends the bill: a vote after either is on something else
            if re.search(r"title(?: as)?(?: amended)? was agreed to|title so amended|REPORTS OF|MOTIONS AND|MESSAGE FROM|Message from|INTRODUCTION OF|appointments? by the Governor|BILLS FOR", before):
                continue
            end = found[i + 1].start() if i + 1 < len(found) else len(text)
            body = text[vote.end():min(end, vote.end() + 9000)]
            yeas, nays = int(vote[1]), 0 if vote[2].lower() == "none" else int(vote[2])
            questions = re.findall(r"question (?:being|recurring|recurred|reoccurring|then recurring)[^\"“]{0,40}[\"“]([^\"”?]{5,260})\?", between)
            named_here = re.search(r"[\"“](Shall the (?:bill|joint resolution)[^\"”?]{0,90})\?[\"”]?\s*$", between)
            if named_here:
                questions.append(named_here[1])
            motions = re.findall(r"(?:Representatives?|Senators?) [^.\"]{2,60}?\.? moved (to amend|that the (?:amendments?|motion|bill)[^.]{3,80}|to reconsider[^.]{0,120})", between)
            result = re.search(r"((?:So t|T)he (?:Senate concurred|House concurred|bill|amendments?|motion|Senate amendments?|House amendments?|report|emergency|resolution|section|joint resolution)\b[^.]{3,120})\.", squish(body))
            question = squish(questions[-1]) + "?" if questions else ""
            mover = re.findall(r"((?:Representative|Senator) [A-Z][\w'’-]+(?:,? [A-Z]\.)?) moved", between)
            if re.search(r"motion", question) and motions:
                question = ("Motion to table the amendment" if "laid on the table" in motions[-1] else f"Motion {motions[-1]}") + (f" ({mover[-1]})" if mover else "") + "."
            votes.append({"kind": kind_of(bill.groups()), "number": int(bill[3]), "chamber": journal["chamber"], "date": journal["date"], "file": journal["file"],
                          "description": squish(f"{question} {re.sub(r"^So t", "T", result[1]) + '.' if result else ''}"), "yeas": yeas, "nays": nays, "other": 0,
                          "roll_call": roll_call(body, yeas, nays), "position": vote.start()})
    return votes


CHAMBER = {"H": "House", "S": "Senate"}


def find_events(journals, kind, number):
    """History lines for one bill from the journals"""
    letters = r"\.\s?".join(kind) + r"\.\s?(?:No\.)?\s?"
    pattern = re.compile(rf"{PREFIX}\b{letters}{number}\b(?!\s*,? ?(?:of the )?1\d\dth)")
    events = []
    for journal in journals:
        flat, home = journal["flat"], journal["chamber"]
        for m in pattern.finditer(flat):
            after = flat[m.end():m.end() + 9000]
            section = None
            for section in SECTION.finditer(flat, max(0, m.start() - 60000), m.start() + 1):
                pass
            what = section.lastgroup if section else None
            what = "amendments" if what == "not1" else what
            following = MEASURE.search(after)
            own = after[:following.start()] if following else after
            committee = re.search(r"To the [Cc]ommittee? on ([A-Z][^.]*?)(?= (?:[HS]\. ?[BJCR]|Am\.|Sub\.|[A-Z][a-z]+ moved|The |Representative|Senator|RE:|[A-Z]{3,})|\.|$)", own)
            near = flat[max(0, m.start() - 420):m.start()]
            other = "S" if home == "H" else "H"
            if re.search(r"to which was (?:re-?)?referred,?\s*$", near):
                name = re.search(r"(?:standing|select) committee on (.+?),? to which was (?:re-?)?referred,?\s*$", near, re.I)
                result = re.search(r"reports? (?:it )?back.{0,120}?recommends? its (?:passage|adoption)|recommends? .{0,80}?(?:postponed|re-?referred)", after[:600])
                events.append((home, journal["date"], f"Reported by the committee on {name[1] if name else '?'}: {result[0] if result else 'report submitted'}"))
            elif what == "introduced":
                events.append((home, journal["date"], "Introduced"))
            elif committee and what in ("referred", "other", "reported"):
                events.append((home, journal["date"], f"Referred to the committee on {committee[1].strip()}"))
            elif what == "passed":
                events.append((other, journal["date"], "Passed (message received)"))
            elif what == "concurred":
                events.append((other, journal["date"], "Passed" + (" with amendments" if "concurrence of the" in own else "") + " (message received)"))
            elif what == "amendments":
                events.append((other, journal["date"], f"{'Refused to concur' if section['not1'] else 'Concurred'} in amendments (message received)"))
            elif what == "insists":
                events.append((other, journal["date"], "Insists on its amendments, asks for a committee of conference (message received)"))
            elif what == "conference":
                events.append((other, journal["date"], "Agreed to the conference committee report (message received)"))
            elif what == "signed":
                officer = re.findall(r"President of the Senate|Speaker of the House", flat[max(0, section.start() - 160):section.start()])
                signer = home if not officer else ("S" if officer[-1].startswith("President") else "H")
                events.append((signer, journal["date"], f"Signed by the {'President of the Senate' if signer == 'S' else 'Speaker of the House'}"))
            elif what == "presented":
                events.append((home, journal["date"], "Presented to the Governor"))
            elif what == "veto" and re.search(r"veto", flat[max(0, m.start() - 600):m.end() + 600], re.I):
                events.append((home, journal["date"], "Governor's veto message"))
    return events


# Bills ----
def write_json(folder, name, record):
    save(OUT / folder / f"{name}.json", json.dumps(record, indent=2, ensure_ascii=False).encode("utf-8"))


def same_bill(bill, versions, titles):
    """Sponsor, and most of the amended or enacted section numbers, against our text of the bill"""
    if not bill["text_file"]:  # no text held: title read by hand
        return True, True
    path = Path(bill["text_file"])
    text = squish(path.read_text("utf-8", "replace")[:8000]) if path.exists() else bill["text_start"]
    plain = lambda x: re.sub(r"[^a-z]", "", x.lower())
    sponsors = [plain(x["last_name"]) for x in versions[0]["sponsors"]]
    surname = plain(bill["sponsor"].split(",")[0]) if bill["sponsor"] else ""
    sponsor_ok = any(x == surname or (not surname and x in plain(text)) for x in sponsors)
    ours = set(re.findall(r"\b\d{3,4}\.\d+\b", text[:6000]))
    ours_words = set(re.findall(r"[a-z]{5,}", text.lower()))
    sections = [set(re.findall(r"\b\d{3,4}\.\d+\b", t)) for t in titles]
    words = [set(re.findall(r"[a-z]{5,}", t.lower())) for t in titles]
    text_ok = any(len(s & ours) >= max(1, len(s) * 0.6) for s in sections) or (not any(sections) and any(len(w & ours_words) >= 0.7 * len(w) for w in words if w))
    return sponsor_ok, text_ok


def full_name(person):
    return ", ".join(x for x in [squish(person["last_name"]), squish(person["first_name"])] if x)


def scrape_bill(bill, journals, votes):
    uuid = bill["uuid"]
    kind, number = re.fullmatch(r"(HJR|SJR|H|S)0*(\d+)", bill["bill_num"]).groups()
    kind = {"H": "HB", "S": "SB"}.get(kind, kind)
    assembly = 124 + (int(bill["term"][:4]) - 2001) // 2
    versions = documents(assembly, kind, number)
    if not versions:
        return {"uuid": uuid, "found": "FALSE", "note": "no documents on the legislature's site"}
    rows = status_report(assembly, kind, number)
    row = {"uuid": uuid, "found": "TRUE", "same_bill": "TRUE"}
    sponsor_ok, text_ok = same_bill(bill, versions, [v["long_title"] for v in versions])
    if not (sponsor_ok and text_ok):
        return row | {"same_bill": "NA", "note": f"cannot confirm the bill: sponsor {sponsor_ok}, text {text_ok}"}
    notes, events, own_votes = [], [], []
    senate_bill_125 = assembly == 125 and kind[0] == "S"
    if assembly == 124 or senate_bill_125:
        events = report_events(rows, "HS")
    else:
        events = find_events(journals[assembly], kind, number)
        own_votes = [v for v in votes[assembly] if (v["kind"], v["number"]) == (kind, int(number))]
        # the journals print plain "McGregor" for Jim McGregor until Ross McGregor joined the House on 5 October 2005
        for cast in (r for v in own_votes if v["chamber"] == "H" and v["date"] < "2005-10-05" for r in v["roll_call"] if r["name"] == "McGregor"):
            cast["name"] = "McGregor, J"
        if not events:
            notes.append("not in the journals")
        # the other chamber's messages repeat its journal, or the status report where its journals are missing
        events = [e for e in events if "(message received)" not in e[2]] + (report_events(rows, "S") if assembly == 125 else [])
    events = list(dict.fromkeys(events))
    for v in own_votes:
        passed = re.match(r"Shall the (?:bill|joint resolution)[^?]* (?:pass|be adopted)\?.*(?:bill|resolution)[^.]* (passed|adopted)\.", v["description"])
        events.append((v["chamber"], v["date"], f"{'Passed.' if passed else v['description']} Yeas {v['yeas']}, nays {v['nays']}"))
    order = {"Introduced": 0, "Referred": 1, "Reported": 2}
    events = sorted(events, key=lambda e: (e[1], order.get(e[2].split(" ")[0], 5 if "Signed" in e[2] else 3)))
    signed = [e for e in events if e[2].startswith("Signed by")]
    events = [e for e in events if e not in signed or e == next(x for x in signed if x[0] == e[0])]
    after, vetoed = governor_events(rows)
    events += after
    if vetoed:
        notes.append("vetoed; the status report gives no veto date")
    status = "Vetoed" if vetoed else ("Enacted" if any(e[2] == "Effective date" for e in after) else events[-1][2])
    # some late versions omit the cosponsors, so use the latest of those that list the most
    fullest = max(reversed(versions), key=lambda v: len(v["cosponsors"]))
    people = list(dict.fromkeys(full_name(x) for x in fullest["sponsors"]))
    people += list(dict.fromkeys(x for x in map(full_name, fullest["cosponsors"]) if x not in people))

    floor = {side for side in "HS" if report_date(rows.get("Passed 3rd Consideration", {}).get(side))}
    unseen = floor & ({124: {"H", "S"}, 125: {"S"}}.get(assembly, set()))
    covered = "none" if unseen and not own_votes else "member"
    if unseen:
        notes.append(f"floor votes not seen for {', '.join(sorted(CHAMBER[x] for x in unseen))}: no journals")
    missed = {x for x in floor - unseen if not any(v["chamber"] == x for v in own_votes)}
    if missed:
        notes.append(f"passed {sorted(missed)} but no roll call was found")

    ids = {"uuid": uuid, "state": "OH", "session": f"{assembly}th General Assembly", "state_bill_id": f"{kind} {number}"}
    title, url = squish(versions[-1]["short_title"]), REPORT.format(assembly, kind, number)
    write_json("bill_metadata", uuid, ids | {"title": title, "description": squish(versions[-1]["long_title"]), "status": status, "state_url": url, "votes_covered": covered})
    write_json("bill_history", uuid, ids | {"history": [{"date": d, "action": f"{CHAMBER[c]}: {a}" if c else a} for c, d, a in events]})
    write_json("sponsors", uuid, ids | {"sponsors": [{"sponsor_name": x, "sponsor_type": "sponsor" if i == 0 else "cosponsor"} for i, x in enumerate(people)]})
    for i, v in enumerate(own_votes, 1):
        fields = ["chamber", "date", "description", "yeas", "nays", "other", "roll_call"]
        write_json("votes", f"{uuid}_{v['date'].replace('-', '')}_{i}", ids | {f: v[f] for f in fields})
    return row | {"page_title": title, "status": status, "sponsors": len(people), "actions": len(events), "votes": len(own_votes),
                  "member_votes": sum(len(v["roll_call"]) > 0 for v in own_votes), "note": "; ".join(notes)}


# Run ----
if __name__ == "__main__":
    for assembly in HARVESTS:
        fetch_journals(assembly)
    journals = {a: load_journals(a) for a in HARVESTS}
    votes = {a: find_votes(journals[a]) for a in HARVESTS}
    with open(OUT / "OH_bills_to_process.csv", encoding="utf-8") as f:
        bills = list(csv.DictReader(f))
    log = [scrape_bill(bill, journals, votes) for bill in bills]
    for row in log:
        print({k: v if k != "page_title" else (v or "")[:60] for k, v in row.items()}, flush=True)
    fields = ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"]
    with open(OUT / "OH_scrape_log.csv", "w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(f, fields, restval="NA")
        writer.writeheader()
        writer.writerows(log)
