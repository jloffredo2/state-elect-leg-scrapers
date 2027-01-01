##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build OR bill records (metadata, history, sponsors, votes), 2001-2010
## Date: December 2026
## Author: Joe Loffredo
##################################################

# 2007-2010: the legislature's OData API. 2005: the measure histories printed in the 2005 House Journal (both chambers).
# 2001: House Journal only. 2003: Senate Journal only. The other chamber's journal is not online for those two years.
# Oregon prints the names of everyone who did not vote aye. Ayes are the rest of the seated members, and the list is
# kept only when that remainder equals the printed aye count.
# Downloads are cached in OR/intermediate, so a rerun only fetches what is missing. Needs curl and pdftotext.
# Usage (from the repo root): python3 OR/code/scrape_bills.py

import csv
import html
import json
import os
import re
import subprocess
import time
from collections import Counter, defaultdict
from datetime import datetime
from urllib.parse import quote

csv.field_size_limit(10**9)
# BILL_FOLDER=OR/output_missing runs the bill list in that folder and writes there
OUT = os.environ.get("BILL_FOLDER", "OR/output")
CACHE = "OR/intermediate"
API = "https://api.oregonlegislature.gov/odata/ODataService.svc/"
SITE = "https://www.oregonlegislature.gov/"
PDFS = {
    "2001_H": "chief-clerk/Documents/chiefclerk_2001finaljournal.pdf",
    "2003_S": "secretary-of-senate/Documents/2003_04_final_journal.pdf",
    "2005_H": "chief-clerk/Documents/2005_RegularSession.pdf",
    "2001_summary": "citizen_engagement/Reports/2001SummaryOfLegislation.pdf",
    "2003_summary": "citizen_engagement/Reports/2003SummaryOfLegislation.pdf",
}
SESSIONS = {"2007": "2007R1", "2008": "2008S1", "2009": "2009R1", "2010": "2010S1"}
# Enacted bills missing from the chapter tables in the session summaries
LAW_CHAPTERS = {"OR2001S747": 721, "OR2001S777": 331, "OR2003H3304": 596}
TYPES = {"B": "Bill", "JR": "Joint Resolution", "JM": "Joint Memorial"}
KIND = r"(?:HB|SB|HJR|SJR|HCR|SCR|HJM|SJM|HM|SM|HR|SR)"

# Seated members, from the rolls in the journals; replacements are dated in members_on()
HOUSE_2001 = """Ackerman, Backlund, Barnhart, Bates, Beck, Brown, Butler, Carlson, Close, Devlin, Doyle, Gardner, Garrard,
Hansen, Hass, Hayden, Hill, Hopson, Jenson, Johnson, Kafoury, King, Knopp, Krieger, Kropf, Krummel, Kruse, Lee, Leonard,
Lowe, March, Merkley, Minnis, Monnes Anderson, Morgan, Morrisette, Nelson, Nolan, Patridge, Ringo, Rosenbaum, Schrader,
Shetterly, Simmons, Smith~G, Smith~P, Smith~T, Starr, Tomei, Verger, Walker~C, Walker~V, Westlund, Williams, Wilson,
Winters, Wirth, Witt, Zauner"""
SENATE_2003 = """Atkinson, Beyer, Brown, Burdick, Carter, Corcoran, Courtney, Deckert, Devlin, Dukes, Ferrioli, Fisher,
George, Gordly, Hannon, Harper, Messerle, Metsger, Minnis, Morrisette, Morse, Nelson, Ringo, Schrader, Shields, Starr~B,
Starr~C, Walker, Winters"""
HOUSE_2005 = """Ackerman, Anderson, Avakian, Barker, Barnhart, Berger, Beyer, Boone, Boquist, Brown, Bruun, Buckley,
Burley, Butler, Dallum, Dalto, Dingfelder, Esquivel, Farr, Flores, Galizio, Garrard, Gilman, Greenlick, Hanna, Hansen,
Hass, Holvey, Hunt, Jenson, Kitts, Komp, Krieger, Kropf, Krummel, Lim, Macpherson, March, Merkley, Minnis, Morgan,
Nelson, Nolan, Olson, Richardson, Riley, Roblan, Rosenbaum, Schaufler, Scott, Shields, Smith~G, Smith~P, Sumner,
Thatcher, Tomei, Whisnant, Wirth"""
SENATE_2005 = """Atkinson, Bates, Beyer, Brown, Burdick, Carter, Courtney, Deckert, Devlin, Ferrioli, George, Gordly,
Kruse, Metsger, Monnes Anderson, Morrisette, Morse, Nelson, Prozanski, Ringo, Schrader, Shields, Starr~B, Starr~C,
Verger, Walker, Westlund, Whitsett, Winters"""


def members_on(chamber, date):
    year = date[:4]
    if year == "2001" and chamber == "H":
        roll = HOUSE_2001
        if date <= "2001-03-15":
            roll += ", Bowman"
        if date >= "2001-04-06":
            roll += ", Dingfelder"
    elif year == "2003" and chamber == "S":
        roll = SENATE_2003
        if date <= "2003-07-31":
            roll += ", Clarno"
        if date >= "2003-08-11":
            roll += ", Westlund"
    elif year == "2005" and chamber == "H":
        roll = HOUSE_2005
        roll += ", Johnson" if date < "2005-01-20" else ", Witt" if date >= "2005-02-04" else ""
        roll += ", Doyle" if date < "2005-02-01" else ", Cameron" if date >= "2005-02-17" else ""
    elif year == "2005" and chamber == "S":
        roll = SENATE_2005 + (", Johnson" if date >= "2005-01-20" else ", Dukes")
    else:
        return []
    return [re.sub(r"\s+", " ", n.strip()) for n in roll.split(",")]


# Downloads ---------------------------------------------------------------
def fetch(url, path):
    if not os.path.exists(path):
        os.makedirs(os.path.dirname(path), exist_ok=True)
        subprocess.run(["curl", "-sSf", "-m", "300", "--retry", "4", "--retry-delay", "10", "-A", "Mozilla/5.0", url, "-o", path + ".part"], check=True)
        os.replace(path + ".part", path)
        time.sleep(0.6)
    return path


def api(entity, session, prefix, number):
    query = quote(f"SessionKey eq '{session}' and MeasurePrefix eq '{prefix}' and MeasureNumber eq {number}")
    path = fetch(f"{API}{entity}?$format=json&$filter={query}", f"{CACHE}/api/{session}_{prefix}{number}_{entity}.json")
    with open(path) as f:
        page = json.load(f)
    if "odata.nextLink" in page:
        raise RuntimeError("paged API answer: " + path)
    return page["value"]


def pdf_text(name):
    pdf = fetch(SITE + PDFS[name], f"{CACHE}/journals/{name}.pdf")
    text = pdf.replace(".pdf", ".raw.txt")
    if not os.path.exists(text):
        subprocess.run(["pdftotext", "-raw", pdf, text], check=True, stderr=subprocess.DEVNULL)
    with open(text, errors="replace") as f:
        return f.read()


def enrolled_dates(year, prefix, number):
    """Passage dates printed at the foot of the enrolled bill; empty when there is no enrolled copy"""
    name = f"{year}_E{prefix}{number}"
    path = f"{CACHE}/enrolled/{name}"
    os.makedirs(f"{CACHE}/enrolled", exist_ok=True)
    if not os.path.exists(path + ".pdf") and not os.path.exists(path + ".none"):
        got = subprocess.run(["curl", "-sS", "-m", "120", "--retry", "3", "-A", "Mozilla/5.0", "-w", "%{http_code}", "-o", path + ".part",
                              f"{SITE}bills_laws/archivebills/{name}.pdf"], capture_output=True, text=True, check=True).stdout
        time.sleep(0.6)
        if got not in ("200", "404"):
            raise RuntimeError(f"{name}: HTTP {got}")
        os.replace(path + ".part", path + (".pdf" if got == "200" else ".none"))
    if os.path.exists(path + ".none"):
        return []
    text = subprocess.run(["pdftotext", "-layout", path + ".pdf", "-"], capture_output=True, check=True).stdout.decode(errors="replace")
    found = re.findall(r"(Passed|Repassed|Adopted|Readopted) by (House|Senate) ([A-Z][a-z]+ \d+, 20\d\d)", text)
    return [(datetime.strptime(d, "%B %d, %Y").strftime("%Y-%m-%d"), house, f"{verb} by {house} (enrolled bill)") for verb, house, d in found]


def oregon_law(year, chapter, key):
    """Approval printed at the end of the chapter in Oregon Laws"""
    path = f"{CACHE}/enrolled/{year}_chapter{chapter}.html"
    if not os.path.exists(path):
        for name in (f"{year}orLaw{chapter:04d}ses.html", f"{year}orLaw{chapter:04d}.html"):
            got = subprocess.run(["curl", "-sS", "-m", "120", "--retry", "3", "-A", "Mozilla/5.0", "-w", "%{http_code}", "-o", path + ".part",
                                  f"{SITE}bills_laws/lawsstatutes/{name}"], capture_output=True, text=True, check=True).stdout
            time.sleep(0.6)
            if got == "200":
                os.replace(path + ".part", path)
                break
    with open(path, errors="replace") as f:
        text = re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", f.read())))
    signed = re.search(r"Approved by the Governor ([A-Z][a-z]+ \d+, 20\d\d)", text)
    if not re.search(rf"AN ACT\s+{key}\b", text) or not signed:
        raise RuntimeError(f"chapter {chapter} of {year} is not {key}")
    return {"date": datetime.strptime(signed[1], "%B %d, %Y").strftime("%Y-%m-%d"), "action": f"Governor signed; Chapter {chapter}, {year} Laws"}


# Names and votes ---------------------------------------------------------
def short_name(x):
    """Surname, with an initial as SURNAME~I"""
    x = re.sub(r"^(Rep|Sen)\b\.?\s*", "", re.sub(r"\s+", " ", x).strip())
    x = re.sub(r"^(Speaker|President)\s+(?=[A-Z])", "", x)
    x = re.sub(r"^([A-Z]) ([A-Z]{2}.*)$", r"\2~\1", x)
    return re.sub(r",? ([A-Z])\.*$", r"~\1", x).strip()


def out_name(x):
    return x.replace("~", ", ").upper()


TALLY_START = re.compile(r"(?:vote (?:was|being):?\s*)?\b((?:Yeas|Ayes),?\s*\d+.*)", re.I | re.S)
GROUP = re.compile(
    r"\s*(Yeas|Ayes|Nays|Absent|Excused for business of the (?:House|Senate)|Excused|Attending legislative business)"
    r",?\s*(\d+)\s*", re.I)
RESPONSES = {"yeas": "Yea", "ayes": "Yea", "nays": "Nay", "absent": "Absent"}


def parse_tally(text):
    """Groups of (response, printed count, names); None when a group's names do not match its count"""
    start = TALLY_START.search(re.sub(r"\s+", " ", text))
    if not start:
        return None
    rest, groups, good = start[1], [], True
    while True:
        m = GROUP.match(rest)
        if not m:
            break
        label, count, rest = RESPONSES.get(m[1].lower(), "Excused"), int(m[2]), rest[m.end():]
        names = []
        dash = re.match(r"(?:[–—]|--?)\s*", rest)
        if dash:
            rest = rest[dash.end():]
            listed = re.match(r"(.*?)(?=;|\.\s+(?:Bill|Motion|Resolution|Memorial|Report|Committee|Call|Vote|By|[A-Z][a-z]+ [a-z])|\.?\s*$)", rest)
            names = re.sub(r",\s*([A-Z])\b\.?", r"~\1", listed[1])
            names = [short_name(n) for n in re.split(r",", names) if n.strip(" .")]
            names = [n.rstrip(" .") for n in names]
            rest = rest[listed.end():]
        groups.append((label, count, names))
        if label != "Yea" and len(names) != count:
            good = False
        more = re.match(r"\s*;", rest)
        if not more:
            break
        rest = rest[more.end():]
    return {"groups": groups, "good": good}


def make_vote(chamber, date, description, tally, keep_names=True):
    counts = Counter()
    for label, count, _ in tally["groups"]:
        counts[label] += count
    roll, seats = [], members_on(chamber, date)
    named = [(n, label) for label, _, names in tally["groups"] for n in names]
    absent_from_roll = [n for n, _ in named if n not in seats]
    ayes = [n for n in seats if n not in {m for m, _ in named}]
    if keep_names and tally["good"] and not absent_from_roll and len(ayes) == counts["Yea"] and len(named) == len({n for n, _ in named}):
        roll = [{"name": out_name(n), "response": "Yea"} for n in ayes] + [{"name": out_name(n), "response": r} for n, r in named]
    description = re.sub(r"[,;.]? [Tt]he\. ", ". ", description)  # left over from "the vote was"
    return {"chamber": chamber, "date": date, "description": description, "yeas": counts["Yea"], "nays": counts["Nay"],
            "other": sum(counts.values()) - counts["Yea"] - counts["Nay"], "roll_call": roll}


# 2007-2010: API ----------------------------------------------------------
API_RESPONSE = {"aye": "Yea", "nay": "Nay", "absent": "Absent", "excused": "Excused", "excused for business": "Excused",
                "attending legislative business": "Excused", "excused for business of the house": "Excused"}


def from_api(bill):
    session = SESSIONS[bill["year"]]
    prefix, number = bill["key"].split()
    measure = api("Measures", session, prefix, number)
    if not measure:
        return None
    measure = measure[0]
    presiding = {"2007R1": "Merkley", "2008S1": "Merkley", "2009R1": "Hunt", "2010S1": "Hunt"}[session]
    clean = lambda x: presiding if x.strip() == "Rep Mr. Speaker" else short_name(x)
    actions = sorted(api("MeasureHistoryActions", session, prefix, number), key=lambda a: (a["ActionDate"][:10], a["MeasureHistoryId"]))
    members = defaultdict(list)
    for v in api("MeasureVotes", session, prefix, number):
        members[v["MeasureHistoryId"]].append(v)
    history, votes, notes = [], [], []
    for a in actions:
        text = re.sub(r"\s+", " ", a["ActionText"] or "").strip()
        if a["VoteText"]:
            text += " " + a["VoteText"].strip()
        history.append({"date": a["ActionDate"][:10], "action": {"H": "House: ", "S": "Senate: "}.get(a["Chamber"], "") + text})
        tally = parse_tally(a["VoteText"] or "")
        rows = members.pop(a["MeasureHistoryId"], [])
        if not tally:
            if rows:
                notes.append("member votes without a tally on " + a["ActionDate"][:10])
            continue
        vote = make_vote(a["Chamber"], a["ActionDate"][:10], re.sub(r"\s+", " ", a["ActionText"]).strip(), tally)
        roll = [{"name": out_name(clean(r["VoteName"])), "response": API_RESPONSE[r["Vote"].strip().lower()]} for r in rows]
        found = Counter(r["response"] for r in roll)
        if found["Yea"] == vote["yeas"] and found["Nay"] == vote["nays"] and len({r["name"] for r in roll}) == len(roll):
            vote["roll_call"] = roll
        else:
            notes.append(f"{vote['chamber']} vote {vote['date']}: member list does not match the tally, tally only")
        votes.append(vote)
    if members:
        notes.append("member votes not tied to a history action")
    agenda = {i["CommitteeAgendaItemId"]: i for i in api("CommitteeAgendaItems", session, prefix, number)}
    committee = defaultdict(list)
    for v in api("CommitteeVotes", session, prefix, number):
        committee[(v["MeetingDate"][:10], v["CommitteeCode"], v["CommitteeReportId"], v["CommitteeAgendaItemId"])].append(v)
    for (date, code, _, item), rows in sorted(committee.items(), key=lambda x: str(x[0])):
        roll = [{"name": out_name(clean(r["VoteName"])), "response": API_RESPONSE[r["Meaning"].strip().lower()]} for r in rows]
        if code[0] not in "HS" or len({r["name"] for r in roll}) != len(roll):
            notes.append(f"committee vote {code} {date} left out: joint committee or repeated names")
            continue
        found = Counter(r["response"] for r in roll)
        votes.append({"chamber": code[0], "date": date, "description": f"Committee {code}: {(agenda.get(item) or {}).get('Action') or 'vote'}",
                      "yeas": found["Yea"], "nays": found["Nay"], "other": len(roll) - found["Yea"] - found["Nay"], "roll_call": roll})
    sponsors = []
    for s in sorted(api("MeasureSponsors", session, prefix, number), key=lambda s: (s["SponsorLevel"] != "Chief", int(s["PrintOrder"] or 0))):
        if s["SponsorType"] == "Member":
            sponsors.append({"sponsor_name": out_name(clean(s["LegislatoreCode"])), "sponsor_type": "sponsor" if s["SponsorLevel"] == "Chief" else "cosponsor",
                             "chamber": "S" if s["LegislatoreCode"].startswith("Sen") else "H"})
        elif s["SponsorType"] == "Committee":
            sponsors.append({"sponsor_name": committee_names.get((session, s["CommitteeCode"]), s["CommitteeCode"]), "sponsor_type": "committee"})
    if sponsors and not any(s["sponsor_type"] in ("sponsor", "committee") for s in sponsors):
        sponsors[0]["sponsor_type"] = "sponsor"
    return {"session": session, "title": measure["RelatingTo"] or measure["CatchLine"], "description": measure["CatchLine"],
            "url": f"https://olis.oregonlegislature.gov/liz/{session}/Measures/Overview/{prefix}{number}",
            "history": history, "sponsors": sponsors, "votes": votes, "covered": "member", "notes": notes}


def load_committees():
    names = {}
    for session in SESSIONS.values():
        path = fetch(f"{API}Committees?$format=json&$filter=" + quote(f"SessionKey eq '{session}'"), f"{CACHE}/api/{session}_committees.json")
        with open(path) as f:
            for c in json.load(f)["value"]:
                names[(session, c["CommitteeCode"])] = ("House " if c["CommitteeCode"][0] == "H" else "Senate ") + "Committee on " + c["CommitteeName"]
    return names


# Sponsor lines, as printed on the bill and in the 2005 histories ----------
def parse_sponsors(text):
    text = re.sub(r"\s+", " ", re.sub(r"\((?:at|by) the request of.*?\)(?=[;,.\s]|$)", "", re.sub(r"\s+", " ", text), flags=re.I)).strip(" .;")
    out = []
    committee = re.match(r"(?:(HOUSE|SENATE|JOINT) )?(?:INTERIM )?(?:SPECIAL )?COMMITTEE ON (.*)", text)
    if committee:
        name = re.split(r"\s+\(|;", committee[2])[0].strip()
        return [{"sponsor_name": "COMMITTEE ON " + name, "sponsor_type": "committee"}]
    chamber = None
    for i, part in enumerate(text.split(";")):
        part = re.sub(r"\b(Representatives?|Senators?)\b", r",\1,", part)
        for n in part.split(","):
            if re.fullmatch(r"Representatives?|Senators?", n):
                chamber = "H" if n[0] == "R" else "S"
                continue
            n = re.sub(r"\(.*", "", n).strip(" .")
            if re.fullmatch(r"(?:[A-Z] )?[A-Z][A-Z'’a-z]*(?:[ -][A-Z]{2,})*", n) and n.upper() == n:
                out.append({"sponsor_name": out_name(short_name(n)), "sponsor_type": "sponsor" if i == 0 else "cosponsor", "chamber": chamber})
    return out


# 2005: histories in the House Journal -------------------------------------
def load_2005():
    pages = pdf_text("2005_H").split("\f")
    body = "\n".join(re.sub(r"^.*(?:HOUSE|SENATE) MEASURES.*\n", "", p) for p in pages if re.match(r"(?:[HS]-\d+ )?(?:HOUSE|SENATE) MEASURES", p))
    starts = list(re.finditer(r"^(" + KIND + r") ?(\d+) (?=By |Ordered |Printed |Introduced |\()", body, re.M))
    return {f"{m[1]} {m[2]}": body[m.end():(starts[i + 1].start() if i + 1 < len(starts) else None)] for i, m in enumerate(starts)}


def from_2005(bill):
    entry = histories_2005.get(bill["key"])
    if not entry:
        return None
    first = re.search(r"^\d+-\d+\([HS]\) ", entry, re.M)
    head = re.sub(r"\s+", " ", entry[:first.start()])
    by, _, title = head.partition(" -- ")
    lines, chamber, date, events = entry[first.start():].split("\n"), None, None, []
    for i, line in enumerate(lines):
        m = re.match(r"(\d+)-(\d+)(?:\(([HS])\))? (.*)", line)
        open_line = events and not re.search(r"\.\)?$", events[-1][2])
        if m and int(m[1]) <= 12 and not (open_line and m[4].startswith("Calendar")):
            chamber = m[3] or chamber
            date = f"2005-{int(m[1]):02d}-{int(m[2]):02d}"
            line = m[4]
            events.append([date, chamber, line])
        elif re.match(r"(Ayes, \d|Chapter \d)", line):
            events.append([date, chamber, line])
        elif open_line:
            events[-1][2] += " " + line
        elif events and re.match(r"Ayes, ", events[-1][2]) and re.search(r"\b(Smith|Starr) [GPBC]\.$|[;,]$", events[-1][2]) and re.match(r"[A-Z][a-z]+[,;.]", line):
            events[-1][2] += " " + line
        elif events and re.search(r"-Eng\.$|\bGov’t\.$", events[-1][2]) and re.match(r"bill\b|and |Measure", line):
            events[-1][2] += " " + line
        elif events and re.search(r"\b[A-Z]\.$", events[-1][2]) and re.match(r"(House |Senate )?conferees|appointed", line):
            events[-1][2] += " " + line
        elif ACTION_2005.match(line):
            events.append([date, chamber, line])
        else:
            break
    summary = re.sub(r"\s+", " ", " ".join(lines[i:])).strip()
    history, votes, notes = [], [], []
    for d, c, text in events:
        if text.startswith("Ayes, ") and history:
            described = re.sub(r"^(House|Senate): ", "", history[-1]["action"])
            history[-1]["action"] += " " + text
            vote = make_vote(c, d, described, parse_tally(text))
            if not vote["roll_call"]:
                notes.append(f"{c} vote {d}: names do not add up to the tally, tally only")
            votes.append(vote)
        else:
            history.append({"date": d, "action": {"H": "House: ", "S": "Senate: "}[c] + text})
    return {"session": "2005 Regular Session", "title": title.strip(), "description": summary, "url": SITE + PDFS["2005_H"],
            "history": history, "sponsors": parse_sponsors(re.sub(r"^By ", "", by)) if by.startswith("By ") else [], "votes": votes,
            "covered": "member", "notes": notes}


ACTION_2005 = re.compile(
    r"(First|Second|Third|Final) reading|Read |Referred|Rereferred|Re-referred|Recommendation|Without recommendation|Public Hearing|Work Session|Rules suspended|"
    r"Subsequent referral|Assigned|Returned|\(?Amendments distributed|Made a|Carried over|Taken from|Motion|Vote |Passed|Failed|Repassed|Adopted|Minority|"
    r"Committee Report|Conference|House |Senate |Speaker |President |Governor |Representatives? |Senators? |Filed|Effective|Chapter|Rescind|Rescission|"
    r"Withdrawn|Potential conflict|Declared|In committee|Tabled|Laid|On |Bill |Resolution |Call |Moved|Informational|Possible|Placed|Chief Sponsor|Introduction|Point of|Fiscal|Revenue|Reconsider")


# 2001 and 2003: journal entries -------------------------------------------
def expand(header):
    """HB 2001, 2002, SB 5 -> the three measures"""
    out, kind = [], None
    for k, n in re.findall(r"(" + KIND + r")?\s*,?\s*(\d+)", header):
        kind = k or kind
        out.append(f"{kind} {n}")
    return out


def split_entry(text):
    """Measures and action of an entry; None when what comes before the dash is more than a list of measures"""
    parts = re.split(r"\s*(?:[–—]|--)\s*", text, maxsplit=1)
    if len(parts) < 2:
        return None
    header = re.sub(r"\([A-Z]-Engrossed\)|\b[A-Z]-Eng\b\.?", "", parts[0])
    if re.sub(KIND + r"|[\s\d,;]", "", header):
        return None
    return expand(header), parts[1]


def journal_entries(name):
    text = pdf_text(name)
    text = re.sub(r"(?:HJ|SJ)-\d+\s*(?:House Journal|SENATE JOURNAL)", "\n", text)
    text = re.sub(r"(?:House Journal|SENATE JOURNAL)\s*(?:HJ|SJ)-\d+", "\n", text).replace("\f", "\n")
    date, current, raw = None, None, []
    for line in text.split("\n"):
        day = re.match(r"(?:Sun|Mon|Tues|Wednes|Thurs|Fri|Satur)day, ([A-Z][a-z]+ \d+, 20\d\d)\s*[-–—]", line)
        if day:
            date, current = datetime.strptime(day[1], "%B %d, %Y").strftime("%Y-%m-%d"), None
            continue
        referral = re.match(r"(" + KIND + r" \d+) ([A-Z][a-z].*)$", line)
        if referral and not re.search(r"[–—]|--", line):
            raw.append([date, referral[1] + " -- Referred to " + referral[2]])
            current = None
        elif re.match(KIND + r" \d+", line):
            if current and not re.search(r"[–—]|--", current[1]):
                current[1] += " " + line
            else:
                current = [date, line]
                raw.append(current)
        elif current:
            current[1] += "\n" + line
    entries = defaultdict(list)
    for date, text in raw:
        entry = split_entry(text)
        if entry and date:
            for key in dict.fromkeys(entry[0]):
                entries[key].append((date, entry[1], len(entry[0])))
    return entries


VOTE_PHRASE = re.compile(r"vote (?:was|being):", re.I)


def clean_action(text, number):
    """The entry up to its result or the end of its paragraph"""
    flat = re.sub(r"\s+", " ", text).strip()
    if VOTE_PHRASE.search(flat):
        phrase = VOTE_PHRASE.search(flat)
        end = re.search(r"\b(?:Bill|Motion|Resolution|Memorial|Committee Report|Report) (?:re)?(?:passed|failed|adopted|carried)\.", flat[phrase.end():])
        return flat[:phrase.end() + end.end()] if end else flat[:phrase.end() + 400]
    listed = re.search(r"to the following committees?: (.*)", flat)
    if listed:
        for clause in listed[1].split(";"):
            m = re.match(r"\s*([\d, ]+?)\s*[–—-]+\s*(.*)", clause)
            if m and number in re.findall(r"\d+", m[1]):
                return "Referred to " + m[2].rstrip(". ").split(". ")[0] + "."
        return "Referred to committee."
    paragraph = re.match(r"(.*?\.)[ ]*(?:\n|$)", text, re.S)
    return re.sub(r"\s+", " ", paragraph[1] if paragraph else flat[:300]).strip()


def from_journal(bill):
    year = bill["year"]
    chamber, word = ("H", "House") if year == "2001" else ("S", "Senate")
    name = f"{year}_{chamber}"
    own = bill["key"][0] == chamber
    entries = journals[name].get(bill["key"], [])
    prefix, number = bill["key"].split()
    history, votes, notes = [], [], []
    changed = {d for d, text, _ in entries if re.search(r"change (?:his|her) vote|to be recorded as voting", re.sub(r"\s+", " ", text))}
    for date, text, size in entries:
        action = clean_action(text, number)
        history.append({"date": date, "action": f"{word}: {action}"})
        phrase = VOTE_PHRASE.search(action)
        if phrase and size == 1:
            described = action[:phrase.end() - len(phrase[0])].strip(" ,;.")
            result = re.search(r"(?:Bill|Motion|Resolution|Memorial|Committee Report|Report) (?:re)?(?:passed|failed|adopted|carried)\.$", action)
            described += ". " + result[0] if result else ""
            vote = make_vote(chamber, date, described, parse_tally(action[phrase.start():]), keep_names=date not in changed)
            if date in changed:
                vote["description"] += " (members changed votes after this count)"
                notes.append(f"{chamber} vote {date}: members changed votes after the printed count, tally only")
            elif not vote["roll_call"]:
                notes.append(f"{chamber} vote {date}: names do not add up to the tally, tally only")
            votes.append(vote)
        elif phrase:
            notes.append(f"vote on several measures at once on {date}, left out")
    chapter = chapters[year].get(bill["key"])
    other = "Senate" if chamber == "H" else "House"
    if chapter and chapter != "Veto":
        action = f"Chapter {chapter}, {year} Laws" if chapter.isdigit() else chapter
        history.append({"date": None, "action": f"{action} ({year} Summary of Legislation)"})
    elif chapter == "Veto":
        history.append({"date": None, "action": f"Vetoed ({year} Summary of Legislation)"})
    if bill["uuid"] in LAW_CHAPTERS:
        history.append(oregon_law(year, LAW_CHAPTERS[bill["uuid"]], bill["key"]))
    notes.append(f"{other} Journal not online: {other} actions and votes missing")
    for date, house, action in enrolled_dates(year, prefix, number):
        if house == other:
            history.append({"date": date, "action": f"{other}: {action}"})
    history.sort(key=lambda h: h["date"] or "9999")
    if history and history[-1]["action"].endswith("signed.") or any("enrolled bill" in h["action"] for h in history):
        if final_status(history) not in ("Enacted", "Vetoed"):
            notes.append("passed both chambers; the governor's action is not in these sources")
    title = re.search(r"\b(Relating to .*?)(?:[.;]| Be It Enacted| Be It Resolved| Whereas)", bill["text"])
    summary = re.search(r"essential features of the measure(?: as introduced)?\.\s*(.*?)(?= NOTE:| A BILL FOR| JOINT RESOLUTION| JOINT MEMORIAL| Be It )", bill["text"])
    sponsor = re.search(r"(?:Sponsored by|Introduced and printed pursuant|Ordered printed|Printed pursuant)(.*?) SUMMARY", bill["text"])
    sponsors = parse_sponsors(sponsor[1]) if sponsor and sponsor[0].startswith("Sponsored by") else []
    description = summary[1].strip()[:1500] if summary else None
    return {"session": f"{year} Regular Session", "title": title[1].strip() if title else re.split(r"(?<=\.) ", description or "")[0], "description": description,
            "url": SITE + PDFS[name], "history": history, "sponsors": sponsors, "votes": votes,
            "covered": "member" if votes or own else "none", "notes": notes}


def load_chapters(year):
    """Chapter numbers and vetoes from the tables at the back of the Summary of Legislation"""
    text, out = pdf_text(f"{year}_summary"), {}
    # a second table with the same look lists page numbers
    start = text.index("This index identifies")
    end = re.compile(r"Measure (?:Number )?Index").search(text, start)
    for m in re.finditer(r"^(" + KIND + r" \d+) ?\.{5,} ?(\d+|Veto|Filed with SOS [\d/]+)(?=\s|20\d\d Summary)", text[start:end.start() if end else None], re.M):
        out.setdefault(m[1], m[2])
    return out


# Write one bill ------------------------------------------------------------
def final_status(history):
    text = " | ".join(h["action"] for h in history)
    if re.search(r"Chapter \d+|Governor signed|announcing he signed|filed with (?:SOS|(?:the )?Secretary of State)|became law without", text, re.I):
        return "Enacted"
    if re.search(r"veto", text, re.I):
        return "Vetoed"
    return history[-1]["action"] if history else None


def write(folder, name, ids, body):
    path = f"{OUT}/{folder}/{name}.json"
    with open(path + ".part", "w") as f:
        json.dump({**ids, **body}, f, indent=2, ensure_ascii=False)
    os.replace(path + ".part", path)


def main():
    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        os.makedirs(f"{OUT}/{folder}", exist_ok=True)
    with open(f"{OUT}/OR_bills_to_process.csv") as f:
        bills = list(csv.DictReader(f))
    log, produced = [], set()
    for bill in bills:
        m = re.match(r"([HS])(JR|JM)?R?(\d+)$", bill["uuid"][6:])
        kind = m[2] or "B"
        bill["key"] = f"{m[1]}{kind} {m[3]}"
        text = bill["text_start"]
        if os.path.exists(bill["text_file"]):
            with open(bill["text_file"], errors="replace") as f:
                text = re.sub(r"<[^>]+>", " ", f.read())
        bill["text"] = re.sub(r"\s+", " ", text)
        printed = f"{'House' if m[1] == 'H' else 'Senate'} {TYPES[kind]} {m[3]}"
        same = bool(re.search(rf"{bill['year']}\s+(?:Regular|Special).{{0,200}}{printed}\b", bill["text"][:3000], re.I))
        record = from_api(bill) if bill["year"] in SESSIONS else from_2005(bill) if bill["year"] == "2005" else from_journal(bill)
        row = {"uuid": bill["uuid"], "found": "TRUE" if record else "FALSE", "same_bill": "", "page_title": "", "status": "", "sponsors": "", "actions": "", "votes": "", "member_votes": "", "note": ""}
        log.append(row)
        if not record:
            continue
        row["page_title"] = record["title"]
        row["note"] = "; ".join(record["notes"])
        if not bill["text_file"]:  # no text held: title read by hand
            same = bool(record["title"])
        if not same:
            row["note"] = "our text does not carry this number and session; " + row["note"]
            continue
        row["same_bill"] = "TRUE"
        ids = {"uuid": bill["uuid"], "state": "OR", "session": record["session"], "state_bill_id": bill["key"].replace(" ", "")}
        status = final_status(record["history"])
        if not record["history"]:
            reached, origin = ("House", "Senate") if bill["key"][0] == "S" else ("Senate", "House")
            status = f"Not in the {reached} Journal, so it did not pass the {origin}; {origin} actions unknown"
        write("bill_metadata", bill["uuid"], ids, {"title": record["title"], "description": record["description"], "status": status, "state_url": record["url"], "votes_covered": record["covered"]})
        write("bill_history", bill["uuid"], ids, {"history": record["history"]})
        write("sponsors", bill["uuid"], ids, {"sponsors": record["sponsors"]})
        for i, vote in enumerate(sorted(record["votes"], key=lambda v: v["date"]), 1):
            name = f"{bill['uuid']}_{vote['date'].replace('-', '')}_{i}"
            write("votes", name, ids, vote)
            produced.add(name + ".json")
        row.update(status=status, sponsors=len(record["sponsors"]), actions=len(record["history"]), votes=len(record["votes"]),
                   member_votes=sum(bool(v["roll_call"]) for v in record["votes"]))
    with open(f"{OUT}/OR_scrape_log.csv", "w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=list(log[0]))
        writer.writeheader()
        writer.writerows(log)
    stale = set(os.listdir(f"{OUT}/votes")) - produced
    if stale:
        print("vote files no longer produced:", sorted(stale))
    print(sum(r["found"] == "TRUE" for r in log), "of", len(log), "bills found")


if __name__ == "__main__":
    committee_names = load_committees()
    histories_2005 = load_2005()
    journals = {n: journal_entries(n) for n in ("2001_H", "2003_S")}
    chapters = {y: load_chapters(y) for y in ("2001", "2003")}
    main()
