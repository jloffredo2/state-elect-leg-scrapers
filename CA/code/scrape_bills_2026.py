##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build CA bill records (metadata, history, sponsors, votes) from the legislature's bulk data
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Source: downloads.leginfo.legislature.ca.gov, one zip a session. Only the tables needed are read out of each zip, so
# the bill texts (most of the size) are never downloaded. Tables are cached in CA/intermediate/bulk.
# The bulk data has no votes or history before 1999 and drops the 1999 floor lists of some bills; those come from the
# legislature's older site, leginfo.ca.gov, which also fills gaps in the bulk files of 1999-2008 (cached in CA/intermediate/legacy).
# Usage (from the repo root): python3 CA/code/scrape_bills_2026.py [UUID ...]  (with UUIDs, only those are redone)

import csv
import html
import io
import json
import os
import re
import sys
import time
import zipfile
from collections import Counter, defaultdict
from datetime import datetime, timedelta
from pathlib import Path

import requests

BULK = "https://downloads.leginfo.legislature.ca.gov/pubinfo_{}.zip"
CACHE = Path("CA/intermediate/bulk")
# BILL_FOLDER=CA/output_missing runs the bill list in that folder and writes there
OUT = Path(os.environ.get("BILL_FOLDER", "CA/output_2026"))
LEGACY = "https://leginfo.ca.gov"
TABLES = ["BILL_TBL", "BILL_HISTORY_TBL", "BILL_VERSION_TBL", "BILL_VERSION_AUTHORS_TBL", "BILL_SUMMARY_VOTE_TBL",
          "BILL_DETAIL_VOTE_TBL", "BILL_MOTION_TBL", "LOCATION_CODE_TBL", "LEGISLATOR_TBL"]
CODES = {"AYE": "Yea", "NOE": "Nay", "NO": "Nay", "ABS": "NV"}
# The earlier scrape read these constitutional amendments as the ordinary bill of the same number, so our stored title
# and text are no check. Number, session, subject and author were read by hand on leginfo.ca.gov.
CONFIRMED = {
    "CA2001ACA9", "CA2003SCA14", "CA2004ACA23", "CA2004ACA25", "CA2004SCA19", "CA2005ACA17", "CA2005SCA4", "CA2006ACA17",
    "CA2006ACA33", "CA2006SCA4", "CA2008ACA15", "CA2009ACA2", "CA2009ACA6", "CA2009SCA4", "CA2010ACA2", "CA2013ACA7",
    "CA2013ACA9", "CA2013ACA10", "CA2013SCA12", "CA2013SCA14", "CA2014ACA7", "CA2014ACA9", "CA2014ACA10", "CA2014ACA12",
    "CA2014SCA12", "CA2014SCA14"}
# A bill of the First Extraordinary Session of 2005-06, not in the bulk data; read by hand on leginfo.ca.gov. The UUID
# writes ABX1 8 as AX18: there is no ABX1 18, and ABX2 18 (2006) is another bill.
BY_HAND = {"CA2005AX18": {
    "session": "2005-2006 First Extraordinary Session", "state_bill_id": "ABX1 8", "title": "Initiatives: Ballot Pamphlets.",
    "description": "An act to add Section 9088.5 to the Elections Code, and to add Section 88002.7 to the Government Code, relating to initiatives.",
    "status": "Died at Desk.", "state_url": "https://leginfo.ca.gov/pub/05-06/bill/asm/ab_0001-0050/abx1_8_bill_20061130_history.html", "sponsor": "Umberg",
    "history": [("2005-07-12", "Read first time. To print."), ("2005-07-13", "From printer."), ("2006-11-30", "Died at Desk.")],
    "note": "the UUID writes ABX1 8 as AX18; there is no ABX1 18, and ABX2 18 (2006) is another bill"}}
web = requests.Session()
web.headers["User-Agent"] = "Mozilla/5.0"


class RemoteFile(io.RawIOBase):
    """A file on the server, read by byte range."""

    def __init__(self, url):
        self.url, self.at = url, 0
        reply = web.head(url, timeout=60)
        reply.raise_for_status()
        self.size = int(reply.headers["Content-Length"])

    def readable(self):
        return True

    def seekable(self):
        return True

    def tell(self):
        return self.at

    def seek(self, offset, whence=0):
        self.at = offset + (0, self.at, self.size)[whence]
        return self.at

    def readinto(self, buffer):
        if self.at >= self.size or not len(buffer):
            return 0
        time.sleep(0.5)
        last = min(self.at + len(buffer), self.size) - 1
        reply = web.get(self.url, headers={"Range": f"bytes={self.at}-{last}"}, timeout=300)
        if reply.status_code != 206:
            raise RuntimeError(f"no byte range: {reply.status_code}")
        buffer[:len(reply.content)] = reply.content
        self.at += len(reply.content)
        return len(reply.content)


def tables(year):
    folder = CACHE / str(year)
    if not (folder / "done").exists():
        folder.mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(io.BufferedReader(RemoteFile(BULK.format(year)), 1 << 20)) as z:
            for name in TABLES:
                if f"{name}.dat" in z.namelist():
                    (folder / f"{name}.dat").write_bytes(z.read(f"{name}.dat"))
        (folder / "done").touch()
    return {n: [[c.strip("`") for c in row.split("\t")] for row in (folder / f"{n}.dat").read_text("utf-8", "replace").split("\n") if row]
            if (folder / f"{n}.dat").exists() else [] for n in TABLES}


def words(text):
    return {w[:6] for w in re.findall(r"[a-z]{5,}", (text or "").lower())} - {"relati", "electi", "amend", "sectio", "add", "repeal", "code", "thereo"}


class Session:
    """One two-year session's tables, indexed by bill."""

    def __init__(self, year):
        t = tables(year)
        self.bills = {r[0]: r for r in t["BILL_TBL"]}
        self.versions = {r[0]: r for r in t["BILL_VERSION_TBL"]}
        self.history, self.votes, self.members, self.authors = (defaultdict(list) for _ in range(4))
        for r in t["BILL_HISTORY_TBL"]:
            self.history[r[0]].append(r)
        for r in t["BILL_SUMMARY_VOTE_TBL"]:
            self.votes[r[0]].append(r)
        for r in t["BILL_DETAIL_VOTE_TBL"]:
            self.members[(r[0], r[1], r[3], r[4], r[6])].append((r[2], r[5]))
        for r in t["BILL_VERSION_AUTHORS_TBL"]:
            self.authors[r[0]].append(r)
        self.motions = {r[0]: r[1] for r in t["BILL_MOTION_TBL"]}
        self.places = {r[1]: r[4] for r in t["LOCATION_CODE_TBL"]}
        # votes give the name used on the floor ("Bill Berryhill"); the legislator table has "Berryhill, Bill"
        self.names = defaultdict(set)
        for r in t["LEGISLATOR_TBL"]:
            for shown in {r[2], r[4], r[6]}:
                self.names[(r[3], shown)].add(r[2])

    def name(self, house, shown):
        full = self.names.get((house, shown), set())
        return next(iter(full)) if len(full) == 1 else shown


def legacy_page(link):
    file = CACHE.parent / "legacy" / re.sub(r"[^\w.=&-]+", "_", link.split("/")[-1])
    if not file.exists():
        file.parent.mkdir(parents=True, exist_ok=True)
        time.sleep(1)
        reply = web.get(LEGACY + link, timeout=60)
        reply.raise_for_status()
        file.write_bytes(reply.content)
    return re.sub(r"<[^>]*>", "", html.unescape(file.read_text("cp1252", errors="replace")).replace("\r", ""))


def legacy_links(kind, number, year):
    legacy_page(f"/cgi-bin/postquery?bill_number={kind.lower()}_{number}&sess={year % 100:02d}{(year + 1) % 100:02d}")
    raw = (CACHE.parent / "legacy" / f"postquery_bill_number={kind.lower()}_{number}&sess={year % 100:02d}{(year + 1) % 100:02d}").read_text("cp1252")
    return list(dict.fromkeys(re.findall(rf'href="(/pub/[^"]*/{kind.lower()}_{number}_[^"]*\.html)"', raw, re.I)))


def legacy_votes(links):
    """Each vote file once; the site lists some committee votes twice."""
    votes = []
    for link in (x for x in links if "_vote_" in x):
        text = legacy_page(link)
        month, date, year = re.search(r"DATE:\s*(\d\d)/(\d\d)/(\d+)", text).groups()
        place, motion = re.search(r"LOCATION:\s*(.+)", text).group(1).strip(), re.search(r"MOTION:\s*(.+)", text).group(1).strip()
        yeas, nays = map(int, re.search(r"AYES\s+(\d+)\s*\.\s*NOES\s+(\d+)", text).groups())
        result = re.search(r"\((PASS|FAIL)\)", text)
        ayes, noes, rest = re.search(r"\n\s*AYES\s*\n\s*\*+(.*?)\n\s*NOES\s*\n\s*\*+(.*?)\n\s*(?:ABSENT|NO VOTE).*?\n\s*\*+(.*)", text, re.S).groups()
        names = [[n.strip() for n in re.split(r"[\t\n]+", part) if n.strip()] for part in (ayes, noes, rest)]
        names[2] = [n for n in names[2] if n != "Vacancy"]
        full = len(names[0]) == yeas and len(names[1]) == nays and "Vacancy" not in names[0] + names[1]
        vote = {"chamber": "S" if place.startswith("SEN") else "H", "date": f"{int(year) + 1900 if len(year) == 2 else year}-{month}-{date}",
                "description": " - ".join(["Floor" if "FLOOR" in place else f"Committee: {place}", motion, result.group(1).lower()]),
                "yeas": yeas, "nays": nays, "other": len(names[2]),
                "roll_call": [{"name": n, "response": r} for part, r in zip(names, ("Yea", "Nay", "NV")) for n in part] if full else []}
        if vote not in votes:
            votes.append(vote)
    return sorted(votes, key=lambda v: v["date"])


def legacy_history(text):
    """Actions of a history page, oldest first."""
    history, when = [], None
    for line in text.split("BILL HISTORY", 2)[-1].split("\n"):
        entry = re.match(r"([A-Z][a-z]+\.? +\d+)(?:\t| {2,})(.*)", line)
        if re.fullmatch(r"\d{4}\s*", line):
            when = line.strip()
        elif entry:
            date = datetime.strptime(f"{entry.group(1)[:3]} {entry.group(1).split()[-1]} {when}", "%b %d %Y").date().isoformat()
            history.append([date, entry.group(2)])
        elif history and line.strip():
            history[-1][1] += " " + line.strip()
    return [{"date": d, "action": " ".join(a.split())} for d, a in history[::-1]]


def legacy_bill(row, kind, number, year):
    """A bill from before 1999."""
    uuid, links = row["uuid"], legacy_links(kind, number, year)
    text = legacy_page(sorted(x for x in links if x.endswith("_history.html"))[-1])
    title = " ".join(re.search(r"\nTOPIC\s*:\s*(.*?)\nTYPE OF BILL", text, re.S).group(1).split())
    people = " ".join(re.search(r"\nAUTHOR\s*:\s*(.*?)\nTOPIC", text, re.S).group(1).split())
    history = legacy_history(text)
    if people.split(",")[0].lower() not in (row["sponsor"] + row["text_start"]).lower():
        return {"uuid": uuid, "found": "TRUE", "same_bill": "NA", "page_title": title, "note": "author does not fit"}
    chapter = next((re.search(r"Chapter\s+(\d+), Statutes of\s+(\d+)", h["action"]) for h in history[::-1] if "Chaptered by" in h["action"]), None)
    status = f"Enacted - Chapter {chapter.group(1)}, Statutes of {chapter.group(2)}" if chapter else history[-1]["action"]
    bulk = next((r for r in tables(year)["BILL_TBL"] if r[0] == f"{year}{year + 1}0{kind}{number}"), None)
    if not chapter and bulk and bulk[7] == "CHP":  # some histories stop at enrollment
        status = f"Enacted - Chapter {bulk[9]}, Statutes of {bulk[6]}"
    elif not chapter and re.search(r"Veto sustained|Vetoed by", " ".join(h["action"] for h in history)):
        status = "Vetoed"
    votes = legacy_votes(links)
    ids = {"uuid": uuid, "state": "CA", "session": f"{year}-{year + 1}", "state_bill_id": f"{kind} {number}"}
    write("bill_metadata", uuid, ids | {"title": title, "description": title, "status": status,
                                        "state_url": f"{LEGACY}/cgi-bin/postquery?bill_number={kind.lower()}_{number}&sess={year % 100:02d}{(year + 1) % 100:02d}", "votes_covered": "member"})
    write("bill_history", uuid, ids | {"history": history})
    names = [n.strip(" .") for n in re.split(r",| and ", people) if n.strip(" .")]
    write("sponsors", uuid, ids | {"sponsors": [{"sponsor_name": n, "sponsor_type": "cosponsor" if i else "sponsor"} for i, n in enumerate(names)]})
    write_votes(uuid, ids, votes)
    return {"uuid": uuid, "found": "TRUE", "same_bill": "TRUE", "page_title": title, "status": status, "sponsors": len(names), "actions": len(history),
            "votes": len(votes), "member_votes": sum(bool(v["roll_call"]) for v in votes), "note": "from leginfo.ca.gov"}


def write_votes(uuid, ids, votes):
    for stale in (OUT / "votes").glob(f"{uuid}_*.json"):
        stale.unlink()
    for n, vote in enumerate(votes, 1):
        write("votes", f"{uuid}_{vote['date'].replace('-', '')}_{n}", ids | vote)


def final_status(bill, history):
    said = " | ".join(a for _, _, a in history)
    measure = bill[3]
    if bill[9] != "NULL" and bill[7] in ("CHP", "CHR"):
        return f"Enacted - {'Resolution ' if bill[7] == 'CHR' else ''}Chapter {bill[9]}, Statutes of {bill[6]}"
    if re.search(r"vetoed|returned (?:to \w+ )?without (?:my |governor's )?signature|governor's veto", said, re.I) or bill[17] == "Vetoed":
        return "Vetoed"
    if measure in ("HR", "SR") and re.search(r"\bAdopted\.", said):
        return "Enacted (resolution adopted)"
    last = next((i for i in range(len(history) - 1, -1, -1) if not history[i][2].startswith("(")), None)  # a tally can stand as its own entry
    return " ".join(h[2] for h in history[last:]) if last is not None else bill[17]


def write(folder, name, content):
    (OUT / folder).mkdir(parents=True, exist_ok=True)
    (OUT / folder / f"{name}.json").write_text(json.dumps(content, indent=2, ensure_ascii=False))


def measure(uuid):
    """"CA2009ACA2" -> ("ACA", "2"). The UUID is the authority: a bill number copied from an old record can name another bill."""
    kind, number = re.match(r"CA\d{4}([A-Z]+?)0*(\d+)$", uuid).groups()
    return {"A": "AB", "S": "SB"}.get(kind, kind), number


def scrape_bill(row, session, year, twins):
    uuid = row["uuid"]
    kind, number = measure(uuid)
    key = f"{year}{year + 1}0{kind}{number}"
    bill = session.bills.get(key)
    if not bill:
        return {"uuid": uuid, "found": "FALSE", "note": f"{key} is not in the session's file"}
    version = session.versions.get(bill[10], [""] * 7)
    subject = re.search(r"[Rr]elative to [^.]{5,200}", row["text_start"] or "")  # house resolutions have no title in the bulk data
    title = version[6].strip() if version[6] != "NULL" else subject.group(0) if subject else f"{kind} {number}"
    writers = [r for r in session.authors.get(bill[10], []) if r[6] == "Y"]
    surname = re.sub(r"[^a-z]", "", (row["sponsor"] or "").split(",")[0].lower())
    by_sponsor = bool(surname) and any(surname in re.sub(r"[^a-z]", "", r[3].lower()) or re.sub(r"[^a-z]", "", r[3].lower()) in re.sub(r"[^a-z]", "", row["sponsor"].lower()) for r in writers)
    digest = re.search(rf"\b{kind} {number}, (?:as \w+, )?([^.,(]+)|Introduced by (?:Committee on [^(]*\()?(?:Assembly Members?|Senators?)? ?([A-Z][\w-]+)", row["text_start"] or "", re.I)
    by_sponsor = by_sponsor or any(r[3].split()[-1].lower() in digest.group(0).lower() for r in writers if digest and r[1] == "Legislator")
    alike = len(words(title) & words(row["title"] + " " + (row["text_start"] or "")[:3000])) / max(1, len(words(title)))
    log = {"uuid": uuid, "found": "TRUE", "same_bill": "TRUE", "page_title": title}
    if not by_sponsor and alike < 0.5 and uuid not in CONFIRMED:
        return log | {"same_bill": "NA", "note": "neither author nor subject fits"}

    history = sorted(((r[2][:10], int(r[6]) if r[6].isdigit() else 0, r[3]) for r in session.history[key]), key=lambda h: h[:2])
    places = {(r[2][:10], int(r[6]) if r[6].isdigit() else 0, r[3]): r[9] for r in session.history[key]}
    if year < 2009:  # the older bulk files drop the last actions of some bills
        last = history[-1][0] if history else ""
        for late in legacy_history(legacy_page(sorted(x for x in legacy_links(kind, number, year) if x.endswith("_history.html"))[-1])):
            if late["date"] > last:
                history.append((late["date"], 0, late["action"]))
                places[history[-1]] = "NULL"
    prefix = {"Assembly": "House: ", "Senate": "Senate: "}
    votes = []
    for r in session.votes[key]:
        if not f"{year - 1}-12" <= r[2][:7] <= f"{year + 1}-12":  # a later session's vote filed under this bill
            continue
        house = "S" if r[1][:2] in ("SF", "CS") else "A"
        listed = session.members.get((key, r[1], r[2], r[3], r[4]), [])
        yeas, nays = int(r[5]), int(r[6])
        other = sum(c == "ABS" for _, c in listed) if r[7] == "NULL" else int(r[7])
        roll = [{"name": session.name(house, n), "response": CODES[c]} for n, c in listed]
        full = sum(c == "AYE" for _, c in listed) == yeas and sum(CODES[c] == "Nay" for _, c in listed) == nays and len({m["name"] for m in roll}) == len(roll)
        floor = r[1] in ("AFLOOR", "SFLOOR")
        motion = session.motions.get(r[4], "")
        votes.append({"chamber": "H" if house == "A" else "S", "date": r[2][:10], "time": r[2], "description":
                      " - ".join(x for x in (("Floor" if floor else f"Committee: {session.places.get(r[1], r[1])}"), motion, r[8].strip("()").lower()) if x),
                      "yeas": yeas, "nays": nays, "other": other, "roll_call": roll if full else []})
    votes.sort(key=lambda v: (v["time"], v["yeas"]))
    seen, kept = set(), []
    for v in votes:
        mark = (v["chamber"], v["time"], v["description"], v["yeas"], v["nays"])
        if mark not in seen:
            seen.add(mark)
            again = any((v["chamber"], v["date"], v["description"], v["yeas"], v["nays"]) == (k["chamber"], k["date"], k["description"], k["yeas"], k["nays"]) for k in kept)
            kept.append({k: x for k, x in v.items() if k != "time"} | ({"description": f"{v['description']} ({v['time'][11:16]})"} if again else {}))
    if year < 2009:  # and some committee votes
        have = Counter((v["chamber"], v["date"], v["yeas"], v["nays"]) for v in kept)
        for o in legacy_votes(legacy_links(kind, number, year)):
            mark = (o["chamber"], o["date"], o["yeas"], o["nays"])
            # votes after midnight: the older site has the next day, the history and the bulk data the day before
            eve = [v for v in kept if not v["roll_call"] and (v["chamber"], v["yeas"], v["nays"]) == (mark[0], *mark[2:]) and o["roll_call"]
                   and datetime.fromisoformat(o["date"]) - datetime.fromisoformat(v["date"]) == timedelta(days=1)]
            if len(eve) == 1:
                eve[0]["roll_call"], eve[0]["other"] = o["roll_call"], o["other"]
                continue
            have[mark] -= 1
            if have[mark] < 0 and o["yeas"] + o["nays"]:
                kept.append(o)
        kept.sort(key=lambda v: v["date"])
    if any(not v["roll_call"] for v in kept) and year < 2015:
        older = legacy_votes(legacy_links(kind, number, year))
        for v in kept:
            match = [o for o in older if (o["chamber"], o["date"], o["yeas"], o["nays"]) == (v["chamber"], v["date"], v["yeas"], v["nays"]) and o["roll_call"]]
            if not v["roll_call"] and len(match) == 1:
                v["roll_call"] = match[0]["roll_call"]

    unmatched = sum(not v["roll_call"] for v in kept)
    sponsors = {}
    for r in sorted(writers, key=lambda r: (r[9] != "Y", ["LEAD_AUTHOR", "PRINCIPAL_COAUTHOR", "COAUTHOR"].index(r[4]))):
        name = session.name(r[2][0], r[3]) if r[1] == "Legislator" else r[3]
        sponsors.setdefault(name, "committee" if r[1] != "Legislator" else "sponsor" if r[4] == "LEAD_AUTHOR" else "cosponsor")
    ids = {"uuid": uuid, "state": "CA", "session": f"{year}-{year + 1}", "state_bill_id": f"{kind} {number}"}
    status = final_status(bill, history)
    write("bill_metadata", uuid, ids | {"title": title, "description": title, "status": status,
                                        "state_url": f"https://leginfo.legislature.ca.gov/faces/billStatusClient.xhtml?bill_id={key}", "votes_covered": "member"})
    write("bill_history", uuid, ids | {"history": [{"date": h[0], "action": prefix.get(places[h], "") + " ".join(h[2].split())} for h in history]})
    write("sponsors", uuid, ids | {"sponsors": [{"sponsor_name": n, "sponsor_type": k} for n, k in sponsors.items()]})
    write_votes(uuid, ids, kept)
    return log | {"status": status, "sponsors": len(sponsors), "actions": len(history), "votes": len(kept), "member_votes": sum(bool(v["roll_call"]) for v in kept),
                  "note": "; ".join(x for x in (f"same bill as {' '.join(twins)}" if twins else "", f"{unmatched} vote(s) without a full list" if unmatched else "") if x)}


def bill_by_hand(uuid):
    b = BY_HAND[uuid]
    ids = {"uuid": uuid, "state": "CA", "session": b["session"], "state_bill_id": b["state_bill_id"]}
    write("bill_metadata", uuid, ids | {k: b[k] for k in ("title", "description", "status", "state_url")} | {"votes_covered": "member"})
    write("bill_history", uuid, ids | {"history": [{"date": d, "action": a} for d, a in b["history"]]})
    write("sponsors", uuid, ids | {"sponsors": [{"sponsor_name": b["sponsor"], "sponsor_type": "sponsor"}]})
    return {"uuid": uuid, "found": "TRUE", "same_bill": "TRUE", "page_title": b["title"], "status": b["status"], "sponsors": 1,
            "actions": len(b["history"]), "votes": 0, "member_votes": 0, "note": b["note"]}


# Bills to scrape ---------------------------------------------------------
if __name__ == "__main__":
    bills = list(csv.DictReader(open(OUT / "CA_bills_to_process.csv", encoding="utf-8")))
    groups, log = defaultdict(list), []
    hand = [b["uuid"] for b in bills if b["uuid"] in BY_HAND]
    bills = [b for b in bills if b["uuid"] not in BY_HAND]
    for b in bills:
        b["start"] = int(b["term"][:4])
        groups[(b["start"], *measure(b["uuid"]))].append(b["uuid"])
    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        (OUT / folder).mkdir(parents=True, exist_ok=True)
    log = [bill_by_hand(u) for u in hand]
    log_file, kept = OUT / "CA_scrape_log.csv", []
    if sys.argv[1:]:
        bills = [b for b in bills if b["uuid"] in sys.argv[1:]]
        kept = [r for r in csv.DictReader(open(log_file, encoding="utf-8")) if r["uuid"] not in sys.argv[1:]]
    for year in sorted({b["start"] for b in bills}):
        mine = [b for b in bills if b["start"] == year]
        if year < 1999:
            log += [legacy_bill(b, *measure(b["uuid"]), year) for b in mine]
            continue
        session = Session(year)
        for b in mine:
            log.append(scrape_bill(b, session, year, [u for u in groups[(year, *measure(b["uuid"]))] if u != b["uuid"]]))
    with open(log_file, "w", newline="", encoding="utf-8") as out:
        writer = csv.DictWriter(out, ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"], restval="NA")
        writer.writeheader()
        writer.writerows(kept + log)
    print(sum(r["found"] == "TRUE" for r in log), "of", len(log), "bills found")
