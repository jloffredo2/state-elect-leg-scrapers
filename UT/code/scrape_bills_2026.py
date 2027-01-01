##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape UT election bills, 1997-2001, and the 2006 bills with broken member lists
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Sources: le.utah.gov bill status text files (actions and tallies) and the daily House and Senate journals, whose
# text files list each member's vote. For 2006, the bill page and the vote file linked from each floor vote. Downloads are cached in UT/intermediate, so a rerun only fetches what is missing.
# Usage (from the repo root): python3 UT/code/scrape_bills_2026.py

import csv
import json
import re
import time
from datetime import date
from pathlib import Path

import requests
from bs4 import BeautifulSoup

SITE = "https://le.utah.gov"
CACHE = Path("UT/intermediate")
OUT = Path("UT/output_2026")
YEARS = range(1997, 2002)
PAUSE = 2


def fetch(url, file):
    """Cached text of a page; None when the site has no such page."""
    missing = file.with_suffix(file.suffix + ".404")
    if missing.exists():
        return None
    if not file.exists():
        file.parent.mkdir(parents=True, exist_ok=True)
        for attempt in range(4):
            time.sleep(PAUSE * (1 + 5 * attempt))
            try:
                reply = requests.get(url, headers={"User-Agent": "Mozilla/5.0"}, timeout=60)
            except requests.RequestException:
                continue
            if reply.status_code == 404:
                missing.touch()
                return None
            if reply.status_code == 200:
                file.write_bytes(reply.content)
                break
        else:
            raise RuntimeError(f"no answer: {url}")
    return file.read_bytes().decode("cp1252", errors="replace").replace("\r", "")


def journals(year):
    """{(chamber, file name): text} for every daily journal of a session."""
    index = fetch(f"{SITE}/asp/schedule/journal.asp?Session={year}GS", CACHE / "journal" / f"index_{year}.html")
    names = sorted(set(re.findall(r"/journal/([hs]\d+)\.txt", index, re.I)))
    return {(n[0].upper(), n): fetch(f"{SITE}/~{year}/journal/{n}.txt", CACHE / "journal" / str(year) / f"{n}.txt") for n in names}


# Journals ----------------------------------------------------------------
# A journal file is numbered by the calendar day of the 45-day session
START = {1997: date(1997, 1, 20), 1998: date(1998, 1, 19), 1999: date(1999, 1, 18), 2000: date(2000, 1, 17), 2001: date(2001, 1, 15)}
BILL = re.compile(r"\b([HS])\.\s?((?:[JC]\.\s?)?)([BR])\.?\s*(\d+)")
TALLY = re.compile(r"Yeas,?\s*(\d+)[;,.]\s*Nays,?\s*(\d+)[;,.]\s*(?:Absent(?: or not voting)?|Excused|Not voting),?\s*(\d+)", re.I)
SIDES = [("Yea", r"voting in the affirmative"), ("Nay", r"voting in the negative"), ("Absent", r"absent(?: or not voting)?")]
NAME = re.compile(r"((?:[A-Z]\.\s*){0,2})([A-Z][A-Za-z'’-]+)")


def bill_key(match):
    return "".join(match.group(1, 2, 3)).replace(".", "").replace(" ", "") + str(int(match.group(4)))


def read_names(text):
    found = []
    for initials, surname in NAME.findall(text):
        initials = re.sub(r"\s", "", initials)
        found.append(f"{surname}, {initials[:-1]}" if initials else surname)
    return found


def journal_votes(year, name, text):
    """Every roll call of one journal: bill, motion, tally and member list."""
    votes, paragraphs = [], re.split(r"\n\s*\n", text)
    current, mentioned = None, set()
    for i, paragraph in enumerate(paragraphs):
        flat = " ".join(paragraph.split())
        tally = TALLY.match(flat)
        if not tally:
            if flat.startswith("* * *"):
                current = None
            named = [bill_key(b) for b in BILL.finditer(flat)]
            if named:
                current = named[0]
                mentioned.update(named)
            continue
        lead = " ".join(paragraphs[i - 1].split()) if i else ""
        if TALLY.search(lead) or not lead:
            lead = ""
        direct = BILL.search(lead)
        roll, j = [], i + 1
        while j < len(paragraphs):
            block = " ".join(paragraphs[j].split())
            side = next((r for r, pattern in SIDES if re.match(pattern + r"\s+(?:were|was)", block, re.I)), None)
            if side is None:
                break
            listed = re.sub(r"^.*?(?:were|was):?\s*(?:Representatives?|Senators?)?:?\s*", "", block, count=1)
            roll += [{"name": n, "response": side} for n in read_names(listed)]
            j += 1
        votes.append({
            "bill": bill_key(direct) if direct else current, "direct": bool(direct), "mentioned": mentioned, "chamber": name[0].upper(),
            "date": date.fromordinal(START[year].toordinal() + int(name[1:]) - 1).isoformat(),
            "lead": lead, "yeas": int(tally.group(1)), "nays": int(tally.group(2)), "other": int(tally.group(3)), "roll_call": roll,
        })
        mentioned = set()
    return votes


def complete(vote):
    """The member list agrees with the printed tally and lists nobody twice."""
    count = {s: sum(m["response"] == s for m in vote["roll_call"]) for s, _ in SIDES}
    names = [m["name"] for m in vote["roll_call"]]
    return (count["Yea"], count["Nay"], count["Absent"]) == (vote["yeas"], vote["nays"], vote["other"]) and len(names) == len(set(names))


# Status files ------------------------------------------------------------
def read_status(year, kind, number, version):
    chamber = "s" if kind[0] == "S" else "h"
    stem = f"{kind}{number:0{6 - len(kind)}d}" + (f"S{version}" if version else "")
    url = f"{SITE}/~{year}/status/{chamber}billsta/{stem}.txt"
    text = fetch(url, CACHE / "status" / str(year) / f"{stem}.txt")
    if text is None:
        return None
    head, actions = [], []
    for line in text.split("\n"):
        row = re.match(r"(\d{1,2})/(\d{1,2})/(\d{2})\s+(.+?)\s*$", line)
        if row:
            month, day, yy = (int(x) for x in row.group(1, 2, 3))
            parts = re.match(r"(.{48})\s*(\S+)?\s*(?:(\d+)\s+(\d+)\s+(\d+))?\s*$", line[9:].ljust(49))
            what, tally = " ".join(parts.group(1).split()), parts.group(3, 4, 5)
            actions.append({"date": date((1900 if yy > 50 else 2000) + yy, month, day).isoformat(), "what": what,
                            "tally": tuple(int(x) for x in tally) if tally[0] else None})
        elif not actions and line.strip():
            head.append(line.strip())
    heading = re.search(r"[HS]\.\s?(?:J\.\s?|C\.\s?)?[BR]\.\s*\d+.*", " ".join(head))
    heading = " ".join(heading.group(0).split()) if heading else ""
    return {"heading": heading, "actions": actions, "url": url, "stem": stem}


def full_status(year, kind, number):
    """The last substitute's file, which repeats everything before it."""
    last = read_status(year, kind, number, 0)
    for version in range(1, 10):
        if last and "substitut" not in " ".join(a["what"] for a in last["actions"][-3:]).lower():
            break
        newer = read_status(year, kind, number, version)
        if newer:
            last = newer
    return last


def final_status(actions, kind):
    said = " | ".join(a["what"] for a in actions).lower()
    if "governor vetoed" in said or "veto" in said:
        return "Enacted (veto overridden)" if "overrid" in said else "Vetoed"
    if re.search(r"governor signed|without (governor's )?signature|became law", said):
        return "Enacted"
    if kind != "HB" and kind != "SB" and re.search(r"sent to (lieutenant|lt\.?) governor|to lieutenant governor", said):
        return "Enacted (resolution adopted)"
    return actions[-1]["what"]


def words(text):
    return {w[:6] for w in re.findall(r"[a-z]{4,}", (text or "").lower())} - {"substi", "second", "third"}


def write(folder, name, content):
    (OUT / folder).mkdir(parents=True, exist_ok=True)
    (OUT / folder / f"{name}.json").write_text(json.dumps(content, indent=2, ensure_ascii=False))


def save(uuid, ids, title, status, url, actions, sponsors, votes):
    write("bill_metadata", uuid, ids | {"title": title, "description": title, "status": status, "state_url": url, "votes_covered": "member"})
    write("bill_history", uuid, ids | {"history": [
        {"date": a["date"], "action": ("Senate: " if a["what"].startswith("Senate") else "House: " if a["what"].startswith("House") else "") + re.sub(r"^(House|Senate)\s*/?\s*", "", a["what"])
         + (" (%d-%d-%d)" % a["tally"] if a["tally"] else "")} for a in actions]})
    write("sponsors", uuid, ids | {"sponsors": sponsors})
    for stale in (OUT / "votes").glob(f"{uuid}_*.json"):
        stale.unlink()
    for n, vote in enumerate(votes, 1):
        write("votes", f"{uuid}_{vote['date'].replace('-', '')}_{n}", ids | vote)


def scrape_bill(bill, calls, twins):
    uuid, year = bill["uuid"], int(bill["uuid"][2:6])
    parts = re.match(r"([HS](?:B|JR|CR|R))0*(\d+)(?:S(\d))?$", bill["bill_num"] if not re.match(r"[HS]\d", bill["bill_num"]) else bill["bill_num"][0] + "B" + bill["bill_num"][1:])
    kind, number, version = parts.group(1), int(parts.group(2)), int(parts.group(3) or 0)
    status = read_status(year, kind, number, version) if version else full_status(year, kind, number)
    log = {"uuid": uuid, "found": "FALSE"}
    if status is None or not status["actions"]:
        return log | {"note": "no status file"}
    shown = re.match(r"(.*?)\s*\(([^()]+)\)\s*$", status["heading"])
    title = re.sub(r"^\S+(?:\s?[BR]\.)?\s*\d+\s*", "", shown.group(1) if shown else status["heading"])
    sponsor = shown.group(2) if shown else None
    ours, theirs = words(bill["title"]), words(title)
    alike = len(ours & theirs) / max(1, min(len(ours), len(theirs)))
    surname = re.sub(r"[^a-z]", "", (bill["sponsor"] or "").split(",")[0].lower())
    by_sponsor = bool(surname and sponsor and re.sub(r"[^a-z]", "", sponsor.split(",")[0].lower()) == surname)
    log |= {"found": "TRUE", "same_bill": "TRUE", "page_title": title}
    if alike < 0.5 and not by_sponsor:
        return log | {"same_bill": "NA", "note": f"not confirmed: {status['heading']}"}

    actions = status["actions"]
    votes, used = [], set()
    key = f"{kind}{number}"
    mine = [(n, c) for n, c in enumerate(calls) if c["bill"] == key]
    for action, after in zip(actions, actions[1:] + [None]):
        # "reconsidered" repeats the tally of the vote that follows it
        if not action["tally"] or ("reconsidered" in action["what"] and after and after["tally"] == action["tally"]):
            continue
        chamber = "S" if action["what"].startswith("Senate") else "H"
        committee = "Comm" in action["what"]
        vote = {"chamber": chamber, "date": action["date"], "description": action["what"],
                "yeas": action["tally"][0], "nays": action["tally"][1], "other": action["tally"][2], "roll_call": []}
        match = [] if committee else [(n, c) for n, c in mine if n not in used and c["chamber"] == chamber
                                      and c["date"] == action["date"] and (c["yeas"], c["nays"]) == action["tally"][:2]]
        if not match and not committee:
            # the bill's name may sit further back than another bill's: accept only the day's one roll call with this tally
            same = [(n, c) for n, c in enumerate(calls) if (c["chamber"], c["date"], c["yeas"], c["nays"], c["other"]) == (chamber, action["date"], *action["tally"])]
            match = same if len(same) == 1 and key in same[0][1]["mentioned"] else []
        if match:
            used.add(match[0][0])
            vote["other"] = match[0][1]["other"]
            vote["roll_call"] = match[0][1]["roll_call"] if complete(match[0][1]) else []
        votes.append(vote)
    # roll calls on amendments and motions appear only in the journal
    last_day = actions[-1]["date"]
    for n, call in mine:
        named = re.search(r"(\d)(?:st|nd|rd|th) Sub", call["lead"])
        if n in used or not call["direct"] or (version and (call["date"] > last_day or (named and int(named.group(1)) != version))):
            continue
        votes.append({"chamber": call["chamber"], "date": call["date"], "description": call["lead"][:300], "yeas": call["yeas"],
                      "nays": call["nays"], "other": call["other"], "roll_call": call["roll_call"] if complete(call) else [], "extra": True})
    votes.sort(key=lambda v: v["date"])

    ids = {"uuid": uuid, "state": "UT", "session": f"{year} General Session", "state_bill_id": status["stem"]}
    sponsors = [{"sponsor_name": sponsor.rstrip("."), "sponsor_type": "sponsor"}] if sponsor else []
    extra = sum(v.pop("extra", False) for v in votes)
    save(uuid, ids, title, final_status(actions, kind), status["url"], actions, sponsors, votes)
    others = [t for t in twins if t != uuid]
    note = f"same bill number as {' '.join(others)}" if others else ""
    return log | {"status": final_status(actions, kind), "sponsors": int(bool(sponsor)), "actions": len(actions), "votes": len(votes),
                  "member_votes": sum(bool(v["roll_call"]) for v in votes), "journal_only_votes": extra, "note": note}


# 2006 bills --------------------------------------------------------------
def read_vote_file(text):
    """A House or Senate tabulation: blocks headed YEAS, NAYS and ABSENT, names in columns two or more spaces apart."""
    roll, side, count = [], None, {}
    for line in text.split("\n"):
        head = re.match(r"\s*(YEAS|NAYS|ABSENT(?: OR NOT VOTING)?)\s*-?\s*(\d+)\s*$", line)
        if head:
            side = {"Y": "Yea", "N": "Nay", "A": "Absent"}[head.group(1)[0]]
            count[side] = int(head.group(2))
        elif side and line.strip():
            roll += [{"name": n, "response": side} for n in re.split(r"\s{2,}", line.strip()) if re.match(r"[A-Z][a-z]", n)]
    full = all(sum(m["response"] == s for m in roll) == n for s, n in count.items()) and len({m["name"] for m in roll}) == len(roll)
    return count, roll if full else []


def repair_bill(bill):
    uuid, year, number = bill["uuid"], int(bill["year"]), bill["bill_num"]
    url = f"{SITE}/~{year}/bills/static/{number}.html"
    page = BeautifulSoup(fetch(url, CACHE / "bill" / str(year) / f"{number}.html"), "lxml")
    title = re.sub(r"^\S+\s*\d+\s*", "", " ".join(page.find("h3").get_text(" ").split()))
    log = {"uuid": uuid, "found": "TRUE", "same_bill": "TRUE", "page_title": title}
    if title != bill["title"]:
        return log | {"same_bill": "NA", "note": "title differs from the earlier scrape"}
    actions, votes = [], []
    for row in page.find(id="billStatus").find_all("tr")[1:]:
        cells = [" ".join(c.get_text(" ").split()) for c in row.find_all("td")]
        when = re.match(r"(\d+)/(\d+)/(\d{4})", cells[0]) if len(cells) > 3 else None
        if not when:
            continue
        day = date(int(when.group(3)), int(when.group(1)), int(when.group(2))).isoformat()
        tally = tuple(int(x) for x in re.findall(r"\d+", cells[3]))
        actions.append({"date": day, "what": cells[1], "tally": tally or None})
        if not tally:
            continue
        vote = {"chamber": "S" if cells[1].startswith("Senate") else "H", "date": day, "description": cells[1],
                "yeas": tally[0], "nays": tally[1], "other": tally[2], "roll_call": []}
        link = row.find("a", href=re.compile("billsta"))
        if link:
            name = link["href"].rsplit("/", 1)[1]
            count, roll = read_vote_file(fetch(SITE + link["href"], CACHE / "bill" / str(year) / name))
            if (count["Yea"], count["Nay"]) == tally[:2]:
                vote["roll_call"] = roll
        votes.append(vote)
    sponsors = []
    for box in ("billsponsordiv", "floorsponsordiv"):
        shown = page.find(id=box)
        if shown and ":" in shown.get_text():
            name = re.sub(r"^(Rep|Sen)\.\s*", "", " ".join(shown.get_text(" ").split(":", 1)[1].split()))
            sponsors += [{"sponsor_name": name, "sponsor_type": "sponsor" if box == "billsponsordiv" else "cosponsor"}] if name else []
    ids = {"uuid": uuid, "state": "UT", "session": f"{year} General Session", "state_bill_id": number}
    status = final_status(actions, number[:2])
    save(uuid, ids, title, status, url, actions, sponsors, votes)
    return log | {"status": status, "sponsors": len(sponsors), "actions": len(actions), "votes": len(votes), "member_votes": sum(bool(v["roll_call"]) for v in votes),
                  "journal_only_votes": 0, "note": "repair"}


# Bills to scrape ---------------------------------------------------------
if __name__ == "__main__":
    bills = list(csv.DictReader(open(OUT / "UT_bills_to_process.csv", encoding="utf-8")))
    calls = {y: [v for (_, n), t in journals(y).items() if t for v in journal_votes(y, n, t)] for y in YEARS}
    for y, found in calls.items():
        print(y, len(found), "roll calls in the journals,", sum(map(complete, found)), "with a complete member list")
    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        (OUT / folder).mkdir(parents=True, exist_ok=True)
    groups = {}
    for bill in bills:
        groups.setdefault(re.sub(r"(?<=\d)S\d$", "", bill["uuid"]), []).append(bill["uuid"])
    log = []
    for bill in bills:
        try:
            if bill["need"] == "repair":
                log.append(repair_bill(bill))
                continue
            log.append(scrape_bill(bill, calls[int(bill["uuid"][2:6])], groups[re.sub(r"(?<=\d)S\d$", "", bill["uuid"])]))
        except RuntimeError as problem:
            log.append({"uuid": bill["uuid"], "found": "NA", "note": str(problem)})
    fields = ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "journal_only_votes", "note"]
    with open(OUT / "UT_scrape_log.csv", "w", newline="", encoding="utf-8") as out:
        writer = csv.DictWriter(out, fields, restval="NA")
        writer.writeheader()
        writer.writerows(log)
    print(sum(r["found"] == "TRUE" for r in log), "of", len(log), "bills found")
