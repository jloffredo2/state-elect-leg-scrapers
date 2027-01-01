##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape MO bills (metadata, history, sponsors, votes), 2001-2009
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Everything comes from the Missouri House's document site. Bill and action pages give sponsors, history and tallies;
# the House Journal gives each member's vote. Downloads are cached in MO/intermediate, so a rerun only fetches what is
# missing. Needs pdftotext (poppler). Usage (from the repo root): python3 MO/code/scrape_bills.py

import csv
import html
import json
import os
import re
import subprocess
import time
from datetime import date, datetime
from pathlib import Path

CACHE = Path("MO/intermediate")
# BILL_FOLDER=MO/output_missing runs the bill list in that folder and writes there
OUT = Path(os.environ.get("BILL_FOLDER", "MO/output"))
SITE = "https://documents.house.mo.gov/billtracking/"
FOLDERS = {2001: "bills01", 2002: "bills02", 2003: "bills03", 2004: "bills041", 2005: "bills051", 2006: "bills061", 2007: "bills071", 2008: "bills081", 2009: "bills091"}
KINDS = {"H": "HB", "S": "SB", "HJR": "HJR", "SJR": "SJR", "SJRR": "SJR", "SCR": "SCR", "HCR": "HCR"}
LONG_KINDS = {"HB": "HOUSE BILL", "SB": "SENATE BILL", "HJR": "HOUSE JOINT RESOLUTION", "SJR": "SENATE JOINT RESOLUTION",
              "SCR": "SENATE CONCURRENT RESOLUTION", "HCR": "HOUSE CONCURRENT RESOLUTION"}
# Only the House journals are held, and the Senate also voted on these
NO_SENATE_VOTES = {"MO2001S476": "the votes are on HS HCS SS SCS SBs 476, 427 and 62; Senate votes not available", "MO2002S675": "Senate votes not available"}
# The journal lists the Speaker by title only
SPEAKERS = {2001: "KREIDER", 2002: "KREIDER", 2003: "HANAWAY", 2004: "HANAWAY", 2005: "JETTON", 2006: "JETTON", 2007: "JETTON", 2008: "JETTON", 2009: "RICHARD"}
RESPONSES = {"AYES": "Yea", "NOES": "Nay", "PRESENT": "NV", "ABSENT": "Absent", "ABSENT WITH LEAVE": "Excused"}
COUNT = re.compile(r"^\s*(AYES|NOES|PRESENT|ABSENT WITH LEAVE|ABSENT|VACANCIES)\s*:\s*(\d{1,3})\s*$")
BILLS = re.compile(r"\b(HB|SB|HJR|SJR)s?\s+(?:Nos?\.\s+)?(\d+(?:(?:,|\s*&|,?\s+and)\s*\d+)*)")
FURNITURE = re.compile(r"Journal of the House|Day\s*[–—-]\s*\w+day,|^\s*\d+\s*$")
last_request = 0.0


# Functions ---------------------------------------------------------------
def fetch(path, name):
    """Cached download, 1 request a second. None if the site has no such page (it answers 200 with an error page)."""
    global last_request
    file, missing = CACHE / name, CACHE / (name + ".missing")
    if file.exists():
        return file
    if missing.exists():
        return None
    file.parent.mkdir(parents=True, exist_ok=True)
    partial = CACHE / (name + ".part")
    for attempt in range(4):
        time.sleep(max(0, last_request + 1 - time.time()))
        run = subprocess.run(["curl", "-sSL", "-m", "120", "-A", "Mozilla/5.0", "-w", "%{http_code}", "-o", str(partial), SITE + path], capture_output=True, text=True)
        last_request = time.time()
        code = run.stdout.strip()
        if run.returncode == 0 and code == "200":
            body = partial.read_bytes()
            if b"House of Representatives - Error" in body[:3000]:
                partial.rename(missing)
                return None
            if name.endswith(".pdf") and not body.startswith(b"%PDF"):
                raise RuntimeError(f"not a PDF: {path}")
            partial.rename(file)
            return file
        if code == "404":
            partial.rename(missing)
            return None
        if code == "403":
            break
        time.sleep(5 * 2**attempt)
    raise RuntimeError(f"HTTP {code} {run.stderr.strip()} {path}")


def read(file):
    return file.read_bytes().decode("cp1252", "replace")


def text_of(fragment):
    return re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", fragment)).replace("\xa0", " ")).strip()


def member(raw, year):
    """'Baker 25', 'Mr Speaker', 'JOHNSON (47)' -> {name, district}"""
    raw = re.sub(r"\s+", " ", raw).strip(" .")
    if re.match(r"(Mr|Madam|Mrs|Ms)\.? Speaker$", raw, re.I):
        return {"name": SPEAKERS[year]}
    found = re.match(r"(.+?)\s*\(?(\d+)\)?$", raw)
    return {"name": found[1].upper(), "district": found[2]} if found else {"name": raw.upper()}


# Journals ----------------------------------------------------------------
def tidy(line):
    """Some PDFs split words: 'AY ES: 089', 'W alsh'"""
    label = re.match(r"^(\s*)([A-Z ]{4,24}?)\s*:\s*(\d{1,3})\s*$", line)
    if label:
        for name in ("AYES", "NOES", "PRESENT", "ABSENT WITH LEAVE", "ABSENT", "VACANCIES"):
            if label[2].replace(" ", "") == name.replace(" ", ""):
                return f"{label[1]}{name}: {label[3]}"
    return re.sub(r"\b([B-HJ-NP-Z]) (?=[a-z])", r"\1", line)


def journal_lines(file):
    """Text lines, with each table cell of the HTML journals set apart by wide spacing as in the PDF layout."""
    if file.suffix == ".pdf":
        return subprocess.run(["pdftotext", "-layout", str(file), "-"], capture_output=True, check=True).stdout.decode("utf-8", "replace").replace("\f", "\n").splitlines()
    text = read(file)
    text = re.sub(r"\s*\n\s*", " ", text)
    text = re.sub(r"</TD>", "     ", text, flags=re.I)
    text = re.sub(r"</?(?:P|TR|TABLE|H\d|BR|CENTER|DIV|HR)\b[^>]*>", "\n", text, flags=re.I)
    return html.unescape(re.sub(r"<[^>]+>", "", text)).replace("\xa0", " ").splitlines()


def parse_lists(lines, start, year):
    """The lists that begin at an AYES line. Members are kept only if every list has its printed count."""
    counts, names, side = {}, {}, None
    for line in lines[start:]:
        head = COUNT.match(line)
        if head:
            if head[1] in counts or head[1] == "VACANCIES":
                break
            side = head[1]
            counts[side], names[side] = int(head[2]), []
        elif FURNITURE.search(line) or not line.strip():
            continue
        elif side and len(names[side]) < counts[side]:
            names[side] += [x.strip() for x in re.split(r"\s{2,}", line.strip()) if x.strip()]
        else:
            # text after a full list: the vote is over unless more lists follow directly
            if "NOES" in counts:
                break
    if "AYES" not in counts or "NOES" not in counts:
        return None
    people = [member(n, year) | {"response": RESPONSES[s]} for s in names for n in names[s]]
    good = all(len(names[s]) == counts[s] for s in counts) and len({(p["name"], p.get("district")) for p in people}) == len(people)
    return {"yeas": counts["AYES"], "nays": counts["NOES"], "other": sum(v for s, v in counts.items() if s not in ("AYES", "NOES")), "roll_call": people if good else []}


def bills_in(text):
    """[['HB247', 'HB109'], ...]: each mention, with the bills combined under it"""
    return [[kind + n for n in re.findall(r"\d+", numbers)] for kind, numbers in BILLS.findall(text)]


def journal_votes(file, number, year):
    """Roll calls in one journal, each with the bills its own sentence names, or else the bill then before the House."""
    lines = [tidy(line) for line in journal_lines(file)]
    opening = " ".join(lines[:80])
    found = re.search(r"\b(?:MON|TUES|WEDNES|THURS|FRI|SATUR|SUN)DAY\s*,?\s+([A-Z]+)\s+(\d+)\s*,?\s+(\d{4})", opening, re.I)
    if not found or int(found[3]) != year:
        return None, [], set()
    day = datetime.strptime(f"{found[1].title()} {found[2]} {found[3]}", "%B %d %Y").date()
    paragraphs, block = [], []
    for i, line in enumerate(lines + [""]):
        if line.strip() and not FURNITURE.search(line) and not COUNT.match(line):
            block.append((i, line))
            continue
        if FURNITURE.search(line):
            continue
        if block:
            paragraphs.append((block[0][0], " ".join(re.sub(r"\s+", " ", x).strip() for _, x in block), block[0][1]))
            block = []
        if COUNT.match(line) and line.strip().startswith("AYES"):
            paragraphs.append((i, None, line))
    # `pending` is the bill taken up; once it is disposed of, only its emergency clause can still be voted under it
    votes, pending, done, recent = [], [], False, []
    for at, text, raw in paragraphs:
        if text is None:
            said = [x for x in recent if re.search(r"[.:]$", x)][-2:]
            motion = said if said and said[-1].startswith("Which motion") else said[-1:]
            own = bills_in(" ".join(motion))
            said = " ".join(said)
            result = parse_lists(lines, at, year)
            if result and not re.search(r"quorum|Journal of the", said):
                before = pending if not done or "emergency clause" in said.lower() else []
                votes.append({"date": day, "journal": number, "named": own[0] if own else [], "pending": before, "description": said[-400:]} | result)
            if re.search(r"third time|third read|finally passed|ordered perfected", said):
                done = True
            recent = []
            continue
        if re.fullmatch(r"[A-Z][A-Z ,.'&-]{7,}", text) and len(raw) - len(raw.lstrip()) >= 10:
            pending = []
        elif re.search(r"\b(taken up|placed back before|placed before|again before)\b", text):
            pending, done = (bills_in(text) or [[]])[0], False
        elif re.search(r"\blaid over\b|ordered perfected|third time and passed|finally passed|placed on the Informal", text) and not text.endswith(":"):
            done = True
        recent.append(text)
    return day, votes, {b for group in bills_in(" ".join(lines)) for b in group}


def load_journals(year):
    """All the year's House roll calls, and the days on which each bill is mentioned."""
    folder, votes, mentions, gap, number, days = FOLDERS[year], [], {}, 0, 0, 0
    while gap < 3:
        number += 1
        if year <= 2002:
            file = fetch(f"{folder}/jrn{folder[-2:]}/jrn{number:03d}.htm", f"journals/{year}_{number:03d}.htm")
        else:
            file = fetch(f"{folder}/jrnpdf/jrn{number:03d}.pdf", f"journals/{year}_{number:03d}.pdf")
        if file is None:
            gap += 1
            continue
        gap = 0
        day, found, named = journal_votes(file, number, year)
        if day is None:
            print(f"journal {year} {number}: no date, not used", flush=True)
            continue
        days += 1
        votes += found
        for bill in named:
            mentions.setdefault(bill, []).append(day)
    # "SM ITH": a split name whose joined form is another name on the year's lists
    known = {p["name"] for v in votes for p in v["roll_call"]}
    for p in (p for v in votes for p in v["roll_call"]):
        joined = p["name"].replace(" ", "")
        if joined != p["name"] and joined in known:
            p["name"] = joined
    print(f"{year}: {days} journals, {len(votes)} roll calls, {sum(bool(v['roll_call']) for v in votes)} with matching lists", flush=True)
    return votes, mentions


# Bill pages --------------------------------------------------------------
def parse_actions(page):
    """Action rows; lines without a date (tallies, hearing details) belong to the row above."""
    history = []
    for row in re.split(r"<tr[^>]*>", page, flags=re.I):
        cells = [text_of(c) for c in re.split(r"<td[^>]*>", row, flags=re.I)[1:]]
        if not cells:
            continue
        if re.match(r"\d\d/\d\d/\d{4}$", cells[0]) and len(cells) >= 3:
            page_ref = cells[1]
            action = cells[2]
            side = re.search(r"\(([HSG])\)\s*$", action)
            chamber = side[1] if side and side[1] != "G" else "" if side else page_ref[:1] if page_ref[:1] in ("H", "S") else ""
            history.append({"date": datetime.strptime(cells[0], "%m/%d/%Y").date(), "chamber": chamber, "page": page_ref, "action": action, "details": []})
        elif history and " ".join(cells).strip():
            line = " ".join(c for c in cells if c)
            history[-1]["details"].append(line)
            # the House is tallied in ayes and noes, the Senate in yeas and nays; page numbers can be the other chamber's
            if re.search(r"(?:AYES|YEAS):\s*\d", line):
                history[-1]["chamber"] = "H" if "AYES" in line else "S"
    return history


def action_tallies(history):
    tallies = []
    for row in history:
        detail = " ".join(row["details"])
        for yeas, nays in re.findall(r"(?:AYES|YEAS):\s*(\d+)\s*(?:NOES|NAYS):\s*(\d+)", detail):
            tallies.append({"date": row["date"], "chamber": row["chamber"],
                            "description": row["action"], "yeas": int(yeas), "nays": int(nays), "other": 0, "roll_call": []})
    return tallies


def introducers(text):
    """Everyone on the introduced text's 'INTRODUCED BY' line, sponsor first"""
    text = re.sub(r"<[^>]+>", "", text)
    line = re.search(r"INTRODUCED\s+BY\s+(?:REPRESENTATIVES?|SENATORS?)\s+(.{2,1500}?)(?:\.\s*(?:Pre-?filed|Read|\d{4}[LS]|D\. ADAM|[A-Z]+ [A-Z.]* ?[A-Z]+, (?:Chief|Sec)|Offered)|\.\s*$|\bPre-?filed|\bRead 1st|D\. ADAM|AN ACT|JOINT RES)", re.sub(r"\s+", " ", text), re.I)
    if not line:
        return []
    names = re.sub(r"\((?:Co-?\s?)?sponsors?\)", "", line[1], flags=re.I)
    names = re.sub(r"\b(?:REPRESENTATIVES?|SENATORS?)\b", "", names, flags=re.I)
    return [n.strip(" .") for n in re.split(r",|\bAND\b|\bet al\b", names, flags=re.I) if re.search(r"[A-Za-z]{2}", n)]


def status_of(last, history, kind):
    text = last + " | " + " | ".join(h["action"] + " " + " ".join(h["details"]) for h in history)
    signed = re.search(r"(?:Approved|Signed) by (?:the )?Governor|law without.{0,20}signature", text, re.I)
    if signed:
        return f"Enacted: {signed[0]}"
    if re.search(r"Vetoed|Veto message", text, re.I):
        return "Vetoed" if not re.search(r"veto overrid|overrid\w+ (?:the )?veto|notwithstanding", text, re.I) else "Enacted: veto overridden"
    if kind in ("HJR", "SJR") and re.search(r"Truly Agreed|Delivered to Secretary of State", text, re.I):
        return "Enacted: passed by both chambers, referred to the voters"
    return last


def words(text):
    return {w[:5] for w in re.findall(r"[a-z]{4,}", text.lower())} - {"elect", "provi", "relat", "requi", "missou", "missouri"}


def write_json(folder, name, record):
    (OUT / folder).mkdir(parents=True, exist_ok=True)
    (OUT / folder / f"{name}.json").write_text(json.dumps(record, indent=2, ensure_ascii=False, default=str) + "\n")


def scrape_bill(row, journals):
    uuid, year = row["uuid"], int(row["year"])
    prefix, number = re.match(r"MO\d{4}([A-Z]+)(\d+)$", uuid).groups()
    kind, bill, folder = KINDS[prefix], KINDS[prefix] + number, FOLDERS[year]
    sub = folder[-2:] if year <= 2002 else ""
    path, file = None, None
    for n in dict.fromkeys([number, number.zfill(3)]):
        path = f"{folder}/bills{sub}/{kind}{n}.htm"
        file = fetch(path, f"bills/{uuid}_{kind}{n}.htm")
        if file:
            break
    if file is None:
        return {"uuid": uuid, "found": "FALSE", "note": "no page on the House site"}
    page = read(file)
    senate = kind in ("SB", "SJR")
    text = text_of(re.sub(r"<(script|style).*?</\1>|<!--.*?-->", " ", page, flags=re.S | re.I))
    heading = text_of(re.search(r"<title[^>]*>(.*?)</title>", page, re.S | re.I)[1])
    title = re.sub(r"^[HS](?:B|JR)\s*\d+\s*-\s*", "", heading)
    notes, history, covered = [], [], "member"

    if senate:
        lead = re.search(r"Sponsor:\s*(.*?)\s*(?:Co-Sponsor|LR Number)", text)[1]
        # the sponsor's name is part of some page titles
        title = re.sub(rf"\s*-\s*{re.escape(lead)}\s*$", "", title)
        description = title
        last = re.search(r"Last Action:\s*(.*?)\s*(?:Title:|Calendar Position:)", text)[1]
        last = re.sub(r"\s*Journal page:\s*", " ", re.sub(r"\s*Journal Page:\s*(?:S\d+\S*)?\s*", " ", last), flags=re.I).strip()
        when = re.match(r"(\d+)/(\d+)/(\d{2,4})\s*-\s*(.*)", last)
        day = date(int(when[3]) % 100 + 2000, int(when[1]), int(when[2]))
        # the journal page sits inside the text when the action runs over two lines
        last = re.sub(r" [HS]\d{1,4}(?:[-/]\S*)?(?= |$)", "", when[4])
        history = [{"date": day, "chamber": "" if re.search("Governor|Secretary of State", last) else "H" if re.match(r".*\bH\b (?!Calendar)", last) else "S", "action": last, "details": [], "page": ""}]
    else:
        lead = re.search(r"Sponsor:\s*(.*?)\s*\((\d+)\)", text)
        lead = lead[1] if lead else title.rsplit(" - ", 1)[-1]
        subject = title.rsplit(" - ", 1)[0]
        summary = re.search(rf"{kind}\s*{number}(?: Consent Bill)?\s+((?!-)[A-Z].*?)\s*Sponsor:", text[len(heading):])
        title, description = subject, summary[1] if summary else subject
        actions = fetch(f"{folder}/action{sub}/a{kind}{number}.htm", f"actions/{uuid}.htm")
        if actions:
            history = parse_actions(read(actions))
        last = history[-1]["action"] if history else re.search(r"Last Action:\s*(.*?)\s*(?:Next Hearing|$)", text)[1]

    # Same bill: our text carries this number, or title and sponsor agree with our record
    ours = Path(row["text_file"]).read_text("utf-8", "replace") if row["text_file"] and Path(row["text_file"]).exists() else row["text_start"]
    ours = re.sub(r"<[^>]+>", "", ours)
    surname = re.split(r"[,(]", lead)[0].strip().lower()
    surname = surname.split()[-1] if senate and surname else surname
    sponsor_ok = surname != "" and surname in (row["sponsor"] + " " + ours[:3000]).lower()
    shared = len(words(title + " " + description) & words(row["title"] + " " + ours)) / max(1, len(words(title + " " + description)))
    log = {"uuid": uuid, "found": "TRUE", "page_title": description}
    numbered = re.search(rf"{LONG_KINDS[kind]}S? NOS?\. ?[\d, &]*\b{number}\b", ours[:3000]) is not None
    # with no text of ours to compare, the SLES sponsor and an election subject have to agree
    subject_ok = ours.strip() == "" and re.search(r"elect|vot|ballot|candid|campaign|primary|for offices", title + " " + description, re.I) is not None
    if not ((sponsor_ok and (numbered or subject_ok or shared >= 0.3)) or (not row["sponsor"] and shared >= 0.6)):
        return log | {"same_bill": "NA", "note": f"not confirmed: page sponsor {lead}, shared words {shared:.2f}"}

    # Sponsors: the introduced text names everyone; the bill page only the first two
    if senate:
        people = introducers(ours)
    else:
        link = re.search(r"(?:/billtracking/)([^\"'>]*biltxt[^\"'>]*intro[^\"'>]*\.htm)", page, re.I)
        intro = fetch(link[1].strip(), f"intro/{uuid}.htm") if link else None
        people = introducers(text_of(read(intro))) if intro else introducers(ours)
    lead_surname = re.split(r"[,(]", lead)[0].strip()
    sponsors = [{"sponsor_name": re.sub(r'\s*"[^"]*"', "", lead).strip().upper(), "sponsor_type": "sponsor"}]
    if people and lead_surname.split()[-1].lower() in people[0].lower():
        sponsors += [{"sponsor_name": member(p, year)["name"], "sponsor_type": "cosponsor"} | ({"district": member(p, year)["district"]} if "district" in member(p, year) else {}) for p in people[1:]]
    else:
        notes.append("lead sponsor only")

    # Votes: journal roll calls that name this bill, plus tallies the history gives
    roll_calls, mentions = journals
    tallies = action_tallies(history)
    wanted = {(t["date"], t["yeas"], t["nays"]) for t in tallies if t["chamber"] == "H"}
    votes = []
    for v in roll_calls:
        bills = v["named"] or v["pending"]
        # a vote on combined bills counts for the first; for the others only if their own history lists it
        if bills and (bills[0] == bill or (bill in bills and (v["date"], v["yeas"], v["nays"]) in wanted)):
            votes.append({k: v[k] for k in ("date", "description", "yeas", "nays", "other", "roll_call")} | {"chamber": "H"})
    left = list(votes)
    for t in tallies:
        match = next((v for v in left if t["chamber"] == "H" and (v["date"], v["yeas"], v["nays"]) == (t["date"], t["yeas"], t["nays"])), None)
        if match:
            left.remove(match)
        else:
            votes.append(t)
            if t["chamber"] == "H":
                notes.append(f"House tally {t['yeas']}-{t['nays']} of {t['date']} not found in the journal")
    votes.sort(key=lambda v: v["date"])

    status = status_of(last, history, kind)
    if senate:
        later = [d for d in mentions.get(bill, []) if (d - history[0]["date"]).days > 1]
        if later and not status.startswith(("Enacted", "Vetoed")):
            notes.append(f"House journal mentions the bill until {max(later)}, after the page's last action")
        # an action in the House means the Senate has already passed the bill
        committee = history[0]["chamber"] != "H" and re.search(r"Referred|Hearing|First Read|Voted Do Pass|Withdrawn|Prefiled|Committee", last, re.I) and not re.search(r"Calendar|Third Read|Perfect|Formal|Informal|Reported", last, re.I)
        if not votes and (later or not committee):
            covered = "none"
    elif not history:
        covered = "member" if votes else "none"
        notes.append("no action page")

    if uuid in NO_SENATE_VOTES:
        covered = "none"
        notes.append(NO_SENATE_VOTES[uuid])

    ids = {"uuid": uuid, "state": "MO", "session": f"{year} Regular Session", "state_bill_id": bill}
    write_json("bill_metadata", uuid, ids | {"title": title, "description": description, "status": status, "state_url": SITE + path, "votes_covered": covered})
    write_json("bill_history", uuid, ids | {"history": [
        {"date": h["date"], "action": {"H": "House: ", "S": "Senate: "}.get(h["chamber"], "") + "; ".join([h["action"]] + h["details"])} for h in history]})
    write_json("sponsors", uuid, ids | {"sponsors": sponsors})
    for old in OUT.glob(f"votes/{uuid}_*.json"):
        old.unlink()
    for i, v in enumerate(votes, 1):
        write_json("votes", f"{uuid}_{v['date']:%Y%m%d}_{i}", ids | {k: v[k] for k in ("chamber", "date", "description", "yeas", "nays", "other", "roll_call")})
    return log | {"same_bill": "TRUE", "status": status, "sponsors": len(sponsors), "actions": len(history), "votes": len(votes),
                  "member_votes": sum(bool(v["roll_call"]) for v in votes), "note": "; ".join(notes)}


# Bills to scrape ---------------------------------------------------------
def main():
    with open(OUT / "MO_bills_to_process.csv", newline="", encoding="utf-8") as file:
        bills = list(csv.DictReader(file))
    fields = ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"]
    results, journals, loaded = [], None, None
    for row in sorted(bills, key=lambda r: int(r["year"])):
        if row["year"] != loaded:
            journals, loaded = load_journals(int(row["year"])), row["year"]
        try:
            results.append(scrape_bill(row, journals))
        except Exception as error:
            results.append({"uuid": row["uuid"], "found": "NA", "same_bill": "NA", "note": f"failed: {error!r}"})
        r = results[-1]
        print(r["uuid"], r["found"], r.get("votes", ""), r.get("member_votes", ""), r.get("status", ""), "|", r.get("note", ""), flush=True)
    with open(OUT / "MO_scrape_log.csv", "w", newline="", encoding="utf-8") as file:
        writer = csv.DictWriter(file, fields, restval="NA")
        writer.writeheader()
        writer.writerows(results)


if __name__ == "__main__":
    main()
