##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape NV bills our tables lack, and bills whose earlier member lists are one name short, 1999-2011
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Source: the legislature's session archive, archive.leg.state.nv.us (bill lists, bill history pages, vote pages).
# The pages are saved copies of the old "history.cfm" pages, with "@" in place of "?". Cached in NV/intermediate/archive.
# Usage (from the repo root): python3 NV/code/scrape_bills_2026.py

import csv
import html
import json
import re
import time
from datetime import datetime
from pathlib import Path

import requests
from bs4 import BeautifulSoup

SITE = "https://archive.leg.state.nv.us/Session"
CACHE = Path("NV/intermediate/archive")
OUT = Path("NV/output_2026")
OLD = Path("NV/output/votes.json")
SESSIONS = {1999: "70th1999", 2001: "71st2001", 2003: "72nd2003", 2005: "73rd2005", 2007: "74th2007", 2009: "75th2009", 2011: "76th2011"}


def fetch(session, page):
    """Cached page of a session's Reports folder; None when the archive has no such page."""
    file = CACHE / session / (re.sub(r"[^\w.@=-]+", "_", page))
    missing = file.with_name(file.name + ".404")
    if missing.exists():
        return None
    if not file.exists():
        file.parent.mkdir(parents=True, exist_ok=True)
        for attempt in range(4):
            time.sleep(1 + 5 * attempt)
            try:
                reply = requests.get(f"{SITE}/{session}/Reports/{page}", headers={"User-Agent": "Mozilla/5.0"}, timeout=60)
            except requests.RequestException:
                continue
            if reply.status_code == 404:
                missing.touch()
                return None
            if reply.status_code == 200:
                file.write_bytes(reply.content)
                break
        else:
            raise RuntimeError(f"no answer: {page}")
    raw = file.read_bytes()
    try:
        text = raw.decode("utf-8")
    except UnicodeDecodeError:
        text = raw.decode("cp1252", errors="replace")
    return text.replace("\u00a0", " ").replace("&nbsp;", " ")


def bill_list(session):
    """{bill label: [history pages]}; a star marks a resolution carried over from the session before."""
    found = {}
    for kind in range(1, 10):
        page = fetch(session, f"HistListBills@DoctypeID={kind}.html") or fetch(session, f"HistListBills@Doctype={kind}.html")
        for link, label in re.findall(r"HREF=\"?(history@ID=\d+\.html)\"?>\s*([A-Z]+\d+\**)\s*<", page or "", re.I):
            found.setdefault(label.rstrip("*"), []).append((link, label))
    return found


def day(text, year):
    text = re.sub(r"[.,\s-]+", " ", text).strip()
    for form, value in (("%b %d %Y", text), ("%B %d %Y", text), ("%b %d %Y", f"{text} {year}"), ("%B %d %Y", f"{text} {year}")):
        try:
            return datetime.strptime(value, form).date().isoformat()
        except ValueError:
            pass
    return None


def flat(node):
    return " ".join(node.get_text(" ").split())


def last_first(name):
    """"Barbara K. Cegavske" -> "Cegavske, Barbara K."; suffixes stay with the surname."""
    parts = name.replace(",", " ").split()
    suffix = [parts.pop()] if parts[-1].rstrip(".") in ("Jr", "Sr", "II", "III") else []
    start = len(parts) - 1
    while start > 1 and parts[start - 1].lower() in ("de", "la", "van", "von", "st."):
        start -= 1
    return f"{' '.join(parts[start:] + suffix)}, {' '.join(parts[:start])}"


def read_vote(session, link, year):
    page = BeautifulSoup(fetch(session, html.unescape(link)), "lxml")
    head = flat(page.find("font", size="+2"))
    motion = re.search(r"\bon (Assembly|Senate)\s+(.*?)\s+at .*?on (\d\d)-(\d\d)", head)
    count = dict((k.lower(), int(n)) for n, k in re.findall(r"(\d+) (Yea|Nay|Excused|Not Voting|Absent)", flat(page.find("center"))))
    members = []
    for row in page.find_all("tr"):
        cells = [flat(c) for c in row.find_all("td", recursive=False)]
        if len(cells) == 2 and cells[1] in ("Yea", "Nay", "Excused", "Not Voting", "No vote", "Absent"):
            members.append({"name": last_first(cells[0]), "response": "NV" if cells[1] in ("Not Voting", "No vote") else cells[1]})
    tally = {k: sum(m["response"].lower() == ("nv" if k == "not voting" else k) for m in members) for k in count}
    full = tally == count and len({m["name"] for m in members}) == len(members)
    return {"chamber": motion.group(1)[0].replace("A", "H"), "date": f"{year}-{motion.group(3)}-{motion.group(4)}", "description": motion.group(2),
            "yeas": count["yea"], "nays": count["nay"], "other": sum(count.values()) - count["yea"] - count["nay"], "roll_call": members if full else []}


def read_bill(session, link, year):
    text = fetch(session, link)
    page = BeautifulSoup(text, "lxml")
    body = re.sub(r"\s+", " ", page.get_text(" "))
    summary = next((flat(i) for i in page.find_all(["em", "i"]) if "BDR" in flat(i)), None)
    by = re.search(r"Introduced on:?\s*([A-Z][a-z]{2,8}\.? ?\d+, ?\d{4})\s*By:?\s*(.*?)\s*(?:" + re.escape(summary[:40] if summary else "Fiscal Note") + r"|Fiscal Note)", body)
    sponsors = re.sub(r"^\W*Bolded name indicates primary sponsorship\W*", "", by.group(2)).strip(" ,") if by else ""
    bold = {flat(b).strip(" ,.") for b in page.find_all(["b", "strong"])}
    votes = [read_vote(session, v, year) for v in dict.fromkeys(re.findall(r"HREF=[\"']?(BillVote@[^\s\"'>]+\.html)", text, re.I))]
    listed = [int(x) for x in re.findall(r"(?:Yea (\d+) ?,)", body)] or [int(x) for x in re.findall(r"(\d+) Yea ?,", body)]
    actions, date = [], None
    for node in page.find_all(["a", "b", "strong", "p", "td", "li"]):
        if node.name == "li":
            if date and flat(node):
                actions.append((date, flat(node)))
        elif re.fullmatch(r"[A-Z][a-z]{2}\.?[ -]?\d\d?, ?\d{4}", flat(node)) and node.find_parent("li") is None:
            date = day(flat(node), year)
    return {"summary": summary, "by": sponsors, "bold": bold, "introduced": day(by.group(1), year) if by else None,
            "votes": votes, "listed": listed, "actions": actions, "url": f"{SITE}/{session}/Reports/{link}"}


def words(text):
    return {w[:6] for w in re.findall(r"[a-z]{5,}", (text or "").lower())} - {"relati", "making", "variou", "nevada", "provis", "act"}


def final_status(actions):
    said = " | ".join(a for _, a in actions)
    if re.search(r"veto", said, re.I):
        if re.search(r"notwithstanding|overrid", said, re.I) and re.search(r"Chapter \d+|Became law", said):
            return "Enacted (veto overridden)"
        if re.search(r"Vetoed by the Governor|vetoed", said, re.I):
            return "Vetoed"
    done = re.search(r"Approved by the Governor[^|]*|Chapter \d+[^|]*|(?:Enrolled and )?[Dd]elivered to Secretary of State[^|]*|File No\. \d+[^|]*", said)
    return f"Enacted - {done.group(0).strip()}" if done else actions[-1][1]


def sponsor_rows(by, bold):
    """Members are listed by surname, primary sponsors in bold; committees by name."""
    committee = re.compile(r"\b(?:committee|affairs|elections|judiciary|ways and means|finance|resources|education|commerce|taxation|transportation|health|operations|labor)\b", re.I)
    by = re.sub(r"\s*\(?by request\)?", "", by, flags=re.I)
    if committee.search(by):
        return [{"sponsor_name": by, "sponsor_type": "committee"}]
    people = [p for p in re.split(r",(?!\s*Jr)\s*|\s+and\s+|;", by) if p.strip()]
    people = [p.strip(" ,.") for p in people]
    primary = [p for p in people if p in bold] or people[:1]
    return [{"sponsor_name": p, "sponsor_type": "sponsor" if p in primary else "cosponsor"} for p in people]


def write(folder, name, content):
    (OUT / folder).mkdir(parents=True, exist_ok=True)
    (OUT / folder / f"{name}.json").write_text(json.dumps(content, indent=2, ensure_ascii=False))


def scrape_bill(bill, earlier):
    uuid, year = bill["uuid"], int(bill["uuid"][2:6])
    session = SESSIONS[year]
    kind, number = re.match(r"([AS](?:B|JR|CR|R)?)R?0*(\d+)$", bill["bill_num"]).groups()
    label = (kind + "B" if len(kind) == 1 else kind) + number
    pages = bill_list(session).get(label, [])
    log = {"uuid": uuid, "found": "FALSE"}
    if not pages:
        return log | {"note": f"{label} is not on the session's bill lists"}
    options = [(mark, read_bill(session, link, year)) for link, mark in pages]
    tallies = lambda votes: sorted((v["chamber"].replace("A", "H"), v["date"], v["yeas"], v["nays"]) for v in votes)
    text = bill["title"] + " " + (bill["text_start"] or "")[:1500]
    surname = (bill["sponsor"] or "").split(",")[0].lower()
    fits = []
    for mark, page in options:
        alike = len(words(page["summary"]) & words(text)) / max(1, len(words(page["summary"])))
        opening = (bill["text_start"] or "")[:250].lower()
        sponsor = bool(surname) and surname in page["by"].lower() or bool(page["by"]) and f"committee on {page['by'].lower()}" in opening
        if earlier is not None:
            good = bool(earlier) and tallies(earlier) == tallies(page["votes"])  # every date and tally of the earlier record
        else:
            good = alike >= 0.5 or sponsor
        fits.append((good, alike, mark, page))
    fits = [f for f in fits if f[0]]
    if len(fits) != 1:
        return log | {"found": "TRUE", "same_bill": "NA", "page_title": options[0][1]["summary"], "note": f"{len(fits)} of {len(options)} pages fit this bill"}
    _, _, mark, page = fits[0]
    kept = [v for v in page["votes"] if v["roll_call"]]
    if len(page["votes"]) != len(page["listed"]) or sorted(v["yeas"] for v in page["votes"]) != sorted(page["listed"]):
        raise RuntimeError("vote pages differ from the tallies on the bill page")
    ids = {"uuid": uuid, "state": "NV", "session": session, "state_bill_id": mark}
    status, sponsors = final_status(page["actions"]), sponsor_rows(page["by"], page["bold"])
    write("bill_metadata", uuid, ids | {"title": page["summary"], "description": page["summary"], "status": status, "state_url": page["url"], "votes_covered": "member"})
    house, rows = "House" if label[0] == "A" else "Senate", []
    for date, action in page["actions"]:
        if re.match(r"In (Senate|Assembly)", action):
            house = "Senate" if "Senate" in action[:10] else "House"
        rows.append({"date": date, "action": f"{house}: {action}"})
        moved = re.search(r"To (Senate|Assembly)\.?\)?$", action)
        if moved:
            house = "Senate" if moved.group(1) == "Senate" else "House"
    write("bill_history", uuid, ids | {"history": rows})
    write("sponsors", uuid, ids | {"sponsors": sponsors})
    for stale in (OUT / "votes").glob(f"{uuid}_*.json"):
        stale.unlink()
    for n, vote in enumerate(sorted(page["votes"], key=lambda v: v["date"]), 1):
        write("votes", f"{uuid}_{vote['date'].replace('-', '')}_{n}", ids | vote)
    return log | {"found": "TRUE", "same_bill": "TRUE", "page_title": page["summary"], "status": status, "sponsors": len(sponsors),
                  "actions": len(rows), "votes": len(page["votes"]), "member_votes": len(kept), "note": ""}


# Bills to scrape ---------------------------------------------------------
if __name__ == "__main__":
    bills = list(csv.DictReader(open(OUT / "NV_bills_to_process.csv", encoding="utf-8")))
    before = {(x["session"], x["state_bill_id"]): x["votes"] for x in json.loads(OLD.read_text())}
    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        (OUT / folder).mkdir(parents=True, exist_ok=True)
    log = []
    for bill in bills:
        try:
            earlier = before[(SESSIONS[int(bill["year"])], bill["bill_num"])] if bill["need"] == "repair" else None
            log.append(scrape_bill(bill, earlier))
        except RuntimeError as problem:
            log.append({"uuid": bill["uuid"], "found": "NA", "note": str(problem)})
    with open(OUT / "NV_scrape_log.csv", "w", newline="", encoding="utf-8") as out:
        writer = csv.DictWriter(out, ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"], restval="NA")
        writer.writeheader()
        writer.writerows(log)
    print(sum(r["found"] == "TRUE" for r in log), "of", len(log), "bills found")
