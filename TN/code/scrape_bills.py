##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape TN bills (metadata, history, sponsors, votes), 2001-2008
## Date: December 2026
## Author: Joe Loffredo
##################################################

# The 102nd-104th General Assemblies' pages give only tallies, in the history. The 105th's also name the members, but the
# site leaves out at least 11 representatives and 2 senators throughout, so a list is kept only when it equals the printed tally.
# A bill page also shows its companion's history and votes: only those under the bill's own number are kept.
# Usage (from the repo root): python3 TN/code/scrape_bills.py

import csv, json, re, time
from datetime import datetime
from pathlib import Path
import requests
from bs4 import BeautifulSoup

OUT = Path("TN/output")
CACHE = Path("TN/intermediate/html")
SITE = "https://wapp.capitol.tn.gov/apps/BillInfo/Default"
ASSEMBLY = {"2001_2002": 102, "2003_2004": 103, "2005_2006": 104, "2007_2008": 105}
session = requests.Session()
session.headers["User-Agent"] = "Mozilla/5.0"
CACHE.mkdir(parents=True, exist_ok=True)


# Functions ----
def fetch(url, file):
    """Cached page; raises unless the server sends a bill-information page."""
    if not file.exists():
        for attempt in range(4):
            time.sleep(1)
            try:
                r = session.get(url, timeout=60)
            except requests.RequestException:
                r = None
            if r is not None and r.status_code == 200 and "billInfoHeading" in r.text:
                tmp = file.with_suffix(".tmp")
                tmp.write_text(r.text, encoding="utf-8")
                tmp.rename(file)
                break
            if r is not None and r.status_code in (403, 429):
                raise RuntimeError(f"refused: {url} {r.status_code}")
            time.sleep(5 * 2**attempt)
        else:
            raise RuntimeError(f"failed: {url}")
    return file.read_text(encoding="utf-8")


def page_number(bill_num):
    kind, number = re.match(r"(H|S|HJR|SJR)R?(\d+)$", bill_num).groups()
    return {"H": "HB", "S": "SB"}.get(kind, kind) + number.zfill(4)


# Members whom the site tells apart by county
COUNTY = {"Brooks (Shelby)": "BROOKS, HENRI", "Brooks (Knox)": "BROOKS, HARRY", "Turner (Shelby)": "TURNER, LARRY", "Turner (Ham)": "TURNER, BRENDA",
          "Davis (Wash)": "DAVIS, DAVID", "Jones U (Shel)": "JONES, U", "Cole (Dyer)": "COLE, RONNIE"}


def squish(x):
    return re.sub(r"\s+", " ", x).strip()


def clean_name(x):
    """"DeBerry J" -> "DEBERRY, J" """
    x = squish(x).lstrip("*")
    if x in COUNTY:
        return COUNTY[x]
    x = re.sub(r"^Mr\.? Speaker |^Madam Speaker |^Speaker ", "", x)
    x = re.sub(r"[ ,]+([A-Z])\.?$", r", \1", x)
    return x.upper().rstrip(".")


def split_names(x):
    x = re.sub(r"Person, Curtis", "Person; Curtis", x)
    x = re.sub(r", ([A-Z])\.", r" \1.", x)
    return [clean_name(n).replace("PERSON; CURTIS", "PERSON, CURTIS") for n in x.split(",") if squish(n)]


def iso(x):
    return datetime.strptime(x, "%m/%d/%Y").strftime("%Y-%m-%d")


def parse_history(soup, own):
    """Oldest action first, each with the chamber that took it."""
    rows = [[squish(c.get_text(" ")) for c in r.find_all("td")] for r in soup.find(id="gvBillActionHistory").find_all("tr")]
    actions, chamber = [], own
    for text, date in reversed([r for r in rows if len(r) == 2]):
        if re.match(r"Signed by Governor|Effective|Pub\. Ch|Became Pub|Comp\. became|Returned by Gov|Vetoed|Transmitted to Gov|Bills? transmitted", text, re.I):
            side = None
        else:
            move = (re.search(r"(?:Passed|Failed to pass|Signed by|Failed In|Adopted by) (H|S)\b", text) or re.match(r"(H|S)\. ", text)
                    or re.search(r"ref\. to:? +(S)\. |on (S|H)\. |on (Sen)\. |in (S)\. ", text))
            arrival = re.match(r"Rcvd\. from (H|S)\.", text)
            if arrival:
                chamber = {"H": "S", "S": "H"}[arrival[1]]
            elif move and not re.match(r"Signed", text):
                chamber = next(g for g in move.groups() if g)[0]
            side = move[1] if move and re.match(r"Signed", text) else chamber
        actions.append({"date": iso(date), "chamber": side, "text": text})
    return actions


def parse_tallies(actions):
    votes = []
    for a in actions:
        m = re.search(r"Ayes,? (\d+),? Nays,? (\d+)(?:,? PNV,? (\d+))?", a["text"])
        if m:
            total = sum(int(x or 0) for x in m.groups())
            # the Senate has 33 seats and the House's quorum is 66; House committee counts never reach the history
            chamber = "H" if total > 33 else "S"
            named = re.search(r"(?:Passed|pass|Failed In) (H|S)\b|ref\. to S|^(H|S)\. ", a["text"])
            if 33 < total < 66 or (named and (named[1] or named[2] or "S") != chamber):
                raise ValueError(f"chamber unclear: {a['text']}")
            a["chamber"] = chamber
            votes.append({"chamber": chamber, "date": a["date"], "description": a["text"], "yeas": int(m[1]), "nays": int(m[2]), "other": int(m[3] or 0), "roll_call": []})
    return votes


def parse_votes(soup, page):
    """Recorded votes under the bill's own number, and notes on lists that do not add up."""
    votes, notes, listed = [], [], 0
    for panel, chamber in (("House Votes", "H"), ("Senate Votes", "S")):
        box = soup.find(attrs={"aria-label": panel})
        text = squish(box.find("p").get_text(" "))
        # every entry opens with "HB2211 by Odom - "
        entries = re.split(r"(?=\b(?:HB|SB|HJR|SJR)\d{4} by [^-]{2,40} - )", text)
        for e in entries:
            tally = re.search(r"Ayes\.{3,}(\d+) Noes\.{3,}(\d+)(?: Present and not voting\.{3,}(\d+))?", e)
            if not e.startswith(page + " by ") or not tally:
                continue
            head = e[: tally.start()]
            date = re.findall(r"\d{1,2}/\d{1,2}/\d{4}", head)[-1]
            counts = [int(x or 0) for x in tally.groups()]
            members, complete = [], True
            for label, response, n in (("voting Aye were", "Yea", counts[0]), ("voting No were", "Nay", counts[1]), ("present and not voting were", "NV", counts[2])):
                m = re.search(label + r": (.*?) ?-- ?(\d+)\.", e)
                names = split_names(m[1]) if m else []
                complete &= len(names) == n
                members += [{"name": x, "response": response} for x in names]
            if len({m["name"] for m in members}) < len(members):
                complete = False
            description = squish(head.split(" - ", 1)[1])
            if any((v["chamber"], v["date"], v["description"], v["yeas"], v["nays"]) == (chamber, iso(date), description, *counts[:2]) for v in votes):
                continue  # the site repeats some entries
            listed += not complete
            votes.append({"chamber": chamber, "date": iso(date), "description": description, "yeas": counts[0], "nays": counts[1], "other": counts[2], "roll_call": members if complete else []})
    if listed:
        notes.append(f"{listed} vote(s) with an incomplete member list on the site, tally only")
    return votes, notes


def status_of(actions):
    text = " | ".join(a["text"] for a in actions)
    if re.search(r"(^|\| )(Became )?Pub\. ?Ch|Signed by Governor|Became law|without signature", text, re.I):
        return "Enacted"
    if re.search(r"veto", text, re.I):
        return "Vetoed"
    return actions[-1]["text"]


def write(x, folder, name):
    path = OUT / folder / f"{name}.json"
    path.parent.mkdir(exist_ok=True)
    path.write_text(json.dumps(x, indent=2, ensure_ascii=False))


def words(x):
    return set(re.findall(r"[a-z]{4,}", x.lower()))


# Download and build output ----
bills = list(csv.DictReader(open(OUT / "TN_bills_to_process.csv")))
twins = {}
for b in bills:
    b["page"], b["ga"] = page_number(b["bill_num"]), ASSEMBLY[b["term"]]
    twins.setdefault((b["ga"], b["page"]), []).append(b["uuid"])

log = []
for b in bills:
    url = f"{SITE}?BillNumber={b['page']}&GA={b['ga']}"
    row = {"uuid": b["uuid"], "found": "NA", "same_bill": "NA", "page_title": "", "status": "", "sponsors": 0, "actions": 0, "votes": 0, "member_votes": 0, "note": ""}
    log.append(row)
    soup = BeautifulSoup(fetch(url, CACHE / f"{b['ga']}_{b['page']}.html"), "html.parser")
    abstract = soup.find(class_="abstract-container")
    table = soup.find(id="gvBillActionHistory")
    if not abstract or not table or b["page"] not in table.get_text():
        row |= {"found": "FALSE", "note": "no such bill on the site"}
        continue
    title = squish(re.split(rf"(?:{b['page']}|Companion bill) has been assigned", abstract.get_text(" "))[0])
    prime = clean_name(re.sub(r"^by", "", squish(soup.find(id="udpBillInfo").h2.small.div.get_text(" ")))) if soup.find(id="udpBillInfo").h2.small else ""
    others = split_names(squish(soup.find(id="divCoPrimeSponsors").get_text(" ")))
    mine, ours = words(title), words(b["text_start"])
    overlap = len(mine & ours) / max(1, min(len(mine), len(ours)))
    row |= {"found": "TRUE", "page_title": title}
    notes = [f"same bill as {u}" for u in twins[(b["ga"], b["page"])] if u != b["uuid"]]
    if overlap < 0.6 or (b["sponsor"] and prime.split(",")[0] not in b["sponsor"].upper()):
        row["note"] = "; ".join([f"abstract overlap {overlap:.2f}, sponsor {prime} / {b['sponsor']}", *notes])
        if overlap < 0.6:
            continue
    row["same_bill"] = "TRUE"

    actions = parse_history(soup, b["page"][0])
    votes, issues = parse_votes(soup, b["page"])
    for t in parse_tallies(actions):
        near = [v for v in votes if (v["chamber"], v["date"]) == (t["chamber"], t["date"]) and not v.get("seen")]
        match = [v for v in near if (v["yeas"], v["nays"]) == (t["yeas"], t["nays"])]
        # the two records of one vote can differ by a member or two
        match = match or [v for v in near if abs(v["yeas"] - t["yeas"]) + abs(v["nays"] - t["nays"]) <= 2]
        # a committee report can reach the history a few days before or after the vote page's date
        if not match and t["description"].startswith("Rec. for pass"):
            days = lambda v: abs((datetime.fromisoformat(v["date"]) - datetime.fromisoformat(t["date"])).days)
            match = [v for v in votes if "COMMITTEE" in v["description"] and not v.get("seen") and days(v) <= 3 and (v["chamber"], v["yeas"], v["nays"]) == (t["chamber"], t["yeas"], t["nays"])]
        if match:
            match[0]["seen"] = True
            if (match[0]["yeas"], match[0]["nays"]) != (t["yeas"], t["nays"]):
                issues.append(f"{t['chamber']} {t['date']}: vote page {match[0]['yeas']}-{match[0]['nays']}, history {t['yeas']}-{t['nays']}")
        else:
            votes.append(t | {"seen": True})
    votes = [{k: x for k, x in v.items() if k != "seen"} for v in sorted(votes, key=lambda v: v["date"])]

    status = status_of(actions)
    floor = any(re.match(r"Passed [HS]|Adopted", a["text"]) for a in actions)
    covered = "none" if floor and not votes else "tally"
    session_name = re.search(r"\d+\w\w General Assembly \(\d{4}-\d{4}\)", soup.find(id="billInfoHeading").get_text(" "))[0]
    ids = {"uuid": b["uuid"], "state": "TN", "session": session_name, "state_bill_id": b["page"]}
    label = {"H": "House: ", "S": "Senate: ", None: ""}
    write(ids | {"title": title, "description": title, "status": status, "state_url": url, "votes_covered": covered}, "bill_metadata", b["uuid"])
    write(ids | {"history": [{"date": a["date"], "action": label[a["chamber"]] + a["text"]} for a in actions]}, "bill_history", b["uuid"])
    people = [{"sponsor_name": prime, "sponsor_type": "sponsor"}] if prime else []
    people += [{"sponsor_name": x, "sponsor_type": "cosponsor"} for x in dict.fromkeys(others) if x != prime]
    write(ids | {"sponsors": people}, "sponsors", b["uuid"])
    for i, v in enumerate(votes, 1):
        write(ids | v, "votes", f"{b['uuid']}_{v['date'].replace('-', '')}_{i}")
    row |= {"status": status, "sponsors": len(people), "actions": len(actions), "votes": len(votes),
            "member_votes": sum(bool(v["roll_call"]) for v in votes), "note": "; ".join(filter(None, [row["note"], *notes, *issues]))}

with open(OUT / "TN_scrape_log.csv", "w", newline="") as f:
    writer = csv.DictWriter(f, log[0].keys())
    writer.writeheader()
    writer.writerows(log)
print(f"{sum(r['same_bill'] == 'TRUE' for r in log)} of {len(log)} bills; {sum(r['votes'] for r in log)} votes, {sum(r['member_votes'] for r in log)} with members")
