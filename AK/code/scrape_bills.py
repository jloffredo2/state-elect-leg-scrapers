##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build AK bill records (metadata, history, sponsors, votes), 2000-2008
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Source: the legislature's bill pages (BASIS) for history and sponsors, and the journal entry behind each tally for names.
# A vote is kept with names only when they add up to the journal's tally, and every tally in the history must turn up
# in the journal. Downloads are cached in AK/intermediate/html, one request a second. Needs curl.
# Usage (from the repo root): python3 AK/code/scrape_bills.py

import csv
import html
import json
import os
import re
import subprocess
import time
from collections import Counter, defaultdict
from urllib.parse import quote

csv.field_size_limit(10**9)
# BILL_FOLDER=AK/output_missing runs the bill list in that folder and writes there
OUT = os.environ.get("BILL_FOLDER", "AK/output")
CACHE = "AK/intermediate/html"
SITE = "https://www.akleg.gov"
LEGISLATURES = {"1999_2000": 21, "2001_2002": 22, "2003_2004": 23, "2005_2006": 24, "2007_2008": 25}
RESPONSES = {"YEAS": "Yea", "NAYS": "Nay", "EXCUSED": "Excused", "ABSENT": "Absent", "NOT VOTING": "NV", "ABSTAIN": "NV"}


def fetch(url, name):
    path = f"{CACHE}/{name}.html"
    if not os.path.exists(path):
        os.makedirs(CACHE, exist_ok=True)
        got = subprocess.run(["curl", "-sS", "-m", "90", "--retry", "2", "--retry-delay", "20", "-A", "Mozilla/5.0", "-w", "%{http_code}", "-o", path + ".part", url],
                             capture_output=True, text=True, check=True).stdout
        time.sleep(1.1)
        if got != "200":
            raise RuntimeError(f"{url}: HTTP {got}")
        os.replace(path + ".part", path)
    with open(path, errors="replace") as f:
        return f.read()


def plain(text):
    return re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", "", text))).strip()


# Bill page -----------------------------------------------------------------
def field(page, label):
    m = re.search(rf"<span>\s*{re.escape(label)}\s*</span>\s*<strong>(.*?)</strong>", page, re.S)
    return plain(m[1]) if m else ""


def read_actions(page):
    table = page[page.index('id="tab6_4"'):]
    out = []
    for row in re.findall(r"<tr class=\"(?:floor|committee)Action\".*?</tr>", table[:table.index("</table>")], re.S):
        date = re.search(r'datetime="([\d-]+)"', row)
        text = plain(re.search(r'data-label="Text"[^>]*>(.*?)</span>', row, re.S)[1])
        link = re.search(r"href='(/basis/Journal/Pages/[^'#]+)", row)
        if text and date and not re.search(r"^\([HS]\) Minutes \(", text):
            out.append({"date": date[1], "text": text, "link": html.unescape(link[1]) if link else None})
    return out


def read_sponsors(text):
    if re.match(r"(HOUSE|SENATE|JOINT) ", text):
        return [{"sponsor_name": text, "sponsor_type": "committee"}]
    out = []
    for title, names in re.findall(r"\b(REPRESENTATIVE|SENATOR)S? (.*?)(?=\b(?:REPRESENTATIVE|SENATOR)S? |$)", text):
        # prime sponsors are printed in capitals
        out += [{"sponsor_name": clean_name(n), "sponsor_type": "sponsor" if n.strip().isupper() else "cosponsor", "chamber": "H" if title[0] == "R" else "S"}
                for n in names.split(",") if n.strip()]
    return out


def clean_name(name):
    name = re.sub(r"Kelly (Pete|Tim)\b", r"Kelly, \1", name)
    return re.sub(r"^(.+?),? ([A-Z])\.?$", r"\1, \2", re.sub(r"\s+", " ", name).strip(" .")).upper()


# Journal votes -------------------------------------------------------------
TALLY = re.compile(r"^ *YEAS: *(\d+) +NAYS: *(\d+)(.*)$", re.M)


def read_votes(page):
    text = html.unescape(re.sub(r"<[^>]+>", "", page[page.index("<pre"):page.rindex("</pre>")]))
    text = "\n".join(line.strip() for line in text.split("\n") if line.strip())
    # page headers, with the bill number repeated under them
    text = re.sub(r"(?:^|\n)\d{4}-\d\d-\d\d +(?:House|Senate) Journal.*(?:\n[HS](?:B|JR|CR) \d+(?=\n))?", "", text)
    votes = []
    for m in TALLY.finditer(text):
        tally = {"YEAS": int(m[1]), "NAYS": int(m[2])}
        tally.update({k.strip(): int(n) for k, n in re.findall(r"([A-Z][A-Z ]+?): *(\d+)", m[3])})
        tally.pop("VACANT", None)
        label = text[:m.start()].rsplit("result:", 1)[-1].strip().replace("\n", "; ") if "result:" in text[max(0, m.start() - 400):m.start()] else ""
        roll, after = [], text[m.end():].lstrip("\n")
        while True:
            part = re.match(r"(Yeas|Nays|Excused|Absent|Not Voting|Abstain)\w*: *((?:.|\n)*?)(?=\n(?:Yeas|Nays|Excused|Absent|Not Voting|Abstain)\w*:|\n[^\n]*(?:\bchanged\b|\bAnd so\b|\band so\b|\.$)|\n(?:The|Representative|Senator|President|Speaker|HB|SB|CS|SCS)\b|\Z)", after)
            if not part:
                break
            names = [clean_name(n) for n in re.sub(r"\s+", " ", part[2]).split(",") if n.strip(" .")]
            roll += [{"name": n, "response": RESPONSES[part[1].upper()]} for n in names]
            after = after[part.end():].lstrip("\n")
        outcome = re.search(r"and so,? (.*?)\.(?:\n|$|\s+[A-Z])", after[:900], re.S | re.I)
        counts = Counter(r["response"] for r in roll)
        expected = Counter()
        for k, n in tally.items():
            expected[RESPONSES[k]] += n
        complete = counts == +expected and len({r["name"] for r in roll}) == len(roll)
        votes.append({"label": label[-250:], "outcome": re.sub(r"\s+", " ", outcome[1]) if outcome else "", "tally": tally, "roll": roll if complete else []})
    return votes


def printed_tally(text):
    """Y36 N- E2 A4 in a history row"""
    text = re.sub(r"\b(\d+)([EA])\b", r"\2\1", text)  # printed the wrong way round once
    found = {k: 0 if n == "-" else int(n) for k, n in re.findall(r"\b([YNEA])(\d+|-)(?=\s|$)", text)}
    return (found.get("Y", 0), found.get("N", 0), found.get("E", 0), found.get("A", 0)) if "Y" in found or "N" in found else None


def collect_votes(actions, legislature, key):
    votes, notes, pages = defaultdict(list), [], set()
    for action in actions:
        want = printed_tally(action["text"])
        if not want:
            continue
        chamber = action["text"][1]
        day = (action["date"], chamber)

        def unmatched():
            seen = Counter((v["tally"]["YEAS"], v["tally"]["NAYS"], v["tally"].get("EXCUSED", 0), v["tally"].get("ABSENT", 0)) for v in votes[day])
            need = Counter(t for a in actions if (a["date"], a["text"][1]) == day and (t := printed_tally(a["text"])))
            return need[want] > seen[want]
        if unmatched() and action["link"] and action["link"] not in pages:
            pages.add(action["link"])
            number = re.search(r"Page=(\d+)", action["link"])[1]
            page = fetch(SITE + quote(action["link"], safe="/?&="), f"journal_{legislature}_{chamber}_{number}_{key}")
            for vote in read_votes(page):
                if vote not in votes[day]:
                    votes[day].append(vote)
        if unmatched():
            notes.append(f"{chamber} {action['date']}: '{action['text'][4:]}' has no journal vote with that count")
    return votes, notes


# Write ---------------------------------------------------------------------
def write(folder, name, ids, body):
    path = f"{OUT}/{folder}/{name}.json"
    with open(path + ".part", "w") as f:
        json.dump({**ids, **body}, f, indent=2, ensure_ascii=False)
    os.replace(path + ".part", path)


def main():
    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        os.makedirs(f"{OUT}/{folder}", exist_ok=True)
    with open(f"{OUT}/AK_bills_to_process.csv") as f:
        bills = list(csv.DictReader(f))
    twins = defaultdict(list)
    for bill in bills:
        m = re.match(r"([HS])(JR|CR)?R?(\d+)$", bill["uuid"][6:])
        bill["key"] = f"{m[1]}{m[2] or 'B'}{m[3]}"
        twins[bill["term"], bill["key"]].append(bill["uuid"])
    log, produced = [], set()
    for bill in bills:
        uuid, key, legislature = bill["uuid"], bill["key"], LEGISLATURES[bill["term"]]
        url = f"{SITE}/basis/Bill/Detail/{legislature}?Root={key}"
        page = fetch(url, f"{legislature}_{key}")
        row = {"uuid": uuid, "found": "TRUE", "same_bill": "", "page_title": field(page, "Title"), "status": "", "sponsors": "", "actions": "", "votes": "", "member_votes": "", "note": ""}
        log.append(row)
        if field(page, "Bill").replace(" ", "") != key:
            row["found"] = "FALSE"
            continue
        words = set(re.findall(r"[a-z]{4,}", row["page_title"].lower()))
        ours = set(re.findall(r"[a-z]{4,}", (bill["text_start"] or bill["title"]).lower()))
        notes = [f"same bill as {u}" for u in twins[bill["term"], key] if u != uuid]
        if len(words & ours) / max(1, len(words)) < 0.5:
            row["note"] = "page title does not match our text"
            continue
        row["same_bill"] = "TRUE"
        actions = read_actions(page)
        votes, missing = collect_votes(actions, legislature, key)
        current = field(page, "Current Status")
        status = f"Enacted: {current}" if re.match(r"CHAPTER|LEGIS RESOLVE", current) else f"Vetoed: {current}" if "VETO" in current else None
        ids = {"uuid": uuid, "state": "AK", "session": f"{legislature} ({bill['term'].replace('_', '-')})", "state_bill_id": key}
        sponsors = read_sponsors(field(page, "Sponsor(S)"))
        houses = {"H": "House: ", "S": "Senate: "}
        history = [{"date": a["date"], "action": houses.get(a["text"][1:2], "") + re.sub(r"^\([HS]\) ", "", a["text"])} for a in actions]
        status = status or history[-1]["action"]
        write("bill_metadata", uuid, ids, {"title": row["page_title"], "description": field(page, "Short Title"), "status": status, "state_url": url, "votes_covered": "member"})
        write("bill_history", uuid, ids, {"history": history})
        write("sponsors", uuid, ids, {"sponsors": sponsors})
        n = named = 0
        for (date, chamber), found in sorted(votes.items()):
            for vote in found:
                n += 1
                named += bool(vote["roll"])
                tally = vote["tally"]
                if not vote["roll"]:
                    notes.append(f"{chamber} vote {date}: names do not add up to the tally, tally only")
                name = f"{uuid}_{date.replace('-', '')}_{n}"
                write("votes", name, ids, {"chamber": chamber, "date": date, "description": ". ".join(p for p in (vote["label"], vote["outcome"]) if p), "yeas": tally["YEAS"], "nays": tally["NAYS"],
                                           "other": sum(tally.values()) - tally["YEAS"] - tally["NAYS"], "roll_call": vote["roll"]})
                produced.add(name + ".json")
        row.update(status=status, sponsors=len(sponsors), actions=len(actions), votes=n, member_votes=named, note="; ".join(notes + missing))
    with open(f"{OUT}/AK_scrape_log.csv", "w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=list(log[0]))
        writer.writeheader()
        writer.writerows(log)
    stale = set(os.listdir(f"{OUT}/votes")) - produced
    if stale:
        print("vote files no longer produced:", sorted(stale))
    print(sum(r["found"] == "TRUE" for r in log), "of", len(log), "bills found")


if __name__ == "__main__":
    main()
