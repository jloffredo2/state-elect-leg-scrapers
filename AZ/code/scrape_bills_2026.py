##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Add AZ bills that never got a floor or committee action, which scrape_bills.py cannot write
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Source: the legislature's public API, apps.azleg.gov/api (no key). Replies are cached in AZ/intermediate.
# Usage (from the repo root): python3 AZ/code/scrape_bills_2026.py

import csv
import json
import os
import re
import time
from datetime import datetime
from pathlib import Path

import requests

API = "https://apps.azleg.gov/api"
CACHE = Path("AZ/intermediate")
# BILL_FOLDER=AZ/output_missing runs the bill list in that folder and writes there
OUT = Path(os.environ.get("BILL_FOLDER", "AZ/output_2026"))


def ask(path, name):
    file = CACHE / f"{name}.json"
    if not file.exists():
        file.parent.mkdir(parents=True, exist_ok=True)
        time.sleep(1)
        reply = requests.get(f"{API}/{path}", headers={"User-Agent": "Mozilla/5.0"}, timeout=80)
        reply.raise_for_status()
        reply.json()
        file.write_bytes(reply.content)
    return json.loads(file.read_text(encoding="utf-8"))


def write(folder, name, content):
    (OUT / folder).mkdir(parents=True, exist_ok=True)
    (OUT / folder / f"{name}.json").write_text(json.dumps(content, indent=2, ensure_ascii=False), encoding="utf-8")


def scrape_bill(row, sessions):
    uuid, number = row["uuid"], re.sub(r"^([HS])(CR)?", lambda m: m[1] + (m[2] or "B"), row["bill_num"])
    session = next(s for s in sessions if s["Name"].startswith(row["year"]) and "Regular" in s["Name"])
    bill = ask(f"Bill/?billNumber={number}&sessionId={session['SessionId']}", f"{uuid}_bill")
    sponsors = ask(f"BillSponsor/?id={bill['BillId']}", f"{uuid}_sponsors")
    actions = ask(f"BillStatusOverview/?billNumber={number}&sessionId={session['SessionId']}", f"{uuid}_actions")
    log = {"uuid": uuid, "found": "TRUE", "page_title": bill["ShortTitle"]}
    if bill["ShortTitle"].lower() != row["title"].lower():
        return log | {"same_bill": "NA", "note": "title differs"}
    if actions:
        return log | {"same_bill": "TRUE", "note": "has actions: use scrape_bills.py"}
    ids = {"uuid": uuid, "state": "AZ", "session": session["Name"], "state_bill_id": number}
    filed = datetime.strptime(bill["DateIntroduced"], "%m/%d/%Y").date().isoformat()
    status = bill["FinalDisposition"]
    write("bill_metadata", uuid, ids | {"title": bill["ShortTitle"], "description": bill["Description"], "status": status, "votes_covered": "member",
                                        "state_url": f"https://apps.azleg.gov/BillStatus/BillOverview/{bill['BillId']}?SessionId={session['SessionId']}"})
    write("bill_history", uuid, ids | {"history": [{"date": filed, "action": f"{'House' if number[0] == 'H' else 'Senate'}: Filed; {status[0].lower()}{status[1:]}"}]})
    write("sponsors", uuid, ids | {"sponsors": [{"sponsor_name": s["Legislator"]["MemberShortName"], "sponsor_type": "sponsor" if "Prime" in s["SponsorType"] else "cosponsor"} for s in sponsors]})
    return log | {"same_bill": "TRUE", "status": status, "sponsors": len(sponsors), "actions": 1, "votes": 0, "member_votes": 0, "note": "no action after filing"}


# Bills to scrape ---------------------------------------------------------
if __name__ == "__main__":
    sessions = json.loads(Path("AZ/code/arizona_session_ids.json").read_text())
    log = [scrape_bill(row, sessions) for row in csv.DictReader(open(OUT / "AZ_bills_to_process.csv", encoding="utf-8"))]
    (OUT / "votes").mkdir(parents=True, exist_ok=True)
    with open(OUT / "AZ_scrape_log.csv", "w", newline="", encoding="utf-8") as out:
        writer = csv.DictWriter(out, ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"], restval="NA")
        writer.writeheader()
        writer.writerows(log)
