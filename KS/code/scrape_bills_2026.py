##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape the two Kansas election bills of the September 2013 special session
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Usage (from the repo root): python3 KS/code/scrape_bills_2026.py
# Needs pdftotext. One request a second; nothing is cached (six small files).

import csv
import html
import json
import re
import subprocess
import time
from datetime import datetime
from pathlib import Path

import requests

OUT = Path("KS/output_2026")
SITE = "https://kslegislature.gov/li_2013s/b2013_14"
web = requests.Session()
web.headers["User-Agent"] = "Mozilla/5.0"


def get(url):
    time.sleep(1)
    reply = web.get(url, timeout=60)
    reply.raise_for_status()
    return reply


def clean(text):
    return " ".join(html.unescape(re.sub(r"<[^>]+>", " ", text)).split())


def journals():
    """Text of the four daily journals (3 and 4 September, both chambers)."""
    texts = []
    for chamber in ("house", "senate"):
        for day in (3, 4):
            page = get(f"{SITE}/chamber/{chamber}/journals/2013/9/{day}/").text
            link = re.search(r'href="([^"]*daily_journal[^"]*\.pdf)"', page).group(1)
            pdf = get("https://kslegislature.gov" + link).content
            texts.append(subprocess.run(["pdftotext", "-layout", "-", "-"], input=pdf, capture_output=True, check=True).stdout.decode())
    return texts


def write(folder, uuid, content):
    (OUT / folder).mkdir(parents=True, exist_ok=True)
    (OUT / folder / f"{uuid}.json").write_text(json.dumps(content, indent=2, ensure_ascii=False), encoding="utf-8")


def scrape_bill(row, days):
    uuid, kind, number = row["uuid"], *re.match(r"([A-Z]+)(\d+)", row["bill_num"]).groups()
    url = f"{SITE}/measures/{kind.lower()}{number}/"
    page = get(url).text
    title = clean(re.search(r"Short Title.*?</h3>(.*?)</(?:p|div)>", page, re.S).group(1))
    sponsors = [clean(x) for x in re.findall(r"<a [^>]*>(.*?)</a>", re.search(r'id="introduce-tab-1">(.*?)</ul>', page, re.S).group(1), re.S)]
    cells = [[clean(c) for c in re.findall(r"<td[^>]*>(.*?)</td>", r, re.S)] for r in re.findall(r"<tr>(.*?)</tr>", re.search(r'id="history-tab-1">(.*?)</tbody>', page, re.S).group(1), re.S)]
    history = [{"date": datetime.strptime(c[0], "%a %d %b %Y").date().isoformat(), "action": f"{c[1]}: {c[2]}"} for c in cells[::-1]]
    entry = re.search(rf"\b{kind} {number}, (AN ACT .*?), by (?:Senator|Representative) ([\w-]+)\.", " ".join(" ".join(days).split()))
    same = bool(entry) and entry.group(2).lower() == row["sponsor"].lower() and sponsors[0].endswith(entry.group(2))
    log = {"uuid": uuid, "found": "TRUE", "same_bill": "TRUE" if same else "NA", "page_title": title}
    if not same:
        return log
    # no roll call may go unnoticed: each one in the journals stands under a motion naming its bill
    named = sum(len(re.findall(rf"\b{kind} {number}\b", d)) for d in days)
    if re.search(r"Yea", str(history)) or named > 2:
        raise SystemExit(f"{uuid}: check the journals for a vote")
    ids = {"uuid": uuid, "state": "KS", "session": "2013 Special Session", "state_bill_id": row["bill_num"]}
    write("bill_metadata", uuid, ids | {"title": title, "description": entry.group(1), "status": history[-1]["action"], "state_url": url, "votes_covered": "member"})
    write("bill_history", uuid, ids | {"history": history})
    write("sponsors", uuid, ids | {"sponsors": [{"sponsor_name": re.sub(r"^(?:Senator|Representative) ", "", n).upper(), "sponsor_type": "cosponsor" if i else "sponsor"} for i, n in enumerate(sponsors)]})
    return log | {"status": history[-1]["action"], "sponsors": len(sponsors), "actions": len(history), "votes": 0, "member_votes": 0, "note": ""}


if __name__ == "__main__":
    bills = list(csv.DictReader(open(OUT / "KS_bills_to_process.csv", encoding="utf-8")))
    (OUT / "votes").mkdir(parents=True, exist_ok=True)
    days = journals()
    log = [scrape_bill(b, days) for b in bills]
    with open(OUT / "KS_scrape_log.csv", "w", newline="", encoding="utf-8") as out:
        writer = csv.DictWriter(out, ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"], restval="NA")
        writer.writeheader()
        writer.writerows(log)
    print(sum(r["same_bill"] == "TRUE" for r in log), "of", len(log), "bills written")
