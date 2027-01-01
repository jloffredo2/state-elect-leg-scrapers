##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Download Oklahoma Senate daily journals (text only is kept), 2003-2010
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Requests only the daily PDFs at oksenate.gov, one at a time. Any answer other than a PDF or a plain 404 ends the run for good:
# a STOPPED file is left in the cache and the script will not ask again while it exists.
# Days on which our bills' histories show Senate action come first, then the other session days, newest year first.
# Usage (from the repo root): python3 OK/code/get_senate_journals.py

import csv
import datetime as dt
import json
import subprocess
import sys
import tempfile
import time
from pathlib import Path

import requests

sys.path.insert(0, "OK/code")
import scrape_bills as s

URL = "https://oksenate.gov/sites/default/files/journals/sj{}.pdf"
FOLDER = s.CACHE / "senate_journals"
MISSING, STOPPED = FOLDER / "no_journal.txt", FOLDER / "STOPPED"
YEARS = range(2010, 2002, -1)
PAUSE = 3.2


def session_days():
    """Monday to Thursday between the House's first and last February-May days, plus every other day the House met."""
    days = {}
    for year in YEARS:
        house = {s.dt.date.fromisoformat(d) for d, _ in s.journal_links(year)["days"]}
        spring = [d for d in house if 2 <= d.month <= 5]
        start, end = min(spring), max(spring)
        span = [start + dt.timedelta(n) for n in range((end - start).days + 1)]
        days[year] = sorted({d for d in span if d.weekday() < 4} | house)
    return days


def action_days(days):
    """Days of Senate action in the histories; a message is read in the House the same day or up to two session days later."""
    wanted = set()
    for path in (s.OUT / "bill_history").glob("*.json"):
        for h in json.loads(path.read_text())["history"]:
            if h["action"].startswith("Senate:") and h["date"] and h["date"][:4] >= "2003":
                date = dt.date.fromisoformat(h["date"])
                before = [d for d in days[date.year] if d <= date]
                wanted |= set(before[-1:] if "date printed" in h["action"] else before[-3:])
    return sorted(wanted, reverse=True)


def main():
    if STOPPED.exists():
        sys.exit("the site refused an earlier request: " + STOPPED.read_text())
    days = session_days()
    first = action_days(days)
    queue = list(dict.fromkeys(first + [d for y in YEARS for d in days[y]]))
    absent = set(MISSING.read_text().split()) if MISSING.exists() else set()
    print(f"{len(queue)} days, {len(first)} of them with action on our bills", flush=True)
    web = requests.Session()
    web.headers["User-Agent"] = s.session.headers["User-Agent"]
    misses = 0
    for n, day in enumerate(queue):
        stamp = f"{day:%Y%m%d}"
        out = FOLDER / f"sj{stamp}.txt"
        if out.exists() or stamp in absent:
            continue
        time.sleep(PAUSE)
        try:
            r = web.get(URL.format(stamp), timeout=180, allow_redirects=False)
        except requests.RequestException as error:
            print(stamp, type(error).__name__, "left for a later run", flush=True)
            time.sleep(60)
            continue
        if r.status_code == 404:
            with open(MISSING, "a") as f:
                f.write(stamp + "\n")
            misses += 1
            if misses == 15:
                sys.exit(f"15 days in a row without a journal, up to {stamp}")
            continue
        if r.status_code != 200 or not r.content.startswith(b"%PDF"):
            STOPPED.write_text(f"{stamp}: {r.status_code} {r.headers.get('content-type')}\n")
            sys.exit(f"refused at {stamp}: {r.status_code}")
        misses = 0
        with tempfile.NamedTemporaryFile(suffix=".pdf") as pdf:
            pdf.write(r.content)
            pdf.flush()
            text = subprocess.run(["pdftotext", "-layout", pdf.name, "-"], capture_output=True, text=True, check=True).stdout
        s.write_atomic(out, text.encode("utf-8"))
        if day == first[-1]:
            print("group 1 done", flush=True)
        if n % 25 == 0:
            print(n, stamp, len(r.content), flush=True)
    print("done", flush=True)


if __name__ == "__main__":
    main()
