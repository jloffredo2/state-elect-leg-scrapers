##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape OK bills (metadata, history, sponsors, votes), 2001-2010
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Bills come from OK/output/OK_bills_to_process.csv (exported from election-roll-call).
# Everything fetched from former.okhouse.gov is cached in OK/intermediate, so a rerun only fetches what is missing.
# The Senate journals are fetched beforehand by get_senate_journals.py.
# Usage (from the repo root): python3 OK/code/scrape_bills.py

import csv
import datetime as dt
import gzip
import html
import json
import os
import re
import subprocess
import sys
import time
from collections import defaultdict
from pathlib import Path

import requests

SITE = "https://former.okhouse.gov/"
CACHE = Path("OK/intermediate")
# BILL_FOLDER=OK/output_missing runs the bill list in that folder and writes there
OUT = Path(os.environ.get("BILL_FOLDER", "OK/output"))
YEARS = range(2001, 2012)
PAUSE = 1.1
ORDINAL = {2001: 48, 2003: 49, 2005: 50, 2007: 51, 2009: 52, 2011: 53}

session = requests.Session()
session.headers["User-Agent"] = "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7)"


# Fetching ----------------------------------------------------------------
def request(method, url, **kwargs):
    """One polite request. A refusal stops the run; other errors are retried."""
    for attempt in range(4):
        time.sleep(PAUSE * (1 + 5 * attempt))
        try:
            r = session.request(method, url, timeout=120, **kwargs)
        except requests.RequestException:
            continue
        if r.status_code in (403, 429):
            sys.exit(f"{url} answered {r.status_code}: stopped")
        if r.status_code in (200, 404):
            return r
    sys.exit(f"{url} could not be fetched")


def write_atomic(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_name(path.name + ".tmp")
    tmp.write_bytes(data)
    tmp.rename(path)


def form_fields(page):
    fields = {}
    for tag in re.findall(r"<input[^>]*>", page):
        name, value = re.search(r'name="([^"]+)"', tag), re.search(r'value="([^"]*)"', tag)
        if name and 'type="submit"' not in tag:
            fields[html.unescape(name[1])] = html.unescape(value[1]) if value else ""
    return fields


# House floor votes: the index of every vote, by year ---------------------
def vote_index(year):
    """Rows (file, date, bill, subject, author, action) from every page of the year's list."""
    url, control = SITE + "Legislation/ShowVotes.aspx", "ctl00$ContentPlaceHolder1$"
    folder = CACHE / "vote_index"
    rows, page_no, page = [], 1, None
    while True:
        cached = folder / f"{year}_{page_no:03d}.html.gz"
        if cached.exists():
            page = gzip.decompress(cached.read_bytes()).decode("utf-8")
        else:
            if page_no == 1:
                fields = form_fields(request("GET", url).text)
                fields[control + "ddlYear"] = str(year)
                fields["ctl00_ContentPlaceHolder1_ddlYear_ClientState"] = json.dumps(
                    {"logEntries": [], "value": str(year), "text": str(year), "enabled": True, "checkedIndices": [], "checkedItemsTextOverflows": False})
                fields[control + "btnRefresh"] = "Refresh Data"
            else:
                fields = form_fields(page)
                button = next(re.search(r'name="([^"]+)"', b)[1] for b in re.findall(r"<button[^>]*>", page) if 'title="Next Page"' in b)
                fields[button] = ""
            page = request("POST", url, data=fields).text
            current = re.search(r'class="rgCurrentPage"[^>]*>(?:<[^>]*>)*\s*(\d+)', page)
            if f"House Floor Votes for {year}" not in page or not current or int(current[1]) != page_no:
                sys.exit(f"vote index {year} page {page_no}: unexpected answer")
            write_atomic(cached, gzip.compress(page.encode("utf-8")))
        for row in re.findall(r'<tr class="rg(?:Alt)?Row".*?</tr>', page, re.S):
            cells = [" ".join(html.unescape(re.sub(r"<[^>]+>", " ", c)).split()) for c in re.findall(r"<td[^>]*>(.*?)</td>", row, re.S)]
            rows.append([re.search(r"openRadWindow\('([^']+)'\)", row)[1]] + cells[1:6])
        total, pages = map(int, re.search(r"<strong>(\d+)</strong> items in <strong>(\d+)</strong>", page).groups())
        if page_no == pages:
            # the site lists a few votes twice
            unique = {r[0].lower(): r for r in rows}
            if len(rows) != total or len(unique) != len({(r[0].lower(), r[1], r[2]) for r in rows}):
                sys.exit(f"vote index {year}: {len(rows)} rows, {len(unique)} files, site says {total}")
            return list(unique.values())
        page_no += 1


# House floor votes: the members' votes -----------------------------------
SPEAKERS = [("1900-01-01", "MR. SPEAKER"), ("2001-01-01", "ADAIR"), ("2005-01-01", "HIETT"), ("2007-01-01", "CARGILL"), ("2008-02-01", "BENGE"), ("2011-01-01", "STEELE")]
# the journals call the two McDaniels of 2007-2010 Jeannie and Randy (John Randall)
FULL_NAMES = {"McDaniel, J.": "MCDANIEL, JEANNIE", "McDaniel, R.": "MCDANIEL, RANDY"}
RESPONSES = {"YEAS": "Yea", "NAYS": "Nay", "EXCUSED": "Excused", "CONSTITUTIONAL PRIVILEGE": "NV"}


def vote_file(year, name):
    """Text of one vote file, or None where the site has no such file."""
    leg = ORDINAL[year - (year + 1) % 2]
    cached = CACHE / "votes" / f"{leg}LEG" / name.lower()
    if not cached.exists():
        r = request("GET", f"{SITE}{leg}LEG/{name}")
        text = "" if r.status_code == 404 else r.content.decode("cp1252", "replace")
        if text and "HOUSE OF REPRESENTATIVES" not in text:
            sys.exit(f"{year} {name}: not a vote file")
        write_atomic(cached, text.encode("utf-8"))
    return cached.read_text(encoding="utf-8") or None


def parse_vote(text):
    head = text.split("YEAS:", 1)[0]
    lines = [" ".join(x.split()) for x in head.splitlines() if x.strip()]
    at = next((i for i, x in enumerate(lines) if re.match(r"(HOUSE|SENATE) (BILL|JOINT|CONCURRENT|RESOLUTION)", x)), None)
    if at is None:
        return None  # a vote on the House's own business
    kind, number = re.match(r"(HOUSE|SENATE) BILL (\d+X*)", lines[at]).groups() if "BILL" in lines[at] else ("", "0")
    counts = {k: int(re.search(rf"^\s*{k}\s*:\s*(\d+)", text, re.M)[1]) for k in ("YEAS", "NAYS", "EXC", "C/P")}
    month, day, year = re.search(r"(\d+)/(\d+)/(\d{2,4})", text).groups()
    vote = {
        "bill": f"{kind[:1]}B{number}", "session": " ".join(lines[1:at]).title(),
        "description": re.sub(r"(?<=\S)(Passed|Failed)$", r" \1", lines[-1].title().replace("Chapassed", "Chair Passed").replace("Chafailed", "Chair Failed")).replace("  ", " "),
        "date": f"{int(year) if len(year) == 4 else 2000 + int(year)}-{int(month):02d}-{int(day):02d}",
        "rcs": int(re.search(r"RCS#\s*(\d+)", text)[1]), "yeas": counts["YEAS"], "nays": counts["NAYS"], "other": counts["EXC"] + counts["C/P"], "roll_call": []}
    body = re.split(r"C/P\s*:\s*\d+", text, maxsplit=1)[1]
    group, listed = None, defaultdict(list)
    for line in body.splitlines():
        title = re.match(r"^\s*(YEAS|NAYS|EXCUSED|CONSTITUTIONAL PRIVILEGE|VACANT)\s*:\s*\d+\s*$", line)
        if title:
            group = title[1]
        elif group and line.strip():
            listed[group] += [x.strip() for x in re.split(r"\s{2,}", line.strip())]
    expected = {"YEAS": counts["YEAS"], "NAYS": counts["NAYS"], "EXCUSED": counts["EXC"], "CONSTITUTIONAL PRIVILEGE": counts["C/P"]}
    listed.pop("VACANT", None)
    names = [n for v in listed.values() for n in v]
    if all(len(listed[k]) == n for k, n in expected.items()) and len(set(names)) == len(names):
        speaker = [n for start, n in SPEAKERS if start <= vote["date"]][-1]
        for k in expected:
            vote["roll_call"] += [{"name": speaker if n == "Mr. Speaker" else FULL_NAMES.get(n, n.upper()), "response": RESPONSES[k]} for n in listed[k]]
        if len({x["name"] for x in vote["roll_call"]}) != len(names):
            sys.exit(f"{vote['date']} {vote['rcs']}: the Speaker is listed twice")
    return vote


# House Journal: day files and the yearly numerical index -----------------
def journal_links(year):
    """Every journal PDF the site's calendar shows for the year: {'days': [(date, href)], 'other': [href]}."""
    url, control = SITE + "Publications/HouseJournals.aspx", "ctl00$ContentPlaceHolder1$RadCalendar1"
    days, other = [], set()
    for month in (1, 5, 9):
        cached = CACHE / "calendar" / f"{year}_{month:02d}.html.gz"
        if not cached.exists():
            page = request("GET", url).text
            start = re.search(r'RadCalendar1_AD"[^>]*value="\[\[\d+,\d+,\d+\],\[\d+,\d+,\d+\],\[(\d+),(\d+),', page)
            fields = form_fields(page)
            fields["__EVENTTARGET"], fields["__EVENTARGUMENT"] = control, f"n:{year * 12 + month - int(start[1]) * 12 - int(start[2])}"
            page = request("POST", url, data=fields).text
            if f"{dt.date(year, month, 1):%B %Y} - " not in page:
                sys.exit(f"journal calendar {year}-{month}: unexpected answer")
            write_atomic(cached, gzip.compress(page.encode("utf-8")))
        page = gzip.decompress(cached.read_bytes()).decode("utf-8")
        for title, href in re.findall(r'title="\w+, (\w+ \d+, \d{4})"[^>]*>\s*<a[^>]*href=["\']\.\./(Journals[^"\']*)', page):
            link = (f"{dt.datetime.strptime(title, '%B %d, %Y'):%Y-%m-%d}", html.unescape(href))
            if link not in days:
                days.append(link)
        other |= {html.unescape(x) for x in re.findall(r"\.\./(Journals/[^\"'>]*\.pdf)", page, re.I)}
    return {"days": sorted(days), "other": sorted(other - {h for _, h in days})}


def journal_pdf(href):
    path = CACHE / "journals" / re.sub(r"\s+", "_", "_".join(href.split("/")[-2:]))
    if not path.exists():
        r = request("GET", SITE + href)
        if not r.content.startswith(b"%PDF"):
            sys.exit(f"{href}: not a journal file")
        write_atomic(path, r.content)
    return path


def pdf_pages(path, *crop):
    return subprocess.run(["pdftotext", "-layout", *map(str, crop), str(path), "-"], capture_output=True, text=True, check=True).stdout.split("\f")[:-1]


def numerical_index(year, links):
    """{'HB1291': {'by', 'title', 'events': [(label, page)]}} for the regular session."""
    href = next(h for h in links["other"] if re.search(r"nu\w*cial|numerical", h, re.I) and not re.search(r"ex\W?\s*session|ext|indexex", h, re.I))
    path = journal_pdf(href)
    left, right = (pdf_pages(path, "-x", x, "-y", 0, "-W", 306, "-H", 792) for x in (0, 306))
    entries, lines = {}, None
    for column in (c for pair in zip(left, right) for c in pair):
        for line in column.splitlines():
            line = line.strip()
            if not line or re.fullmatch(r"(?:\d+\s+)?(House\s*Jour\w*|.{0,12}\bIndex)\W*\d*", line) or re.fullmatch(r"\W*(HOUSE|SENATE|JOINT|CONCURRENT|BILLS|RESOLUTIONS|\s)+", line):
                continue
            entry = re.match(r"\W*([HS](?:B|JR|CR|R))\s*(\d+)\W+(By\b.*)", line)
            if entry:
                lines = entries.setdefault(entry[1] + entry[2], [])
                lines.append(entry[3])
            elif lines is not None:
                lines.append(line)
    return {bill: index_entry(x) for bill, x in entries.items()}


def index_entry(lines):
    text, events, pending = [], [], ""
    for line in lines:
        event = re.match(r"^((?:\d(?:st|nd|rd|th)?\s)?[A-Z].*?)(?:\s?\.{2,}\s?|\s{2,}|(?<=/\d{4}) |(?<=[a-z]{2}))(\d{1,4})$", line)
        if event:
            events.append(((pending + " " + event[1]).strip(" ."), int(event[2])))
            pending = ""
        elif events and re.fullmatch(r"[\s.]*\d{1,4}", line) and pending:
            events.append((pending.strip(" ."), int(line.strip(" ."))))
            pending = ""
        elif events:
            pending += " " + line
        else:
            text.append(line)
    joined = re.sub(r"(?<=[a-z])- (?=[a-z])", "", " ".join(text))
    by = re.match(r"By (.*?)\.\s+(?=[A-Z])", joined)
    return {"by": by[1] if by else "", "title": joined[by.end():] if by else joined, "events": events}


KEYWORDS = [(r"^1st", r"first time|introduced"), (r"^2nd", r"second time"), (r"^Committee", r"DO PASS|committee"), (r"^3rd|^General", r"third time|General Order"),
            (r"^Passed|CCR|As ", r"fourth time|conference committee|CCR|amendments"), (r"^Engrossed", r"engrossed"), (r"to Senate", r"transmitted|enrolled|signed")]


class Journal:
    """Finds the day of a printed page, fetching only the day files it needs."""

    def __init__(self, links):
        regular = [d for d in links["days"] if not re.search(r"\dX", d[1].split("/")[-1], re.I)]
        self.days = [d for d in regular if d[1].lower().endswith(".pdf")]
        self.text = {}

    @staticmethod
    def printed_date(text, calendar):
        printed = re.search(r"(\w+day),?\s+([A-Z][a-z]+ \d+),?\s+(\d{4})", text)
        if printed:
            try:
                day = dt.datetime.strptime(f"{printed[2]} {printed[3]}", "%B %d %Y")
                if f"{day:%A}" == printed[1] and abs((day.date() - dt.date.fromisoformat(calendar)).days) <= 7:
                    return f"{day:%Y-%m-%d}"
            except ValueError:
                pass
        return calendar

    def open(self, i):
        """(date, first page number, pages). The calendar's date is sometimes a day off, so the date printed in the file wins."""
        if i not in self.text:
            pages = pdf_pages(journal_pdf(self.days[i][1]))
            number = re.search(r"\b(\d{1,4})\s*$", next((x for x in pages[0].splitlines() if x.strip()), ""))
            date = self.printed_date(pages[0], self.days[i][0])
            self.text[i] = (date, int(number[1]) if number else None, pages)
        return self.text[i]

    def find(self, page, bill, label):
        """(date, page text) of the index entry. The printed index runs up to a few pages behind the files,
        so the bill's number is looked for on the page given and the next five."""
        low, high = 0, len(self.days) - 1
        while low < high:
            mid = (low + high + 1) // 2
            first = self.open(mid)[1]
            if first is None:
                return None, ""
            low, high = (mid, high) if first <= page else (low, mid - 1)
        date, first, pages = self.open(low)
        number = rf"(?<!\d){bill[2:]}(?!\d)"
        if first is None or page < first:
            return None, ""
        if page >= first + len(pages) and low + 1 < len(self.days) and page < self.open(low + 1)[1]:
            return None, ""  # a day the site does not have
        candidates, i, at = [], low, page - first
        for _ in range(6):
            while at >= len(pages):
                if i + 1 == len(self.days):
                    break
                i, at = i + 1, 0
                date, _, pages = self.open(i)
            if at >= len(pages):
                break
            if re.search(number, pages[at]):
                candidates.append((date, "\n".join(pages[at:at + 2])))
            at += 1
        words = next((w for start, w in KEYWORDS if re.search(start, label)), ".")
        return next((c for c in candidates if re.search(words, c[1], re.I)), (candidates or [(None, "")])[0])


MESSAGES = [(r"^Announcing the passage of .*as amended", "passed the Senate, as amended"), (r"^Announcing the passage of", "passed the Senate"),
            (r"^Announcing the concurrence of (the )?Senate in HAs", "Senate concurred in House amendments and passed the measure"),
            (r"^Advising rejection of HAs", "Senate rejected House amendments"), (r"^Advising rejection of (\w+ )?CCR", "Senate rejected conference committee report"),
            (r"^Returning .*advising adoption of conference", "Senate adopted conference committee report and passed the measure")]


def senate_messages(journal, bill):
    """[(date, what the Senate did)] from the 'Message from the Senate' sections of the days already opened."""
    found = []
    for date, _, pages in [journal.text[i] for i in sorted(journal.text)]:
        for section in re.findall(r"MESSAGES? FROM THE SENATE(.*?)(?=\n\s{0,6}[A-Z][A-Z ,']{9,}\n|\Z)", "\n".join(pages), re.S):
            if bill[0] == "S" and "passage of the following engrossed" in " ".join(section.split()) and re.search(rf"(?m)^\s*SB {bill[2:]}\b(?:(?!\n\s*SB \d)[^\[]){{0,250}} of the\s+Senate", section):
                found.append((date, "passed the Senate"))
            for part in re.split(r"\n\s*\n", section):
                part = re.sub(r"\([^)]*\)", "", " ".join(part.split()))
                action = next((a for start, a in MESSAGES if re.search(start, part)), None)
                listed = {k + "B" + n for k, names in re.findall(r"([HS])Bs? ((?:\d+|[,. ]|and (?=\d)|Coauthored by (?:Senators? )?[^\d]*(?=\d))+)", part) for n in re.findall(r"\d+", names)}
                if action and bill in listed:
                    found.append((date, action))
    return list(dict.fromkeys(found))


def final_list(links, pattern):
    """Bills in the year's 'Enacted' or 'Disapproved by Governor' lists, which cover both chambers."""
    found = set()
    for href in links["other"]:
        name = href.split("/")[-1]
        if re.search(pattern, name, re.I) and not re.search(r"_?Ex\.pdf|indexex", name, re.I):
            text = "\n".join(pdf_pages(journal_pdf(href)))
            if "Extraordinary" in text:
                continue
            text = text.split("Enacted into Law")[-1]
            bills = text.split("JOINT RESOLUTION")[0]
            both = re.search(r"House Bills\s+Senate Bills", bills)
            for line in bills[both.end():].splitlines() if both else []:
                for n in re.finditer(r"\d+", line.split("Total")[0]):
                    found.add(("HB" if n.start() < 30 else "SB") + n[0])
            if not both and "BILLS" in bills:
                kind = "HB" if "HOUSE BILLS" in bills else "SB"
                found |= {kind + n for line in bills.split("BILLS", 1)[1].split("Total")[0].splitlines() if "Journal" not in line for n in re.findall(r"\d+", line)}
    return found


# Senate Journal: text saved by get_senate_journals.py --------------------
UNITS = {w: n for n, w in enumerate("first second third fourth fifth sixth seventh eighth ninth tenth eleventh twelfth thirteenth fourteenth fifteenth sixteenth seventeenth eighteenth nineteenth".split(), 1)}
TENS = {"twent": 20, "thirt": 30, "fort": 40, "fift": 50, "sixt": 60, "sevent": 70, "eight": 80}
MEASURE = r"(?:[HS]B|[HS]JR|[HS]CR|[HS]R) \d+"
NUMBERED = r"(?:\d(?:st|nd|rd|th) )?"
# the phrases that name the measure a roll call belongs to
SUBJECT = re.compile(rf"(?:moved to amend (?:the [\w ]+ to )?|moved to table [^.]*? to |CCR on |HAs to |SAs to |moved that |whereby (?:the emergency (?:on|to) )?|consideration of |emergency (?:on|to) |title to |\n\s*\n\s*)({MEASURE})\b(?! [\u2212\u2013-])", re.I)
SENATE_EVENTS = [
    (r"^{b} was read for the third time", "3rd Reading"), (r"^{b}, as amended by the (?:Honorable )?House, was read", "Read with House amendments"),
    (r"^{b}, as amended in conference, was read", "Read as amended in conference"), (r"^{b} by .* called up for", "Called up for consideration"),
    (r"^HAs to .*{n}.* concurred in", "House amendments concurred in"), (r"^HAs to {b} were called up", "House amendments called up for consideration"),
    (r"^Time expired .*{b}", "Time expired to reconsider the vote"), (r"^HAs to .*{n}.* rejected", "House amendments rejected, conference requested"),
    (r"^The " + NUMBERED + r"CCR on {b} was adopted", "Conference committee report adopted"), (r"^The " + NUMBERED + r"CCR on {b} was rejected", "Conference committee report rejected"),
    (r"moved that {b} be advanced, which motion (?:was declared )?failed", "Motion to advance failed"), (r"^{b} (?:remains|was laid over|failed|was withdrawn|was stricken|was re-?referred)", None),
    (r"^Senator .{3,60} (?:served notice|moved to reconsider).*{b}", "Notice or motion to reconsider"), (r"^{b} was (?:ordered|properly signed|referred for)", None)]


def day_number(words):
    words = words.lower()
    if words in UNITS:
        return UNITS[words]
    ten, _, unit = words.partition("-")
    base = next((n for stem, n in TENS.items() if re.fullmatch(stem + r"(y|ieth)", ten)), None)
    return base + UNITS.get(unit, 0) if base else None


def restate(vote, note):
    """Apply 'Senator X ... would be shown voting Nay ... Aye: 24; Nay: 23; Excused: 1'; False, and no change, unless the new list gives that tally."""
    who, side = re.search(r"Senators? (.*?),? having been present.*? shown voting (Aye|Nay)", note).groups()
    counts = {k: int(n) for k, n in re.findall(r"(Aye|Nay|Excused|Not Voting|Constitutional Privilege): (\d+)", note.split("resulted as follows:")[1])}
    names = [clean_name(n.replace("\u2019", "'")) for n in re.split(r",\s*(?:and )?|\s+and\s+", who)]
    rows = [dict(x) for x in vote["roll_call"]]
    for name in names:
        # the list may print only the initial: JOHNSON, C for JOHNSON, CONSTANCE
        hits = [x for x in rows if x["name"] == name or (", " in x["name"] and name.startswith(x["name"]))]
        if len(hits) != 1 or hits[0]["response"] in ("Yea", "Nay"):
            return False
        hits[0]["response"] = {"Aye": "Yea", "Nay": "Nay"}[side]
    tally = [sum(x["response"] == r for x in rows) for r in ("Yea", "Nay")]
    if tally != [counts.get("Aye", 0), counts.get("Nay", 0)] or len(rows) != sum(counts.values()):
        return False
    vote["roll_call"], vote["counts"] = rows, counts
    return True


class Senate:
    """One year's regular-session journals."""

    def __init__(self, year):
        self.days, self.skipped, numbers = [], [], {}
        for path in sorted((CACHE / "senate_journals").glob(f"sj{year}*.txt")):
            raw = path.read_text(encoding="utf-8", errors="replace").replace("\f", "\n")
            top = " ".join(raw[:900].split())
            head = re.search(r"([\w-]+) Legislative Day,? \w+, (\w+ \d+, \d{4})", top)
            if not head or "Regular Session" not in top:
                continue
            date = f"{dt.datetime.strptime(head[2], '%B %d, %Y'):%Y-%m-%d}"
            numbers[day_number(head[1])] = date
            # page headers and the line breaks they leave inside paragraphs
            text = re.sub(r"(?m)\n\s*\n*^.*(?:\d\s+Senate Journal\s*|Senate Journal\s+\d+\s*|Legislative Day,.*\d{4}\s+\d+\s*)$\n\s*", "\n\x01", raw)
            text = re.sub(r"(?<=[.:])\n\x01", "\n\n", text).replace("\x01", "")
            text = re.sub(r"(?m)^( *[A-Z][A-Z ,()'/.-]{6,}:?)$", r"\n\1\n", text)
            self.days.append((date, text, [" ".join(x.split()) for x in re.split(r"\n\s*\n", text)]))
        self.last = max((n for n in numbers if n), default=0)
        self.missing = [n for n in range(1, self.last + 1) if n not in numbers]
        ended = bool(self.days) and re.search(r"sine die", self.days[-1][1], re.I)
        self.complete = bool(self.days) and None not in numbers and not self.missing and bool(ended)

    def votes(self, bill):
        """(votes, problems): each recorded vote on the bill, and floor readings or roll calls that gave no vote."""
        label, found, problems = f"{bill[:-len(re.search('[0-9]+$', bill)[0])]} {re.search('[0-9]+$', bill)[0]}", [], []
        for date, text, _ in self.days:
            if not re.search(rf"\b{label}\b", text):
                continue
            blocks = list(re.finditer(r"(?m)^\s*(Aye|Yea)s?:", text))
            for i, m in enumerate(blocks):
                subjects = list(SUBJECT.finditer(text, max(0, m.start() - 9000), m.start()))
                if not subjects or subjects[-1][1] != label:
                    continue
                between = text[subjects[-1].end():m.start()]
                before = " ".join(text[max(0, subjects[-1].start() - 90):m.start()].split())
                # a section heading or a nomination in between: the roll call is on something else
                if re.search(r"(?m)^ *[A-Z][A-Z ,'()-]{7,}$", between) or "nomination" in between:
                    self.skipped.append((date, label, before[-160:]))
                    continue
                starts = [x.start() for x in re.finditer(r"(?:Senator [A-Z][\w'\u2019]+(?: \(\w+\))? (?:moved|asked|requested|appealed)|On the question of|The (?:\w+ )?CCR on|HAs to [HS](?:B|JR) \d+ were)", before)]
                statement = before[starts[-1]:] if starts else before
                statement = statement.strip(" :")
                body = text[m.start():blocks[i + 1].start() if i + 1 < len(blocks) else m.start() + 9000]
                vote = {"date": date, "counts": {}, "roll_call": []}
                whole, end = True, 0
                for g in re.finditer(r"\s*(Aye|Yea|Nay|Excused|Absent|Not Voting|Present|Constitutional Privilege|Pair(?:ed)?)s?:\s*(.*?)[\s.]*[-\u2013\u2014\u2212][-\u2013\u2014\u2212\s]*(\d+)\.?(?=\s)", body, re.S | re.I):
                    if body[end:g.start()].strip():
                        break
                    end, group = g.end(), g[1].title()
                    listed = [clean_name(n) for n in re.split(r",\s*(?:and )?|\s+and\s+", " ".join(g[2].split())) if n.strip()]
                    whole &= len(listed) == int(g[3])
                    vote["counts"][{"Yea": "Aye"}.get(group, group)] = int(g[3])
                    vote["roll_call"] += [{"name": n.replace("\u2019", "'"), "response": {"Aye": "Yea", "Yea": "Yea", "Nay": "Nay", "Excused": "Excused", "Absent": "Absent"}.get(group, "NV")} for n in listed]
                if "Aye" not in vote["counts"]:
                    problems.append(f"{date}: roll call not read")
                    continue
                whole &= all(re.fullmatch(r"[A-Z][A-Z' -]*[A-Z](, [A-Z .]+)?", n["name"]) for n in vote["roll_call"])
                if not whole or len({x["name"] for x in vote["roll_call"]}) != len(vote["roll_call"]):
                    vote["roll_call"] = []
                    problems.append(f"{date}: list does not match tally")
                rest = re.sub(r"^\s*Vacanc(?:y|ies):.*?\d\.\s", "", body[end:], flags=re.S)
                outcome = re.match(r"\s*(The (?:bill|resolution|emergency|motion|amendment|measure|CCR)[^.]{0,80}\.)", rest)
                statement = re.sub(r",? the vote resulted as follows$| upon roll call as follows$", "", statement)
                stage = re.findall(r"as amended by the (?:Honorable )?House|as amended in conference|for the third time", before)
                if stage and statement.startswith("On the question"):
                    statement = ("3rd Reading" if "third" in stage[-1] else "Passage " + stage[-1]) + ": " + statement
                if len(statement) > 300:
                    statement = f"{statement[:200]} ... {statement[-80:]}"
                vote["description"] = (statement + ". " + " ".join(outcome[1].split()) if outcome else statement + ".")[:400]
                # the Chair may show a present member as voting; the restated result is the official one
                later = re.match(rf"\s*(?:The [^.]*\.\s*)?(The Chair advised that (?:(?!\n\s*\n).)*?{label}\b(?:(?!\n\s*\n).)*thereby resulted as follows:(?:(?!\n\s*\n).)*)", rest, re.S)
                if later:
                    note = " ".join(later[1].split())
                    vote["description"] += " " + note
                    if not restate(vote, note):
                        problems.append(f"{date}: restated result not applied")
                vote["label"] = statement
                found.append(vote)
            readings = len(re.findall(rf"(?m)^\s*{label}(?:, as amended[^.]{{0,40}},)? was read (?:for the third time|at length)", text))
            passages = sum(v["date"] == date and bool(re.search(r"question of", v["label"])) for v in found)
            if readings > passages:
                problems.append(f"{date}: {readings} floor readings, {passages} passage votes")
        return found, problems

    def new_authors(self, bill):
        """Members the journal records as becoming principal author or coauthor: [(chamber, name)]."""
        label, found = re.sub(r"(?<=[A-Z])(?=\d)", " ", bill), []
        for _, _, paragraphs in self.days:
            for x in paragraphs:
                if re.search(rf"\b{label}\b(?!,? \d)", x) and len(re.findall(MEASURE, x)) == len(re.findall(rf"\b{label}\b", x)):
                    for title, names in re.findall(r"(Senator|Representative)s? ((?:(?!Senator|Representative|asked)[^.;:])+?) (?:each )?(?:asked )?to (?:be )?(?:named (?:as )?(?:principal|coauthor)|coauthor)", x):
                        found += [({"S": "S", "R": "H"}[title[0]], clean_name(n.replace("\u2019", "'"))) for n in re.split(r",\s*(?:and )?|\s+and\s+", names) if n.strip()]
                    entry = re.match(rf"{label} [\u2212\u2013-] (.*)", x)
                    for names, principal, other in re.findall(r"coauthored by ((?:(?!coauthored).)+?)(?: \(principal (House|Senate) author\)| of the (House|Senate))", entry[1] if entry else ""):
                        found += [((principal or other)[0], clean_name(n.replace("\u2019", "'"))) for n in re.split(r",\s*(?:and )?|\s+and\s+", names) if n.strip()]
        return list(dict.fromkeys(found))

    def events(self, bill):
        """(title and authors at introduction or None, [(date, action)])."""
        kind, number = re.fullmatch(r"([A-Z]+)(\d+)", bill).groups()
        label, intro, out = f"{kind} {number}", None, []
        entry = re.compile(rf"(?:^|(?<= )){label} [\u2212\u2013-] (.*?)(?= (?:{MEASURE}) [\u2212\u2013-] |$)")
        for date, _, paragraphs in self.days:
            section = ""
            for x in paragraphs:
                if len(x) < 90 and re.fullmatch(r"[A-Z][A-Z ,()'/.-]+:?", x):
                    section = x
                if not re.search(rf"(?<!\d){number}(?!\d)", x):
                    continue
                listing = entry.search(x)
                if listing and re.match(r"By ", listing[1]):
                    intro = intro or listing[1]
                    out.append((date, "1st Reading"))
                elif listing and listing[1].startswith("Withdrawn"):
                    out.append((date, listing[1].strip(" .")))
                elif listing and re.search(r"SECOND READING", section) and len(listing[1]) < 120:
                    out.append((date, f"2nd Reading, referred to {listing[1].strip(' .')}"))
                elif listing and "FAILED" in section:
                    out.append((date, f"Failed in committee: {listing[1].strip(' .')}"))
                elif listing and re.search(r"REPORT", section) and len(listing[1]) < 500:
                    out.append((date, f"Committee report: {listing[1].strip(' .')}"))
                elif re.search(rf"\b{kind}s? [^a-zA-Z]*?\b{number}\b[^.]*correctly (engrossed|enrolled)", x):
                    out.append((date, re.search(r"correctly (engrossed|enrolled)", x)[1].capitalize()))
                else:
                    for pattern, action in SENATE_EVENTS:
                        if re.search(pattern.replace("{b}", label + r"\b").replace("{n}", rf"\b{number}\b"), x):
                            out.append((date, action or re.sub(rf"^{label} ", "", x[:160]).capitalize().strip(" .")))
                            break
        return intro, list(dict.fromkeys(out))


# Bill text (our copy): authors and dates of passage ----------------------
def clean_name(name):
    name = re.sub(r"\s+", " ", name).strip(" .,")
    m = re.fullmatch(r"(.+?)\s*\((.+?)\)?", name)
    return (f"{m[1]}, {m[2].rstrip('.')}" if m else name).upper()


def authors(byline):
    """[(chamber, name)] from 'Roach, Sullivan (John) and Turner of the House and Williams of the Senate'."""
    out, rest = [], re.sub(r"\s+", " ", byline)
    parts = re.split(r"\s*of the (House|Senate)\b\s*(?:of Representatives)?\s*(?:and\b)?\s*", rest)
    for names, chamber in zip(parts[0::2], parts[1::2] + [""]):
        for name in re.split(r",\s*(?:and )?|\band\b", re.sub(r"\bet al\b\.?", "", names), flags=re.I):
            if name.strip(" .,") and (chamber or len(parts) == 1):
                out.append((chamber[:1], clean_name(name.replace("\u2019", "'"))))
    return out


def bill_text(row):
    raw = Path(row["text_file"]).read_text(encoding="utf-8", errors="replace") if row["text_file"] else ""
    raw = re.sub(r"<[^>]+>", " ", raw)
    byline = re.search(r"\bBy:\s*(.*?)(?=\s*(?:AS INTRODUCED|An Act|A Joint Resolution|COMMITTEE SUBSTITUTE|\[|BE IT ENACTED))", raw[:3000], re.S)
    passed = []
    for chamber, date in re.findall(r"Passed the (Senate|House) (?:of Representatives )?the\s+(\d+\w\w\s+day\s+of\s+\w+,\s*\d{4})", raw):
        day, month, year = re.match(r"(\d+)\w\w\s+day\s+of\s+(\w+),\s*(\d{4})", date).groups()
        passed.append((chamber, f"{dt.datetime.strptime(f'{day} {month} {year}', '%d %B %Y'):%Y-%m-%d}"))
    return {"authors": authors(byline[1]) if byline else [], "passed": passed, "enrolled": "ENR" in Path(row["text_file"]).name,
            "name": Path(row["text_file"]).name}


# Bills -------------------------------------------------------------------
LABELS = [(r"\bSAs\b", "Senate amendments"), (r"\bHAs\b", "House amendments"), (r"\bCCR\b", "conference committee report"), (r"\bSCs\b", "Senate conferees"),
          (r"\bHCs\b", "House conferees"), (r"\bGCCA\b", "General Conference Committee on Appropriations")]
FLOOR = r"^(3rd Reading|4th Reading|Passed|Failed|\d* ?CCR (adopted|rejected)|Veto overr|SAs adopted|HAs adopted)"


def coauthors(text, bill):
    """Members the journal page says were added as coauthors when the bill came up."""
    found = []
    label = f"{bill[:2]} {bill[2:]}"
    for m in re.finditer(rf"{label} was (?:read and )?(?:called up|considered|again)[^.]*\.\s*Coauthored by ((?:(?!\n\s*\n).)+)", text, re.S):
        for kind, names in re.findall(r"(Representative|Senator)\(s\)\s*(.*?)(?=(?:,|and)?\s*(?:Representative|Senator)\(s\)|$)", " ".join(m[1].split())):
            found += [({"R": "H", "S": "S"}[kind[0]], clean_name(n)) for n in re.split(r",\s*(?:and )?|\band\b", names) if n.strip(" .,")]
    return found


def main():
    with open(OUT / "OK_bills_to_process.csv", newline="", encoding="utf-8") as f:
        rows = list(csv.DictReader(f))
    notes_by_hand = {"OK2001H1784": "vacancy in the office of Lieutenant Governor: borderline topic"}
    links = {y: journal_links(y) for y in YEARS}
    index = {y: numerical_index(y, links[y]) for y in YEARS}
    journals = {y: Journal(links[y]) for y in YEARS}
    enacted = {y: final_list(links[y], r"enacted") for y in YEARS}
    vetoed = {y: final_list(links[y], r"disapproved") for y in YEARS}

    label = lambda m: f"{m[1]}{m[2] or 'B'}{int(m[3])}"
    wanted = {(r["term"][:4], label(re.match(r"([HS])(JR|CR|R)?(\d+)", r["bill_num"]))) for r in rows}
    senate = {y: Senate(y) for y in range(2003, 2011)}
    for y, s in senate.items():
        print(f"{y}: {len(s.days)} Senate journal days, {'complete' if s.complete else 'missing legislative days ' + str(s.missing)}")
    votes, last = defaultdict(list), 0
    for year in YEARS:
        term = str(year - (year + 1) % 2)
        listed = vote_index(year)
        numbers = [int(re.search(r"\d+", r[0])[0]) for r in listed]
        first = 1 if year % 2 else last + 1
        last = max(numbers)
        files = [(r[0], r) for r in listed if (term, r[2].replace(" ", "")) in wanted]
        # numbers the site's list skips: look whether a vote file exists all the same
        unlisted = [f"okh{n:05d}.txt" for n in range(first, last + 1) if n not in numbers]
        extra = 0
        for name, listed_row in files + [(n, None) for n in unlisted]:
            text = vote_file(year, name)
            if text is None:
                if listed_row:
                    sys.exit(f"{year} {name}: listed but missing")
                continue
            vote = parse_vote(text)
            if vote is None:
                continue
            # a few skipped numbers hold a stale file from an earlier year
            extra += listed_row is None and vote["date"][:4] == str(year)
            if (term, vote["bill"]) not in wanted or "Regular Session" not in vote["session"] or vote["date"][:4] != str(year):
                continue
            if listed_row and (vote["bill"] != listed_row[2].replace(" ", "") or f"{dt.date.fromisoformat(vote['date']):%m/%d/%Y}" != listed_row[1]):
                sys.exit(f"{year} {name}: file and list disagree")
            vote["year"] = year
            votes[term, vote["bill"]].append(vote)
        print(f"{year}: {len(listed)} listed House votes, {len(unlisted)} skipped numbers, {extra} of them with a file", flush=True)

    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        (OUT / folder).mkdir(parents=True, exist_ok=True)
        for old in (OUT / folder).glob("*.json"):
            old.unlink()
    log = []
    for r in rows:
        uuid, term, chamber = r["uuid"], r["term"][:4], r["bill_num"][0]
        kind, number = re.match(r"[HS](JR|CR|R)?(\d+)", r["bill_num"]).groups()
        bill = f"{chamber}{kind or 'B'}{int(number)}"
        text = bill_text(r)
        both = (int(term), int(term) + 1)
        years = [y for y in both if y in index and bill in index[y]]
        house_index = bool(years)
        acted = {y: senate[y].events(bill) for y in both if y in senate}
        acted = {y: e for y, e in acted.items() if e[1]}
        intro = next((e[0] for e in acted.values() if e[0]), None)
        if not years and intro:
            byline, _, title = re.match(r"By (.*?)\. ?(.*)", intro).group(1, 0, 2)
            if "of the" not in byline:
                byline += " of the Senate"
            years = sorted(acted)
            index_only = {"by": byline, "title": title, "events": []}
        entry = {"uuid": uuid, "found": "TRUE" if years else "FALSE", "same_bill": "", "page_title": "", "status": "", "sponsors": "", "actions": "", "votes": "", "member_votes": "", "note": ""}
        log.append(entry)
        if not years:
            entry["note"] = "not in the House Journal index, so it never reached the House; no Senate Journal in hand names it at introduction"
            continue

        # same bill: our sponsor is the index's first author, or most title words agree
        listing = {y: index[y][bill] if house_index and bill in index[y] else index_only for y in years}
        ours, page = listing[years[0]], listing[years[-1]]
        stems = lambda x: {w[:5] for w in re.findall(r"[a-z]{4,}", x.lower())}
        mine, theirs = stems(r["title"]), stems(ours["title"]) | stems(page["title"])
        surname = r["sponsor"].split(",")[0].upper().split()[-1] if r["sponsor"] else ""
        added = [a for y in acted for a in senate[y].new_authors(bill)]
        by = [n for y in years for _, n in authors(listing[y]["by"])] + [n for _, n in added]
        sponsor_ok = any(surname in re.split(r"[ ,]+", n) for n in by)
        overlap = len(mine & theirs) / max(1, min(len(mine), len(theirs)))
        entry["page_title"] = page["title"]
        by_title = not r["sponsor"] and not r["text_file"]  # no text held: title read by hand
        if not (by_title or (sponsor_ok and overlap >= 0.3)):
            entry.update(same_bill="", note=f"could not confirm: sponsor match {sponsor_ok}, title overlap {overlap:.2f}")
            print("CHECK", uuid, by, r["sponsor"], "|", page["title"], "|", r["title"])
            continue
        entry["same_bill"] = "TRUE"

        # history: index entries dated through the journal page, plus passage dates printed on the bill
        history, pages_text, notes = [], [], []
        for y in years:
            for label, page_no in listing[y]["events"]:
                own = re.search(r"(\d\d)/(\d\d)/(\d{4})", label)
                if own:
                    date = f"{own[3]}-{own[1]}-{own[2]}"
                    label = label.replace(own[0], "").strip()
                else:
                    date, page_text = journals[y].find(page_no, bill, label)
                    pages_text.append(page_text)
                full = label
                for short, long in LABELS:
                    full = re.sub(short, long, full)
                prefix = "" if re.match(r"(Approved|Vetoed|Filed with)", label) else "House: "
                history.append({"date": date, "action": f"{prefix}{full} (House Journal {y}, p. {page_no})", "label": label, "year": y})
        for y in years:
            for date, action in senate_messages(journals[y], bill):
                history.append({"date": date, "action": f"Senate: Message read in the House: {action} (House Journal {y})", "label": "Senate passed", "year": y})
        for y, (_, events) in acted.items():
            for date, action in events:
                history.append({"date": date, "action": f"Senate: {action} (Senate Journal {y})", "label": "Senate passed", "year": y})
        for who, date in text["passed"]:
            if who == "Senate" and date not in {d for _, e in acted.values() for d, _ in e}:
                history.append({"date": date, "action": "Senate: Passed the Senate (date printed on the " + ("enrolled" if text["enrolled"] else "engrossed") + " bill)", "label": "Senate passed", "year": int(date[:4])})
        # a floor action on a missing journal day takes the date of the one House vote no other entry accounts for
        dated = {h["date"] for h in history if re.match(FLOOR, h["label"])}
        spare = {v["date"] for v in votes[term, bill]} - dated
        for h in history:
            if h["date"] is None and re.match(FLOOR, h["label"]) and len(spare) == 1:
                h["date"] = next(iter(spare))
        undated = sum(h["date"] is None for h in history)
        # undated entries stay next to the entry before them
        order, latest = [], ""
        for h in history:
            latest = h["date"] or latest
            order.append(latest)
        history = [h for _, _, h in sorted(zip(order, range(len(history)), history), key=lambda x: x[:2])]

        # status
        house = [h for h in history if h["label"] != "Senate passed"]
        # journals needed: from the bill's first reading to the end of the legislature
        introduced = min([h["year"] for h in history if "1st Reading" in h["action"]], default=both[0])
        in_hand = all(y in senate and senate[y].complete for y in both if y >= introduced)
        final = [y for y in years if bill in enacted[y]]
        approved = [h for h in house if h["label"].startswith("Approved")]
        overridden = any(re.search(r"overridden", h["label"]) for h in house)
        if approved or final:
            status = f"Enacted (approved by the Governor {approved[-1]['date']})" if approved else f"Enacted (in the {final[-1]} House Journal's list of enacted bills)"
        elif any(bill in vetoed[y] for y in years) or any(h["label"].startswith("Vetoed") for h in house):
            status = "Enacted (veto overridden)" if overridden else "Vetoed"
        else:
            final_act = (history if in_hand or not house else house)[-1]
            status = re.sub(r" \((House|Senate) Journal.*", "", final_act["action"]) + f" ({final_act['date'] or final_act['year']}); last action in the " + ("journals" if in_hand else "House Journal" if house else "Senate Journal")

        # House votes
        cast = sorted(votes[term, bill], key=lambda v: (v["date"], v["rcs"]))
        per_day = defaultdict(int)
        for v in cast:
            per_day[v["date"]] += 1
            out = {"uuid": uuid, "state": "OK", "session": str(v["year"]), "state_bill_id": bill, "chamber": "H", "date": v["date"],
                   "description": f"{v['description']} (RCS# {v['rcs']})", "yeas": v["yeas"], "nays": v["nays"], "other": v["other"], "roll_call": v["roll_call"]}
            write_atomic(OUT / "votes" / f"{uuid}_{v['date'].replace('-', '')}_{per_day[v['date']]}.json", json.dumps(out, indent=2, ensure_ascii=False).encode())
        upper, problems = [], []
        for y in acted:
            got, bad = senate[y].votes(bill)
            upper += got
            problems += bad
        for v in upper:
            per_day[v["date"]] += 1
            out = {"uuid": uuid, "state": "OK", "session": v["date"][:4], "state_bill_id": bill, "chamber": "S", "date": v["date"], "description": v["description"],
                   "yeas": v["counts"]["Aye"], "nays": v["counts"].get("Nay", 0), "other": sum(n for k, n in v["counts"].items() if k not in ("Aye", "Nay")), "roll_call": v["roll_call"]}
            write_atomic(OUT / "votes" / f"{uuid}_{v['date'].replace('-', '')}_{per_day[v['date']]}.json", json.dumps(out, indent=2, ensure_ascii=False).encode())
        floor = [h for h in house if re.match(FLOOR, h["label"]) and not re.search(r"CCR|As adopted", h["label"])]
        unseen = [h for h in floor if h["date"] and h["date"] not in {v["date"] for v in cast}]
        if unseen:
            notes.append("journal shows a House floor action without a vote file: " + "; ".join(f"{h['label']} {h['date']}" for h in unseen))
        # member: every floor vote of both chambers would be in hand
        left_house = any(re.search(r"to Senate", h["label"]) for h in house)
        senate_done = in_hand and not problems or (chamber == "H" and not left_house)
        covered = "member" if senate_done and not unseen and all(v["roll_call"] for v in cast + upper) else "none"
        if problems:
            notes.append("Senate Journal: " + "; ".join(problems))
        if not senate_done and not in_hand:
            notes.append(f"{len(upper)} Senate vote(s) in hand; others may be missing, because the Senate journals are not complete")
        if senate_done and not upper and in_hand:
            notes.append("no recorded Senate vote in the full set of Senate journals")
        if undated:
            notes.append(f"{undated} history entries undated")

        # sponsors: the bill's own text, then authors the journal adds
        people = [(c or chamber, n) for c, n in text["authors"]]
        for c, n in [(c or chamber, n) for y in years for c, n in authors(listing[y]["by"])] + ([] if text["enrolled"] else [x for t in pages_text for x in coauthors(t, bill)] + added):
            if not any(c == c2 and n.split(",")[0] == n2.split(",")[0] and (", " not in n or ", " not in n2 or n == n2) for c2, n2 in people):
                people.append((c, n))
        first = next((i for i, (c, n) in enumerate(people) if c == chamber and n.split(",")[0].split()[-1] == surname), 0)
        people.insert(0, people.pop(first))
        sponsors = [{"sponsor_name": n, "sponsor_type": "cosponsor" if i else "sponsor", "chamber": c} for i, (c, n) in enumerate(people)]

        base = {"uuid": uuid, "state": "OK", "session": str(years[-1]), "state_bill_id": bill}
        write_atomic(OUT / "bill_metadata" / f"{uuid}.json", json.dumps({**base, "title": page["title"], "description": page["title"], "status": status,
                     "state_url": SITE + "Publications/HouseJournals.aspx" if house_index else "https://oksenate.gov/sites/default/files/journals/sj" + history[0]["date"].replace("-", "") + ".pdf", "votes_covered": covered}, indent=2, ensure_ascii=False).encode())
        write_atomic(OUT / "bill_history" / f"{uuid}.json", json.dumps({**base, "history": [{k: h[k] for k in ("date", "action")} for h in history]}, indent=2, ensure_ascii=False).encode())
        write_atomic(OUT / "sponsors" / f"{uuid}.json", json.dumps({**base, "sponsors": sponsors}, indent=2, ensure_ascii=False).encode())
        entry.update(status=status, sponsors=len(sponsors), actions=len(history), votes=len(cast) + len(upper), member_votes=sum(bool(v["roll_call"]) for v in cast + upper), note="; ".join(notes + [x for u, x in notes_by_hand.items() if u == uuid]))

    with open(OUT / "OK_scrape_log.csv", "w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(f, fieldnames=list(log[0]))
        writer.writeheader()
        writer.writerows(log)
    print(f"{sum(e['found'] == 'TRUE' for e in log)} of {len(log)} bills found; {sum(e['votes'] or 0 for e in log if e['votes'])} votes")


if __name__ == "__main__":
    main()
