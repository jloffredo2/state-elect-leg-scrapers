##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape TX bills (metadata, history, sponsors, journal votes), 1995-2007 and 2017-2025
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Bill records come from the history pages at capitol.texas.gov; votes from the House and Senate journals of the days on
# which that history shows a record vote. Downloads are cached in TX/intermediate, so a rerun only fetches what is missing.
# Usage (from the repo root): python3 TX/code/scrape_bills_2026.py

import csv
import html
import json
import os
import re
import ssl
import subprocess
import time
import urllib.parse
import urllib.request
from collections import Counter, defaultdict
from datetime import datetime, timedelta

import certifi

# BILL_FOLDER=TX/output_missing runs the bill list in that folder and writes there
OUT = os.environ.get("BILL_FOLDER", "TX/output_2026")
CACHE = "TX/intermediate"
HOUSE = "https://journals.house.texas.gov/hjrnl"
SENATE = "https://journals.senate.texas.gov/sjrnl"
LRL = "https://lrl.texas.gov"
SSL = ssl.create_default_context(cafile=certifi.where())
last_request = {}


# Downloads ---------------------------------------------------------------
def fetch(url, name):
    """Cached download. None when the server says there is no such file; other errors are retried, then raised."""
    path = os.path.join(CACHE, name)
    if os.path.exists(path):
        with open(path, "rb") as f:
            return f.read()
    if os.path.exists(path + ".missing"):
        return None
    os.makedirs(os.path.dirname(path), exist_ok=True)
    host = urllib.parse.urlparse(url).netloc
    for attempt in range(6):
        time.sleep(max(0, last_request.get(host, 0) + 1 - time.time()))
        try:
            req = urllib.request.Request(urllib.parse.quote(url, safe=":/?&=%"), headers={"User-Agent": "Mozilla/5.0"})
            with urllib.request.urlopen(req, timeout=180, context=SSL) as resp:
                data = resp.read()
            last_request[host] = time.time()
            with open(path + ".tmp", "wb") as f:
                f.write(data)
            os.replace(path + ".tmp", path)
            return data
        except Exception as e:
            last_request[host] = time.time()
            if getattr(e, "code", None) == 404:
                open(path + ".missing", "w").close()
                return None
            print("  retry", url, e, flush=True)
            time.sleep(15 * (attempt + 1))
    raise RuntimeError("no answer from " + url)


def bill_url(session, kind, number):
    return f"https://capitol.texas.gov/BillLookup/History.aspx?LegSess={session}&Bill={kind}{number}"


def fetch_bill(session, kind, number):
    return fetch(bill_url(session, kind, number), f"bills/{session}_{kind}{number}.html")


def house_urls(session):
    """Every numbered House journal day of a session, with the name of its continuation (local calendar) file."""
    for day in range(1, 100):
        if session in ("76R", "77R"):
            yield f"{HOUSE}/{session.lower()}/html/", f"day{day:02d}.htm", f"day{day:02d}{'c' if session == '76R' else 'cont'}.htm"
        elif session == "78R":
            yield f"{HOUSE}/78r/html/", f"day{day:02d}final.htm", f"day{day:02d}cfinal.htm"
        else:
            stem = session if session.endswith("R") else f"{session[:2]}C{session[2]}"
            yield f"{HOUSE}/{session.lower()}/html/", f"{stem}DAY{day:02d}FINAL.HTM", f"{stem}DAY{day:02d}CFINAL.HTM"


def senate_urls(session, day):
    """Names the Senate journal of a date can have: the main file, then the local calendar and addendum files."""
    base = f"{SENATE}/{session.lower()}/html/"
    if session in ("76R", "77R"):
        short = f"{day.month}-{day.day}"
        names = [f"{short}.htm", f"loc{short}.htm" if session == "76R" else f"{short}l.htm"]
    elif session in ("78R", "79R"):
        names = [f"sj{day:%m-%d}-{x}.htm" for x in ("f", "f1", "fa")]
    else:
        called = f"{session[:2]}S{session[2]}" + ("SJ" if session[:2] >= "89" else "")
        stem = f"{session}SJ" if session.endswith("R") else called
        names = [f"{stem}{day:%m-%d}-{x}.HTM" for x in ("F", "F1", "FA")]
    return [(base + n, n) for n in names]


# Input -------------------------------------------------------------------
def split_bill(row):
    kind, number = re.match(r"([A-Z]+)\s*0*(\d+)$", row["bill_num"]).groups()
    return {"H": "HB", "S": "SB", "HJ": "HJR", "SJ": "SJR", "HC": "HCR", "SC": "SCR"}.get(kind, kind), int(number)


def sessions_for(row):
    """Sessions to try: the regular one, or the called sessions when the listing is a one-year (special session) term."""
    year = int(row["term"][:4])
    legislature = (year - 1995) // 2 + 74
    suffix = re.search(r"_(\d)S$", row["uuid"])
    if suffix:
        return [f"{legislature}{suffix.group(1)}"]
    if row["term"][:4] == row["term"][5:]:
        return [f"{legislature}{n}" for n in range(1, 5)]
    return [f"{legislature}R"]


def words(text):
    return {w[:5] for w in re.findall(r"[a-z]{4,}", (text or "").lower())} - {"relat", "provi", "certa"}


def overlap(a, b):
    a, b = words(a), words(b)
    return len(a & b) / min(len(a), len(b)) if a and b else 0.0


with open(f"{OUT}/TX_bills_to_process.csv", newline="") as f:
    bills = list(csv.DictReader(f))


# Bill pages --------------------------------------------------------------
def clean(text):
    return re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", text or "")).replace("\xa0", " ")).strip()


def span(page, name):
    m = re.search(rf'<span id="{name}"[^>]*>(.*?)</span>', page, re.S)
    return clean(m.group(1)) if m else ""


def parse_bill(page):
    page = page.decode("utf-8", "replace")
    bill = {k: span(page, v) for k, v in {
        "last": "lblLastAction", "caption": "lblCaptionText", "authors": "lblAuthor", "coauthors": "lblCoauthor",
        "sponsors": "lblSponsor", "cosponsors": "lblCosponsor", "subjects": "lblSubjects"}.items()}
    committees = []
    for n in (1, 2):
        label, name = span(page, f"lblComm{n}CommitteeLabel"), span(page, f"lblComm{n}CommitteeValue")
        tally = re.findall(r"=(\d+)", span(page, f"lblComm{n}CommitteeVoteValue"))
        if name and len(tally) == 4:
            committees.append({"chamber": label[:1], "name": name, "tally": [int(x) for x in tally]})
    actions = []
    for cells in re.findall(r'<td data-label="Action Chamber">(.*?)</tr>', page, re.S):
        fields = [clean(c) for c in re.split(r"<td[^>]*>", cells)]
        fields += [""] * (6 - len(fields))
        actions.append({"chamber": fields[0], "text": fields[1], "comment": fields[2],
                        "date": datetime.strptime(fields[3], "%m/%d/%Y").date() if fields[3] else None, "page": fields[5]})
    bill.update(committees=committees, actions=actions[::-1])
    return bill


def bill_status(bill, kind):
    texts = [a["text"] for a in bill["actions"]]
    last = re.sub(r"^\d\d/\d\d/\d{4} [A-Z] ", "", bill["last"])
    final = r"^(Effective|See remarks for effective|Signed by the Governor|Filed without the Governor|Filed with the Secretary of State)"
    if any(re.match("Vetoed", t) for t in texts):
        return "Vetoed by the Governor"
    if any(re.match(final, t) for t in texts):
        return "Enacted - " + last
    if kind in ("HR", "SR") and any(re.search(r"^(Resolution )?adopted|^Passed", t, re.I) for t in texts):
        return "Enacted - " + last
    return last


def sponsor_rows(bill, kind):
    own, other = ("H", "S") if kind[0] == "H" else ("S", "H")
    rows = []
    for field, role, chamber in (("authors", "sponsor", own), ("sponsors", "sponsor", other), ("coauthors", "cosponsor", own), ("cosponsors", "cosponsor", other)):
        for name in bill[field].split("|"):
            name = re.sub(r'\s*["“(][^"”)]*["”)]', "", name).strip()
            if name and name not in [r["sponsor_name"] for r in rows if r["chamber"] == chamber]:
                rows.append({"sponsor_name": name, "sponsor_type": role, "chamber": chamber})
    return rows


# Journal text ------------------------------------------------------------
PAGE_HEADS = [
    r"(?:\d{1,4}\s+){0,3}\d+(?:st|nd|rd|th) LEGISLATURE\s*[—–-]+\s*[A-Z ]+ SESSION(?:\s*\d+(?:st|nd|rd|th) Day)?(?:\s+\d{1,4}(?=\s))?",
    r"(?:Sun|Mon|Tues|Wednes|Thurs|Fri|Satur)day, [A-Z][a-z]+ \d+, \d{4}\s+(?:HOUSE|SENATE) JOURNAL(?:\s*[—–-]+\s*\d+(?:st|nd|rd|th) Day)?(?:\s+\d{1,4})?",
    # the same head in the scanned journals, with stray spaces
    r"[A-Z][a-z ]{2,10}\d{1,2}, \d{4}\s+(?:HOUSE|SENATE) JOURNAL(?:\s+\d(?: ?\d){0,3})?",
]


def journal_text(data, pdf=False):
    """Plain text, one line per paragraph for HTML, with running page heads removed."""
    if pdf:
        text = data.decode("utf-8", "replace")
        # the 1995 Senate prints "C.S.H.B. 331", and OCR puts letters and spaces in record numbers
        text = re.sub(r"\b(C\. ?S\. ?)?([HS])\. ?(?:(J|C)\. ?)?([BR])\. ?(?:No\. ?)?(?=\d)", lambda m: ("CS" if m[1] else "") + m[2] + (m[3] or "") + m[4] + " ", text)
        text = re.sub(r"\d{1,4} SENATE JOURNAL\s*[—–-]+\s*[A-Z]+ SESSION|(?:SUN|MON|TUES|WEDNES|THURS|FRI|SATUR)DAY, [A-Z]+ \d+, \d{4}(?:\s+\d{1,4}(?=\s))?", " ", text) if b"SENATE" in data[:3000] else text
        text = re.sub(r"\(Reco\s?rd\s+([\dOoQlILiJ| ]{1,8})\)", lambda m: f"(Record {to_int(m[1])})", text)
    else:
        text = data.decode("utf-8") if b"charset=utf-8" in data[:2000].lower() else data.decode("cp1252", "replace")
        text = re.sub(r"(?is)<(script|style|head)\b.*?</\1>", "", text)
        text = re.sub(r"(?is)<font color=\"?white\"?>.*?</font>", " ", text)
        text = re.sub(r"\s+", " ", text)
        text = re.sub(r"(?i)<(/?p|br|/?div|/tr|/?h\d|li)\b[^>]*>", "\n", text)
        text = html.unescape(re.sub(r"<[^>]+>", "", text))
    text = re.sub(r"[ \t\r\f\xa0]+", " ", text)
    for head in PAGE_HEADS:
        text = re.sub(head, " ", text, flags=re.I)
    return re.sub(r" +", " ", re.sub(r"\s*\n\s*", "\n", text))


def journal_date(text):
    m = re.search(r"([A-Z][A-Za-z]+) (\d{1,2}), ((?:19|20)\d\d)", text[:6000])
    while m:
        try:
            return datetime.strptime(" ".join(m.groups()), "%B %d %Y").date()
        except ValueError:
            m = re.compile(r"([A-Z][A-Za-z]+) (\d{1,2}), ((?:19|20)\d\d)").search(text, m.end(), 6000)
    return None


text_cache = {}


def html_journal(url, name):
    if name not in text_cache:
        data = fetch(url, name)
        text_cache[name] = journal_text(data) if data else None
    return text_cache[name]


def library_journals(session, chamber, day, pages):
    """1995 and 1997: scanned journals at the Legislative Reference Library, whose text layer is kept and the PDF dropped."""
    number = session[:2]
    index = fetch(f"{LRL}/collections/journaldetail.cfm?chamber={chamber}&legSession={number}-0", f"journals/{session}/{chamber}_index.html").decode("utf-8", "replace")
    found = []
    for path, mdy, start in re.findall(r'"(/scanned/[^"]+?/(\d{8})_\d+[A-Za-z]?_(\d+)[^"/]*\.pdf)"', index):
        found.append((datetime.strptime(mdy, "%m%d%Y").date(), int(start), path))
    found = sorted(set(found))
    chosen = [x for x in found if x[0] == day]
    for page in pages:
        before = [x for x in found if x[1] <= page]
        if before and before[-1] not in chosen and abs((before[-1][0] - day).days) <= 3:
            chosen.append(before[-1])
    texts = []
    for _, _, path in sorted(chosen):
        name = f"journals/{session}/{chamber}_{os.path.basename(path)}.txt"
        if name not in text_cache:
            if not os.path.exists(f"{CACHE}/{name}"):
                fetch(LRL + path, f"journals/{session}/current.pdf")
                pdf = f"{CACHE}/journals/{session}/current.pdf"
                subprocess.run(["pdftotext", "-layout", pdf, f"{CACHE}/{name}"], check=True, stderr=subprocess.DEVNULL)
                os.remove(pdf)
            with open(f"{CACHE}/{name}", "rb") as f:
                text_cache[name] = journal_text(f.read(), pdf=True)
        texts.append(text_cache[name])
    return texts


def house_journals(session, day, pages=()):
    """Texts of the House journal of a date: the legislative day on or before it, its continuation, and the day before."""
    if session in ("74R", "75R"):
        yield from library_journals(session, "H", day, pages)
        return
    days = list(house_urls(session))
    get = lambda n, i: html_journal(days[n][0] + days[n][i], f"journals/{session}/house/{days[n][i]}")
    low, high = 0, len(days)
    while high - low > 1:
        mid = (low + high) // 2
        text = get(mid, 1)
        if text is None or journal_date(text) > day:
            high = mid
        else:
            low = mid
    for n in (low, low - 1):
        for i in (1, 2):
            text = get(n, i) if n >= 0 else None
            if text:
                yield text


def senate_journals(session, day, pages=()):
    if session in ("74R", "75R"):
        return library_journals(session, "S", day, pages)
    texts = [t for t in (html_journal(u, f"journals/{session}/senate/{n}") for u, n in senate_urls(session, day)) if t]
    # a reissued journal stands in for the first printing of the same sitting
    opening = lambda t: (re.search(r"met at [\d:]+ [ap]\.m\.", t[:1500]) or [None])[0]
    texts = [t for i, t in enumerate(texts) if not any(opening(t) and opening(t) == opening(u) and abs(len(t) / len(u) - 1) < 0.1 for u in texts[i + 1:])]
    # in 2001 Senator Ratliff presided as acting lieutenant governor and is listed as Mr. President
    return [re.sub(r"Mr\. President", "Ratliff", t) for t in texts] if session == "77R" else texts


# House record votes ------------------------------------------------------
SPEAKERS = {1995: "LANEY", 1997: "LANEY", 1999: "LANEY", 2001: "LANEY", 2003: "CRADDICK", 2005: "CRADDICK", 2007: "CRADDICK", 2009: "STRAUS",
            2017: "STRAUS", 2019: "BONNEN, D", 2021: "PHELAN", 2023: "PHELAN", 2025: "BURROWS"}


def loose(words):
    """A pattern for printed words that allows the stray spaces OCR puts between letters."""
    return r"\s?".join("[,. ]{0,3}" if c == "," else r"\s*" if c == " " else re.escape(c) for c in words)


LABELS = [("Yea", loose("Yeas")), ("Yea", loose("Yea")), ("Nay", loose("Nays")), ("Nay", loose("Nay")), ("NV", loose("Present, not voting")),
          ("Excused", loose("Absent, Excused, Committee Meeting")), ("Excused", loose("Absent, Excused")), ("Absent", loose("Absent"))]
DIGITS = str.maketrans("OoQlILiJ|", "000111111")


def to_int(text):
    return int(re.sub(r"\D", "", text.translate(DIGITS)) or 0)


def list_end(text, start):
    """End of a semicolon list: the first period that does not close an initial or a title."""
    for m in re.compile(r"\.").finditer(text, start):
        before, after = text[:m.start()], text[m.end():m.end() + 6]
        if re.match(r"\s*[;,]", after) or re.search(r"\bMr$", before):
            continue
        if re.search(r"[,\s][A-Z]$", before) and re.match(r"\s?[A-Z]\.\s*[;,]", after):
            continue
        return m.start()
    return len(text)


def member_name(name, speaker):
    name = re.sub(r"\((?:C|Chair)\)|\(.*?\)", "", name).strip(" .;,*")
    name = re.sub(r"(?<=\b[A-Z])\.", "", name)
    return speaker if re.search(r"Speaker", name) else name


def parse_house_record(text, number, speaker, kind, bill):
    """One numbered record vote: tally, each list, and the sentence that states the question."""
    flat = re.sub(r"\s+", " ", text)
    m = re.search(rf"\(Record ?(?:No\.? ?)?{number}\)\W{{0,3}}([\dOolIL]+) Y ?e ?a ?s?\W{{1,3}}([\dOolIL]+) [Nn]? ?a ?y ?s?\b", flat)
    if not m:
        return None
    first = re.compile(rf"(?:{LABELS[0][1]}|{LABELS[1][1]}) ?[—–·:-]+").search(flat, m.end(), m.end() + 400)
    pos, lists = first.start() if first else m.end(), []
    while True:
        # page heads can fall between two lists, so a label may start a little further on
        heads = [(h.start(), -len(label), h, response) for response, label in LABELS
                 for h in [re.compile(rf"(?:{label}) ?[—–·:-]+ ?").search(flat, pos, pos + 90)] if h]
        if not heads:
            break
        _, _, head, response = min(heads, key=lambda h: h[:2])
        end = list_end(flat, head.end())
        lists += [(member_name(n, speaker), response) for n in flat[head.end():end].split(";") if n.strip(" .")]
        pos = end + 1
    vote = {"yeas": to_int(m.group(1)), "nays": to_int(m.group(2)), "roll_call": [x for x in lists if x[0]],
            "description": question(flat, m.start()), "before": flat[max(0, m.start() - 60000):m.start()], "changes": []}
    # Consent calendars: one list of members registering votes, then each bill's own result, as SB 888 (Finnell - no) (135-1-1)
    if re.search(r"results? ?of ?the ?vote", flat[max(0, m.start() - 400):m.end() + 300]):
        stop = re.compile(r"\(Record ?\d+\)").search(flat, pos)
        listing = flat[pos:stop.start() if stop else pos + 20000]
        vote["description"] = "Local, consent and resolutions calendar: third reading and passage"
        own = re.search(rf"\b{kind} ?{bill}\b ?((?:\([^()]*[a-z][^()]*\) ?)*)\( ?(\d+) ?- ?(\d+) ?- ?(\d+) ?\)", listing)
        if not own:
            # a bill listed with nothing after it passed on the group's own result
            listed = re.search(rf"\b{kind} ?{bill}\b(?! ?\()", listing)
            return vote if listed else None
        vote["yeas"], vote["nays"] = int(own.group(2)), int(own.group(3))
        for names, response in re.findall(r"([^()]*?)\s*[—–-]+\s*(no|present, not voting|yes|absent)\b[;,]?", own.group(1)):
            code = {"no": "Nay", "yes": "Yea", "absent": "Absent"}.get(response, "NV")
            vote["changes"] += [(n.strip(" .;"), code) for n in re.split(r", and |,| and ", names) if n.strip(" .;")]
    return vote


def question(flat, end):
    """The sentence that ends in "by (Record N)", with the amendment it is about."""
    before = flat[max(0, end - 6000):end]
    sentence = re.split(r"(?<=[a-z\")\]]\.) (?=[A-Z])|(?<=\d\.) (?=(?:The|CS|HB|SB|HJR|SJR|Amendment) )", before)[-1]
    sentence = re.sub(r"[\s,]*(?:by|\()*\s*$", "", sentence[-300:]).strip()
    amendments = re.findall(r"Amendment No\. ?\d+", before)
    if amendments and not re.search(r"Amendment No|[HS](?:B|JR|CR|R) ?\d", sentence):
        sentence = f"{amendments[-1]}: {sentence}"
    return sentence


# Senate votes ------------------------------------------------------------
LONG = {"HOUSE BILL": "HB", "SENATE BILL": "SB", "HOUSE JOINT RESOLUTION": "HJR", "SENATE JOINT RESOLUTION": "SJR",
        "HOUSE CONCURRENT RESOLUTION": "HCR", "SENATE CONCURRENT RESOLUTION": "SCR", "HOUSE RESOLUTION": "HR", "SENATE RESOLUTION": "SR"}
SHORT = r"(?:C\.?S\.?)?(HB|SB|HJR|SJR|HCR|SCR|HR|SR) ?(\d+)"
TALLY = re.compile(r"Y\s?eas:?\s*([\dOolIL]+)\s*[,.;]\s*N\s?ays:?\s*([\dOolIL]+)(?:\s*,\s*Present[- ]not voting\s*([\dOolIL]+))?\s*[.,]?")
SENATE_LABELS = [("Yea", r"Yeas"), ("Nay", r"Nays"), ("NV", r"Present[- ]not voting"), ("Excused", r"Absent[- ]excused"), ("Absent", r"Absent")]


def senate_names(text):
    names = [n for n in (re.sub(r"\s+", " ", x).strip(" .\"”“") for x in re.split(r",|;| and ", text)) if n]
    return [re.sub(r"^([A-Z])\. (.+)$", r"\2, \1", n) for n in names]


def name_list_end(flat, start):
    m = re.compile(r"(?<!\b[A-Z])\.|(?= (?:Yeas|Nays|Absent|Absent-excused|Present-not voting):)").search(flat, start)
    return m.end() if m else len(flat)


def senate_roster(text):
    """The roll at the opening of the day: every senator named, and those excused (None if one of them came in later)."""
    flat = re.sub(r"\s+", " ", text[:60000])
    # full stops of initials (A. Hinojosa) would end the list
    flat = re.sub(r"\b([A-Z])\. (?=[A-Z][a-z])", r"\1~ ", flat)
    m = re.search(r"(?:following Senators were present|Senators (?:were )?present)[^:]{0,40}: ?([^.]+)\.(?: ?Absent[- ]excused: ?([^.]+)\.| ?Absent: ?([^.]+)\.)*", flat)
    if not m:
        return [], None
    names, excused = senate_names(m.group(1).replace("~", ".")), []
    for more in re.findall(r"Absent(?:[- ]excused)?: ?([^.]+)\.", m.group(0)):
        names += senate_names(more.replace("~", "."))
        excused += senate_names(more.replace("~", "."))
    return sorted(set(names)), None if re.search(r"announced \W?Present", text) else excused


def heading_bill(line):
    m = re.search(r"(HOUSE|SENATE)\s+(?:(JOINT|CONCURRENT)\s+)?(BILL|RESOLUTION)\s+(\d+)", line.replace("HOUSE 2465 ", "HOUSE BILL 2465 "))
    return (LONG[" ".join(x for x in m.groups()[:3] if x)], int(m.group(4))) if m else None


def parse_senate(text, kind, number, previous=None):
    """All tallied votes taken while the bill was before the Senate. `sure` is False when another topic came in between."""
    lines = text.split("\n")
    current, sure, out, last_votes, block, offset = None, True, [], {}, [], 0
    segments = []

    def close():
        if block:
            segments.append((current, sure, "\n".join(block)))
            block.clear()

    for i, line in enumerate(lines):
        caps = not re.search(r"[a-z]", line) and re.search(r"[A-Z]{4}", line)
        found = heading_bill(line) if caps else None
        start = re.match(rf"\W*{SHORT},? (?:Relating|Proposing|In memory|Urging|Requesting|Directing|Creating|Honoring|Recognizing)", line)
        moved = re.search(rf"(?:take up|and that|that)\s+{SHORT}\s+(?:be placed|for consideration)|^{SHORT} was (?:again )?read (?:second|third)", line)
        if found or start or moved:
            g = [x for x in (start or moved).groups() if x] if not found else None
            new = found or (g[0], int(g[1]))
            if new != current or not sure:
                close()
                current, sure = new, True
        elif caps and not re.search(r"\d|AMENDMENT|READING|JOURNAL|COMMITTEE SUBSTITUTE|SESSION|SECTION", line) and len(line) > 9:
            close()
            sure = False
        block.append(line)
    close()

    tail = ""
    for bill, sure, segment in segments:
        flat = re.sub(r"\s+", " ", segment)
        earlier, tail = tail, (tail + " " + flat)[-2500:]
        for m in TALLY.finditer(flat):
            yeas, nays = to_int(m.group(1)), to_int(m.group(2))
            if yeas + nays > 31 or yeas + nays < 10:
                continue
            pos, lists, labelled = m.end(), [], set()
            same = re.compile(r"\s*\(?\s*Same as previous roll ?call").match(flat, pos)
            while not same:
                for response, label in SENATE_LABELS:
                    head = re.compile(rf"\s*{label}: ?").match(flat, pos)
                    if head and response not in labelled:
                        end = name_list_end(flat, head.end())
                        lists += [(n, response) for n in senate_names(flat[head.end():end])]
                        labelled.add(response)
                        pos = end
                        break
                else:
                    break
            vote = {"yeas": yeas, "nays": nays, "roll_call": lists}
            if same and last_votes.get("yeas") == yeas and last_votes.get("nays") == nays:
                vote["roll_call"] = list(last_votes["roll_call"])
            last_votes = vote
            # procedural motions that name the bill outside its own heading
            before = re.split(r"(?<=\bNays )\d+", (earlier + " " + flat[:m.start()])[-2500:])[-1]
            named = re.search(rf"(?:[Cc]onference [Cc]ommittee [Rr]eport on|committee report for) (?:{kind} ?{number})\b[^.]*\.[^.]*$", before) or \
                ("Motion In Writing" in before[-200:] and re.search(rf"\b{kind} {number} by ", before))
            if bill == (kind, number) or named:
                sentence = re.split(r"(?<=[a-z\")\d]\.) (?=[A-Z])", flat[max(0, m.start() - 1500):m.start()])
                text_ = re.sub(r"\s*by the following vote:?\s*$", "", " ".join(sentence[-1:])).strip()
                if re.match(r"The motion (?:to \S+ )?(?:prevailed|was lost|failed)|The motion", text_) and len(sentence) > 1:
                    text_ = f"{sentence[-2].strip()} {text_}"
                amendments = re.findall(r"Floor Amendment No\. ?\d+", flat[:m.start()])
                if amendments and re.search(r"amendment", text_) and not re.search(r"Amendment No", text_):
                    text_ = f"{amendments[-1]}: {text_}"
                # signers' names and absentees left over from the item before
                text_ = re.sub(r"^(?:(?:[A-ZÉÑÍÓÁ.'-]{3,} )+(?=The |Floor |Senator )|Absent(?:-excused)?: [^.]+\. )", "", text_)
                out.append({**vote, "description": text_[-400:], "sure": sure or bool(named),
                            "shared": "Motion In Writing" in before[-200:] and len(set(re.findall(SHORT + r" by ", before[before.rfind("Mr. President"):]))) > 1})
    return out + parse_local(text, kind, number)


def parse_local(text, kind, number):
    """Local and Uncontested Calendar: the votes follow each caption as (viva voce vote) (31-0) (30-1) "Nay" Hancock."""
    out = []
    if not re.search(r"LOCAL AND UNCONTESTED", text):
        return out
    entry = re.compile(rf"(?:^|\n)\W*(?:C\.?S\.?)?{kind} ?{number} [({{]([^)]+)\)(.*?)(?=\n\W*(?:C\.?S\.?)?(?:HB|SB|HJR|SJR|HCR|SCR|HR|SR) ?\d+ \([A-Z]|\n\W*(?:Senator|Committee Amendment|Floor Amendment|The )|\Z)", re.S)
    for m in entry.finditer(text):
        flat = re.sub(r"\s+", " ", m.group(2))[:4000]
        found = [x for x in re.finditer(r"\(([\dOolI]+) ?- ?([\dOolI]+)(?: ?- ?[\dOolI]+)?\)([^()]*)", flat) if 10 <= to_int(x.group(1)) + to_int(x.group(2)) <= 31]
        questions = {2: ["Suspension of the three-day rule", "Final passage"],
                     3: ["Passage to engrossment or third reading", "Suspension of the three-day rule", "Final passage"]}.get(len(found), ["Passage"] * len(found))
        for n, x in enumerate(found):
            lists = []
            # the 2001 journal puts the names before the quoted label, later ones after it
            quoted = re.split(r"[\"“”]+ ?(Nays?|Present[- ]not voting|Absent(?:[- ]excused)?) ?[\"“”]+", x.group(3))
            first = quoted[0].strip(" .,;:") == ""
            for i in range(1, len(quoted), 2):
                label, names = quoted[i], quoted[i + 1] if first else quoted[i - 1]
                response = {"N": "Nay", "P": "NV"}.get(label[0], "Excused" if "excused" in label else "Absent")
                lists += [(name, response) for name in senate_names(names)]
            out.append({"yeas": to_int(x.group(1)), "nays": to_int(x.group(2)), "roll_call": lists, "sure": True,
                        "description": f"Local and Uncontested Calendar: {questions[n]}"})
    return out


# Names in the scanned journals ---------------------------------------------
# Members as the journals print them; OCR text is matched to these lists, and a list that does not match is dropped
HOUSE_74 = """Alexander|Allen|Alonzo|Alvarado|Averitt|Bailey|Berlanga|Black|Bosse|Brady|Brimer|Carona|Carter|Chisum|Clemons|Coleman
Combs|Conley|Cook|Corte|Counts|Crabb|Craddick|Cuellar, H|Cuellar, R|Culberson|Danburg|Davila|Davis|De La Garza|Dear|Delisi|Denny|Driver|Dukes
Duncan|Dutton|Edwards|Ehrhardt|Eiland|Elkins|Farrar|Finnell|Gallego|Giddings|Glaze|Goodman|Goolsby|Gray|Greenberg|Grusendorf|Gutierrez|Haggerty
Hamric|Harris|Hartnett|Hawley|Heflin|Hernandez|Hightower|Hilbert|Hilderbran|Hill|Hirschi|Hochberg|Holzheauser|Horn|Howard|Hudson|Hunter, B
Hunter, T|Jackson|Janek|Johnson|Jones, D|Jones, J|Junell|Kamel|King|Krusee|Kubiak|Kuempel|Laney|Lewis, G|Lewis, R|Longoria|Luna|Madden|Marchant
Maxey|McCall|McCoulskey|McDonald|Moffat|Moreno|Mowery|Munoz|Naishtat|Nixon|Oakley|Ogden|Oliveira|Park|Patterson|Pickett|Pitts|Place|Price|Puente
Rabuck|Ramsay|Rangel|Raymond|Reyna|Rhodes|Rodriguez|Romo|Rusling|Sadler|Saunders|Seidlits|Serna|Shields|Siebert|Smithee|Solis|Solomons|Staples
Stiles|Swinford|Talton|Telford|Thompson|Tillery|Torres|Turner, B|Turner, S|Uher|Van de Putte|Walker|West|Williamson|Willis|Wilson|Wohlgemuth
Wolens|Woolley|Yarbrough|Yost|Zbranek"""
HOUSE_75 = """Alexander|Allen|Alvarado|Averitt|Bailey|Berlanga|Bonnen|Bosse|Brimer|Burnam|Carter|Chavez|Chisum|Christian|Clark|Coleman|Cook
Corte|Counts|Crabb|Craddick|Cuellar|Culberson|Danburg|Davila|Davis|Delisi|Denny|Driver|Dukes|Dunnam|Dutton|Edwards|Ehrhardt|Eiland|Elkins|Farrar
Finnell|Flores|Gallego|Galloway|Garcia|Giddings|Glaze|Goodman|Goolsby|Gray|Greenberg|Grusendorf|Gutierrez|Haggerty|Hamric|Hartnett|Hawley|Heflin
Hernandez|Hightower|Hilbert|Hilderbran|Hill|Hinojosa|Hirschi|Hochberg|Hodge|Holzheauser|Horn|Howard|Hunter|Hupp|Isett|Jackson|Janek|Jones, D
Jones, J|Junell|Kamel|Keel|Keffer|King|Krusee|Kubiak|Kuempel|Laney|Lewis, G|Lewis, R|Longoria|Luna|Madden|Marchant|Maxey|McCall|McClendon
McReynolds|Merritt|Moffat|Moreno|Mowery|Naishtat|Nixon|Oakley|Ogden|Oliveira|Olivo|Palmer|Patterson|Pickett|Pitts|Place|Price|Puente|Rabuck|Ramsay
Rangel|Raymond|Reyna, A|Reyna, E|Rhodes|Rodriguez|Roman|Sadler|Seaman|Serna|Shields|Siebert|Smith|Smithee|Solis|Solomons|Staples|Stiles|Swinford
Talton|Telford|Thompson|Tillery|Torres|Turner, B|Turner, S|Uher|Van de Putte|Walker|West|Williams|Williamson|Wilson|Wise|Wohlgemuth|Wolens|Woolley
Yarbrough|Zbranek"""
SENATE_74 = """Armbrister|Barrientos|Bivins|Brown|Cain|Ellis|Gallegos|Galloway|Harris|Haywood|Henderson|Leedom|Lucio|Luna|Madla|Moncrief
Montford|Nelson|Nixon|Patterson|Ratliff|Rosson|Shapiro|Sibley|Sims|Truan|Turner|Wentworth|West|Whitmire|Zaffirini"""
SENATE_75 = """Armbrister|Barrientos|Bivins|Brown|Cain|Carona|Duncan|Ellis|Fraser|Gallegos|Galloway|Harris|Haywood|Lindsay|Lucio|Luna|Madla
Moncrief|Nelson|Nixon|Ogden|Patterson|Ratliff|Shapiro|Shapleigh|Sibley|Truan|Wentworth|West|Whitmire|Zaffirini"""
SCANNED = {k: re.split(r"[|\n]", v) for k, v in {("74R", "H"): HOUSE_74, ("75R", "H"): HOUSE_75, ("74R", "S"): SENATE_74, ("75R", "S"): SENATE_75}.items()}


def distance(a, b):
    row = list(range(len(b) + 1))
    for i, x in enumerate(a, 1):
        row, prev = [i], row
        for j, y in enumerate(b, 1):
            row.append(min(prev[j] + 1, row[-1] + 1, prev[j - 1] + (x != y)))
    return row[-1]


def match_scanned(name, roster):
    squash = lambda x: re.sub(r"[^a-z]", "", x.lower())
    target = squash(re.sub(r"8$", "B", name))
    scores = sorted((distance(target, squash(r)), r) for r in roster)
    best, second = scores[0], scores[1]
    # initials must be read exactly, and a longer surname may be off by up to two letters
    limit = 0 if "," in best[1] or len(target) < 4 else 1 if len(best[1]) < 6 else 2
    return best[1] if best[0] <= limit and second[0] > best[0] + (best[0] > 0) else None


def match_list(lists, roster):
    """Each scanned name to one member; None when any name stays unmatched. Names run together by a lost comma are split,
    and a badly read name may take the closest member not yet on the list."""
    out = []
    for name, response in lists:
        hit, pieces = match_scanned(name, roster), name.split(" ")
        parts = [match_scanned(x, roster) for x in pieces]
        if not hit and len(pieces) > 1 and all(parts):
            out += [(x, response) for x in parts]
        else:
            out.append((hit, response) if hit else ("?" + name, response))
    for i, (name, response) in enumerate(out):
        if name[0] == "?":
            used = {n for n, _ in out}
            squash = lambda x: re.sub(r"[^a-z]", "", x.lower())
            scores = sorted((distance(squash(name), squash(r)), r) for r in roster if r not in used)
            if not scores or scores[0][0] > 3 or (len(scores) > 1 and scores[1][0] == scores[0][0]):
                return None
            out[i] = (scores[0][1], response)
    return out


def finish_senate(vote, roster, session, excused=None):
    """Senate journals name only the nays and absentees of a lopsided vote. The rest of the day's roll is the yeas, and is
    written only when yeas, nays and named absentees add up to the whole roll. The local calendar does not print absentees:
    there the senators excused for the day fill the gap when they are exactly as many as are missing."""
    lists = vote["roll_call"]
    if (session, "S") in SCANNED:
        lists = match_list(lists, SCANNED[(session, "S")])
        roster = SCANNED[(session, "S")]
    source = "printed"
    if lists is not None:
        gap = len(roster) - vote["yeas"] - vote["nays"] - sum(r == "NV" for _, r in lists)
        if excused and vote["description"].startswith("Local and") and not any(r in ("Absent", "Excused") for _, r in lists) and len(excused) == gap:
            absent = [(n, "Excused") for n in excused]
            absent = match_list(absent, roster) if (session, "S") in SCANNED else absent
            lists = lists + (absent or [])
        named = [n for n, _ in lists]
        count = Counter(r for _, r in lists)
        if count["Yea"] == 0 and vote["yeas"] and roster and len(set(named)) == len(named) and set(named) <= set(roster) \
                and count["Nay"] == vote["nays"] and vote["yeas"] == len(roster) - len(named):
            lists = [(n, "Yea") for n in roster if n not in named] + lists
            source = "derived"
    return checked(vote, lists, source)


def checked(vote, lists, source="printed"):
    """Keep a member list only when it reproduces the printed tally."""
    lists = lists or []
    count = Counter(r for _, r in lists)
    names = [n for n, _ in lists]
    good = count["Yea"] == vote["yeas"] and count["Nay"] == vote["nays"] and len(set(names)) == len(names)
    return {**vote, "roll_call": lists if good else [], "source": source if good else "tally", "other": sum(count.values()) - count["Yea"] - count["Nay"] if good else None}


# Votes of one bill -------------------------------------------------------
def committee_votes(bill):
    """The bill page's committee tally, dated by the one committee report it can belong to."""
    out = []
    for c in bill["committees"]:
        reports = [a for a in bill["actions"] if a["chamber"] == c["chamber"] and re.match(r"Reported (un)?favorably", a["text"])]
        ayes, nays, present, absent = c["tally"]
        if ayes + nays > 0 and len(reports) == 1:
            body = "House" if c["chamber"] == "H" else "Senate"
            out.append({"chamber": c["chamber"], "date": reports[0]["date"], "yeas": ayes, "nays": nays, "other": present + absent, "roll_call": [],
                        "source": "tally", "description": f"{body} {c['name']} Committee: {reports[0]['text']}"})
    return out


def floor_votes(bill, session, kind, number):
    """Every floor record vote the history shows, read from the journal of its day. Returns the votes and those not found."""
    votes, missing = [], []
    speaker = SPEAKERS[1995 + 2 * (int(session[:2]) - 74)]
    records = [a for a in bill["actions"] if re.match(r"Record vote", a["text"])]
    seen = set()
    for a in (x for x in records if x["chamber"] == "H"):
        number_found = re.search(r"\d+", a["comment"])
        rv = int(number_found.group()) if number_found else None
        if rv in seen:
            continue
        seen.add(rv)
        vote = None
        pages = [int(a["page"])] if a["page"].isdigit() else []
        if rv:
            for text in house_journals(session, a["date"], pages):
                vote = parse_house_record(text, rv, speaker, kind, number)
                if vote:
                    break
        if not vote:
            missing.append(f"House RV {rv} {a['date']}")
            continue
        lists = vote["roll_call"]
        if (session, "H") in SCANNED:
            lists = match_list([(speaker.title() if n == speaker else n, r) for n, r in lists], SCANNED[(session, "H")])
        for name, response in vote.pop("changes"):
            first_last = re.match(r"([A-Z])\. (.+)", name)
            name = f"{first_last.group(2)}, {first_last.group(1)}" if first_last else name
            hits = [n for n, _ in lists or [] if n == name] or [x for x in [match_scanned(name, SCANNED.get((session, "H"), ["", ""]))] if x]
            lists = [(n, response if n == hits[0] else r) for n, r in lists or []] if hits else None
        before = vote.pop("before")
        mentioned = re.search(rf"{kind} ?{number}\b", before) is not None
        # a bill can rest on another bill's record vote ("using the vote recorded on HB 2388") or on one motion for a whole calendar
        heading = list(re.finditer(r"\b(?:C ?S ?)?(HB|SB|HJR|SJR) ?(\d+) ?[-—–]? (?=[A-Z]{2,} ?[A-Z]{2,})", before))
        other = heading and heading[-1].groups() != (kind, str(number)) and not re.search(rf"{kind} ?{number}\b", before[heading[-1].start():])
        shared = not vote["description"].startswith("Local, consent") and (bool(other) or "to place the bills on" in before[-800:])
        vote = checked(vote, lists)
        votes.append({**vote, "chamber": "H", "date": a["date"], "mentioned": mentioned, "shared": shared, "description": f"{vote['description']} (Record {rv})"})
    senate = defaultdict(list)
    for a in records:
        if a["chamber"] == "S":
            senate[a["date"]].append(a)
    # a sitting that runs past midnight is printed under the day it began, so neighbouring days are counted together
    groups = []
    for day in sorted(senate):
        if groups and (day - groups[-1][-1]).days <= 1:
            groups[-1].append(day)
        else:
            groups.append([day])
    for days in groups:
        expected = [a for d in days for a in senate[d]]
        pages = {d: sorted({int(a["page"]) for a in senate[d] if a["page"].isdigit()}) for d in days}
        # on a day with two sittings, the one continued from the day before came first
        texts = [(d, t) for d in days for t in sorted(senate_journals(session, d, pages[d]), key=lambda t: "(Continued)" not in t[:400])]
        found = [(d, v) for d, t in texts for v in parse_senate(t, kind, number)]
        rolls = [senate_roster(t) for _, t in texts]
        if (session, "S") not in SCANNED and (not any(r[0] for r in rolls) or len(found) < len(expected)):
            for back in range(1, 9):
                day = days[0] - timedelta(days=back)
                earlier = senate_journals(session, day)
                if back == 1 or not found:
                    found = [(day, v) for t in earlier for v in parse_senate(t, kind, number)] + found if len(found) < len(expected) else found
                # the excused list may have changed since, so only the names of the members are taken
                rolls += [(senate_roster(t)[0], None) for t in earlier]
                if earlier and any(r[0] for r in rolls):
                    break
        sure = [x for x in found if x[1]["sure"]]
        if len(found) == len(expected) or len(sure) < len(expected) and len(found) <= len(expected):
            sure = found
        if len(sure) != len(expected):
            missing.append(f"Senate {days[0]}: history {len(expected)}, journal {len(sure)}")
        for i, (day, v) in enumerate(sure):
            same = [t for d, t in texts if d == day]
            roster, excused = next((senate_roster(t) for t in same if senate_roster(t)[0]), next((r for r in rolls if r[0]), ([], None)))
            if any(re.search(r"announced \W?Present", t) for t in same) or not any(senate_roster(t)[0] for t in same):
                excused = None
            v = finish_senate(v, roster, session, excused)
            votes.append({**v, "chamber": "S", "date": expected[i]["date"] if len(sure) == len(expected) else day, "mentioned": True})
    return votes, missing


# Main --------------------------------------------------------------------
def write_json(folder, name, ids, rest):
    with open(f"{OUT}/{folder}/{name}.json", "w") as f:
        json.dump({**ids, **rest}, f, indent=2, ensure_ascii=False)


def same_bill(row, bill):
    """The caption matches our title, or partly matches it and an author is our sponsor."""
    shared = max(overlap(bill["caption"], row["title"]), overlap(bill["caption"], re.sub(r"^.*?AN ACT|\b\d-\d+\b", "", row["text_start"])))
    surname = re.split(r"[, ]", row["sponsor"].strip())[0].lower()
    sponsored = bool(surname) and surname in " ".join([bill["authors"], bill["coauthors"]]).lower()
    return True if shared >= 0.5 or (shared >= 0.2 and sponsored) else None


def scrape_bill(row):
    kind, number = split_bill(row)
    tried = []
    for session in sessions_for(row):
        page = fetch_bill(session, kind, number)
        bill = parse_bill(page) if page else None
        if bill and bill["caption"] and bill["actions"]:
            tried.append((overlap(bill["caption"], row["title"]), bill_status(bill, kind).startswith("Enacted") == (row["enacted"] == "TRUE"), session, bill))
    if not tried:
        return {"found": False}
    _, _, session, bill = max(tried, key=lambda x: (round(x[0], 1), x[1]))
    same = same_bill(row, bill)
    result = {"found": True, "same_bill": same, "page_title": bill["caption"]}
    if not same:
        return {**result, "note": f"caption and sponsor do not match ours; page authors {bill['authors']}"}
    uuid, url = row["uuid"], bill_url(session, kind, number)
    ids = {"uuid": uuid, "state": "TX", "session": session, "state_bill_id": f"{kind} {number}"}
    votes, missing = floor_votes(bill, session, kind, number)
    shared = [v for v in votes if v.get("shared")]
    votes = sorted([v for v in votes if not v.get("shared")] + committee_votes(bill), key=lambda v: v["date"])
    floor = [v for v in votes if " Committee: " not in v["description"]]
    covered = "none" if missing and not floor else "member"
    if covered == "none":
        votes = []
    status = bill_status(bill, kind)
    write_json("bill_metadata", uuid, ids, {"title": bill["caption"], "description": bill["subjects"], "status": status, "state_url": url, "votes_covered": covered})
    body = {"H": "House: ", "S": "Senate: "}
    history = [{"date": str(a["date"]) if a["date"] else None,
                "action": body.get(a["chamber"], "") + a["text"] + (f" {a['comment']}" if a["comment"] else "") + (f" (journal pg: {a['page']})" if a["page"] else "")}
               for a in bill["actions"]]
    write_json("bill_history", uuid, ids, {"history": history})
    sponsors = sponsor_rows(bill, kind)
    write_json("sponsors", uuid, ids, {"sponsors": sponsors})
    seen = Counter()
    for n, v in enumerate(votes, 1):
        key = (v["chamber"], v["date"], v["description"], v["yeas"], v["nays"])
        seen[key] += 1
        description = v["description"] + (f" (vote {seen[key]})" if seen[key] > 1 else "")
        write_json("votes", f"{uuid}_{v['date']:%Y%m%d}_{n}", ids, {
            "chamber": v["chamber"], "date": str(v["date"]), "description": description, "yeas": v["yeas"], "nays": v["nays"], "other": v["other"],
            "roll_call_source": v["source"], "roll_call": [{"name": a, "response": b} for a, b in v["roll_call"]]})
    short = [x for x in missing if x.startswith("House") or int(x.split("history ")[1].split(",")[0]) > int(x.split("journal ")[1])]
    extra = [x for x in missing if x not in short]
    notes = (["not found in journal: " + "; ".join(short)] if short else []) + (["journal shows more votes than the history: " + "; ".join(extra)] if extra else []) + [f"Record vote text lacks the bill number: {v['description'][:80]}" for v in floor if not v["mentioned"] and not v["description"].startswith("Local, consent")] + \
        [f"vote left out, taken on several bills at once or on another bill: {v['date']} {v['yeas']}-{v['nays']}" for v in shared]
    return {**result, "status": status, "sponsors": len(sponsors), "actions": len(history), "votes": len(votes),
            "member_votes": sum(bool(v["roll_call"]) for v in votes), "note": " | ".join(notes)}


def main():
    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        os.makedirs(f"{OUT}/{folder}", exist_ok=True)
        # everything in these folders is this script's own output, rebuilt from the cache
        for name in os.listdir(f"{OUT}/{folder}"):
            os.remove(f"{OUT}/{folder}/{name}")
    fields = ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"]
    log = []
    for row in bills:
        try:
            result = scrape_bill(row)
        except Exception as e:
            result = {"found": None, "note": f"failed: {e!r}"}
        log.append({"uuid": row["uuid"], **result})
        print(row["uuid"], result.get("votes"), result.get("note"), flush=True)
    keys = defaultdict(list)
    for row in bills:
        keys[(tuple(sessions_for(row)), split_bill(row))].append(row["uuid"])
    twins = {u: [x for x in group if x != u] for group in keys.values() for u in group if len(group) > 1}
    for entry in log:
        if entry["uuid"] in twins:
            entry["note"] = " | ".join(x for x in [entry.get("note"), "same bill as " + ", ".join(twins[entry["uuid"]])] if x)
    with open(f"{OUT}/TX_scrape_log.csv", "w", newline="") as f:
        out = csv.DictWriter(f, fields, restval="")
        out.writeheader()
        for entry in log:
            out.writerow({k: {True: "TRUE", False: "FALSE", None: "NA"}.get(v, v) if isinstance(v, (bool, type(None))) else v for k, v in entry.items()})


if __name__ == "__main__":
    main()
