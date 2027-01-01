##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build HI bill records (metadata, history, sponsors, votes), 2001-2008
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Status records and journals come from data.capitol.hawaii.gov. Downloads are cached in HI/intermediate;
# journal PDFs are deleted once converted to text. The script stops if the site refuses a request.
# Usage (from the repo root): python3 HI/code/scrape_bills.py [first term year ...]; needs pdftotext, tesseract, certifi

import csv, difflib, glob, html, json, os, re, ssl, subprocess, sys, time, zipfile
import urllib.error, urllib.parse, urllib.request
from collections import Counter

import certifi

HOST = "https://data.capitol.hawaii.gov"
# BILL_FOLDER=HI/output_missing runs the bill list in that folder and writes there
CACHE, OUT = "HI/intermediate", os.environ.get("BILL_FOLDER", "HI/output")
TERMS = [int(x) for x in sys.argv[1:]] or [2007, 2005, 2003, 2001]
for d in ("html", "index", "text", "pdf"):
    os.makedirs(f"{CACHE}/{d}", exist_ok=True)
for d in ("bill_metadata", "bill_history", "sponsors", "votes"):
    os.makedirs(f"{OUT}/{d}", exist_ok=True)


# Downloads ---------------------------------------------------------------
class NoRedirect(urllib.request.HTTPRedirectHandler):
    def redirect_request(self, *args, **kwargs):
        return None


opener = urllib.request.build_opener(
    NoRedirect, urllib.request.HTTPSHandler(context=ssl.create_default_context(cafile=certifi.where())))
last_request = 0


def get(path, file):
    """Cached bytes; None when the page does not exist; False when the fetch failed."""
    global last_request
    if os.path.exists(file):
        return open(file, "rb").read()
    if os.path.exists(file + ".404"):
        return None
    for attempt in range(4):
        time.sleep(max(0, 2.1 - (time.time() - last_request)))
        try:
            request = urllib.request.Request(HOST + urllib.parse.quote(path), headers={"User-Agent": "Mozilla/5.0"})
            body = opener.open(request, timeout=300).read()
            last_request = time.time()
            if b"captcha" in body[:5000].lower() or b"just a moment" in body[:5000].lower():
                sys.exit(f"challenge page: {path}")
            with open(file + ".tmp", "wb") as f:
                f.write(body)
            os.replace(file + ".tmp", file)
            return body
        except urllib.error.HTTPError as e:
            last_request = time.time()
            if e.code in (403, 429):
                sys.exit(f"refused ({e.code}): {path}")
            if e.code == 404:
                open(file + ".404", "w").close()
                return None
            time.sleep(15 * (attempt + 1))
        except OSError:
            last_request = time.time()
            time.sleep(15 * (attempt + 1))
    return False


def clean(x):
    return re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", x))).strip()


def page_text(path, file):
    body = get(path, file)
    return body.decode("cp1252", "replace") if body else body


def journal_index(chamber, year):
    page = page_text(f"/sessions/journal/{chamber}/{year}/", f"{CACHE}/index/{chamber}_{year}.html")
    return [urllib.parse.unquote(x) for x in re.findall(r'HREF="([^"]+\.pdf)"', page)]


def ocr_page(pdf, page, width, height):
    """A scanned page without a text layer, each column read by tesseract."""
    columns = []
    for x in (0, width // 2):
        scale = 250 / 72
        image = subprocess.run(["pdftoppm", "-r", "250", "-gray", "-f", str(page), "-l", str(page), "-x", str(int(x * scale)), "-y", "0",
                                "-W", str(int(width / 2 * scale)), "-H", str(int(height * scale)), pdf], capture_output=True, check=True).stdout
        columns.append(subprocess.run(["tesseract", "-", "-", "--psm", "4"], input=image, capture_output=True,
                                      env={**os.environ, "OMP_THREAD_LIMIT": "1"}).stdout.decode("utf-8", "replace"))
    return "\n".join(columns)


def journal_text(path, columns=True):
    """Text of a journal PDF, page by page; day pages have two columns, read one after the other."""
    name = os.path.basename(path).replace(" ", "_")
    text = f"{CACHE}/text/{name[:-4]}.txt"
    if not os.path.exists(text):
        pdf = f"{CACHE}/pdf/{name}"
        if not get(path, pdf):
            return None
        if columns:
            info = subprocess.run(["pdfinfo", pdf], capture_output=True, text=True, errors="replace").stdout
            width, height = (int(float(x)) for x in re.search(r"Page size:\s+([\d.]+) x ([\d.]+)", info).groups())
            half = [subprocess.run(["pdftotext", "-x", str(x), "-y", "0", "-W", str(width // 2), "-H", str(height + 9), pdf, "-"],
                                   capture_output=True, check=True).stdout.decode("utf-8", "replace").split("\f")
                    for x in (0, width // 2)]
            pages = [left + "\n" + right for left, right in zip(*half)][:int(re.search(r"Pages:\s+(\d+)", info)[1])]
            blank = [i for i, page in enumerate(pages) if len(page.strip()) < 50]
            # pages read by ocr_pages.py; any it has not read are read here
            for i in blank:
                read = f"{CACHE}/ocr/{name[:-4]}/p{i + 1:04d}.txt"
                if os.path.exists(read):
                    with open(read, encoding="utf-8", errors="replace") as f:
                        pages[i] = f.read()
                else:
                    pages[i] = ocr_page(pdf, i + 1, width, height)
            body = "\f".join(pages)
        else:
            body = subprocess.run(["pdftotext", pdf, "-"], capture_output=True, check=True).stdout.decode("utf-8", "replace")
        with open(text + ".tmp", "w", encoding="utf-8") as f:
            f.write(body)
        os.replace(text + ".tmp", text)
        os.remove(pdf)
    return open(text, encoding="utf-8", errors="replace").read()


# Status records ----------------------------------------------------------
MDY = re.compile(r"(\d+)/(\d+)/(\d+)")


def iso(text):
    m, d, y = (int(x) for x in MDY.match(text).groups())
    return f"{y if y > 99 else 2000 + y}-{m:02}-{d:02}"


def parse_page(page):
    """The saved status page: title, introducers and every action of the legislature so far."""
    def field(label):
        m = (re.search(rf"{label}:?\s*(?:</[^>]+>\s*)*</td>\s*<td[^>]*>(.*?)</td>", page, re.S | re.I)
             or re.search(rf"{label}:?\s*</div>\s*<div[^>]*>(.*?)</div>", page, re.S | re.I))
        return clean(m[1]) if m else ""
    actions = []
    for row in re.findall(r"<tr[^>]*>(.*?)</tr>", page, re.S | re.I):
        cells = [clean(c) for c in re.findall(r"<td[^>]*>(.*?)</td>", row, re.S | re.I)]
        if len(cells) == 3 and re.fullmatch(r"\d+/\d+/\d+", cells[0]) and cells[2]:
            actions.append((iso(cells[0]), cells[1], cells[2]))
    generated = re.search(r"Generated on\s*(\d+/\d+/\d+)", page)
    return dict(title=field("Measure Title"), description=field("Description") or field("Report Title"),
                introducers=field(r"Introducer(?:\(s\)|s)"), actions=actions,
                generated=iso(generated[1]) if generated else "")


def parse_feed(feed):
    """The 2008 per-bill feed: the same actions, newest first, without title or introducers."""
    actions = []
    for item in re.findall(r"<item>(.*?)</item>", feed, re.S):
        head = clean(re.search(r"<title>(.*?)</title>", item, re.S)[1])
        m = re.match(r"(\d+/\d+/\d+) [A-Z]+\d+:\s*(.*)", head, re.S)
        kind = re.search(r"<description>[^<]*?: (House|Senate)? ?Status Update", item)
        number = int(re.search(r"_(\d+)</guid>", item)[1])
        chamber = {"House": "H", "Senate": "S"}.get(kind[1] if kind else None, "D")
        if m:
            actions.append((iso(m[1]), number, chamber, m[2]))
    actions.sort(key=lambda a: (a[0], a[1]))
    return [(a[0], a[2], a[3]) for a in actions]


# Names and votes ---------------------------------------------------------
TITLES = re.compile(r"\b(?:Representative|Rep\.?|Senator|Sen\.?)\s?\(?s?\)?\s*")


def split_names(text):
    text = TITLES.sub(" ", text or "").replace("`", "'")
    text = re.sub(r"\band\b|;", ",", text)
    names = [re.sub(r"\s+", " ", n).strip(" .;:") for n in text.split(",")]
    return [n for n in names if n and n.lower() != "none"]


COMMITTEE = re.compile(
    r"(\d+) Aye\(?s?\)?\s*(?::\s*(?P<aye>.*?))?\s*;?\s*Aye\(?s?\)? with reservations\s*:\s*(?P<res>.*?)[;.]?\s*"
    r"(\d+) No\(?es\)?\s*:\s*(?P<no>.*?)[;.]?\s*(?:and\s*)?(\d+) Excused\s*:\s*(?P<exc>.*?)\.?\s*$", re.I)
LISTED = re.compile(
    r"with (\d+) Ayes:?\s*(?P<aye>.*?);\s*(\d+) Noes:?\s*(?P<no>.*?);\s*and (\d+) Excused:?\s*(?P<exc>.*?)\.?\s*$", re.I)
SENATE = re.compile(
    r"Ayes,\s*(\d+)\s*[;.]?\s*(?:Aye\(?s?\)? with reservations\s*:\s*(?P<res>.*?)\s*\.)?\s*"
    r"Noes,\s*(\d+|none)\s*(?:\((?P<no>.*?)\)(?=\.))?\.?\s*Excused,\s*(\d+|none)\s*(?:\((?P<exc>.*?)\)(?=\.))?", re.I)
HOUSE = re.compile(
    r"\bwith\s+(?P<no>.*?)\s+voting no\s*(?:\((\d+)\))?,?\s*and\s+(?P<exc>.*?)\s+excused", re.I)
OVERRIDE = re.compile(
    r"with\s+(\d*)\s*Ayes;?\s*(\d*)\s*Noes\s*(?P<no>.*?);?\s*and\s+(\d*)\s*Excused\s*(?P<exc>.*?)\.?\s*$", re.I)


def number(x):
    return 0 if x is None or x.lower() == "none" else int(x)


def parse_vote(chamber, text):
    """A vote in an action: counts, the names printed, and its kind; None when the action has none."""
    m = COMMITTEE.search(text)
    if m:
        ayes, noes, excused = int(m[1]), int(m[4]), int(m[6])
        floor = m["aye"] is None or "Final Reading" in text
        plain, reserved = split_names(m["aye"]), split_names(m["res"])
        if floor:
            plain = reserved = []
        elif reserved and len(plain) == ayes:
            # a few 2001 committee counts leave out the ayes with reservations
            ayes += len(reserved)
        return dict(kind="floor" if floor else "committee", ayes=ayes, noes=noes, excused=excused,
                    aye_names=plain + reserved,
                    no_names=split_names(m["no"]), excused_names=split_names(m["exc"]))
    m = LISTED.search(text) if chamber == "H" else None
    if m:
        return dict(kind="floor", ayes=int(m[1]), noes=int(m[3]), excused=int(m[5]), aye_names=split_names(m["aye"]),
                    no_names=split_names(m["no"]), excused_names=split_names(m["exc"]))
    m = SENATE.search(text)
    if m:
        return dict(kind="floor", ayes=int(m[1]), noes=number(m[3]), excused=number(m[5]), aye_names=[],
                    no_names=split_names(m["no"]), excused_names=split_names(m["exc"]))
    m = OVERRIDE.search(text) if re.search("overrid", text, re.I) else None
    if m:
        no, exc = split_names(m["no"]), split_names(m["exc"])
        return dict(kind="floor", ayes=int(m[1]) if m[1] else None, noes=len(no), excused=len(exc), aye_names=[],
                    no_names=no, excused_names=exc)
    m = HOUSE.search(text)
    if m and chamber == "H":
        no, exc = split_names(m["no"]), split_names(m["exc"])
        return dict(kind="floor", ayes=None, noes=len(no), excused=len(exc), aye_names=[], no_names=no, excused_names=exc)
    return None


# House Journal: aye counts -----------------------------------------------
# The status record names the House members voting no or excused; the journal prints the count of ayes.
CALL = {"HB": "H.B.", "SB": "S.B.", "HCR": "H.C.R.", "SCR": "S.C.R."}
journals = {}
# a date alone on a line opens each day; the scans read 1 as l or I and 0 as O, and drop spaces
DATE_LINE = re.compile(r"^[^\w\n]*(?:Mon|Tues|Wednes|Thurs|Fri|Satur|Sun)day,\s*(January|February|March|April|May|June|July|August|"
                       r"September|October|November|December)\s*([\dlIO]{1,2})\s*[,.]\s*([\dlIO]{4})[^\w\n]*$", re.M)
MONTHS = "January February March April May June July August September October November December".split()


def tidy(text):
    text = re.sub(r"\n[^\n]{0,12}20\d\d\s+HOUSE\s+J?[^\n]{0,12}(?=\n)|\n[^\n]{0,8}NAL\s*[-–—][^\n]*", "\n", text)
    text = re.sub(r"\n\s*\d{1,4}\s*(?=\n)", "\n", text)
    text = re.sub(r"(?<=[a-z])-\n(?=[a-z])", "", text)
    return re.sub(r"\s+", " ", text).replace("’", "'").replace("`", "'").replace("‘", "'")


def digits(x):
    """A number as the scans may read it: l or I for 1, O for 0."""
    return int(x.translate(str.maketrans("lIO", "110")))


def volumes(year):
    """2001-2006 journal volumes: (path, first day number, last)."""
    found = []
    for path in journal_index("House", year):
        m = re.search(r"Days? (\d+)(?:\s*-\s*(\d+))?", os.path.basename(path))
        if m and not re.search(r"Days 01-60", path):
            found.append((path, int(m[1]), int(m[2] or m[1])))
    return found


def house_day(day):
    """Journal text of one House day, '' when it cannot be found."""
    if day in journals:
        return journals[day]
    y, m, d = day.split("-")
    if int(y) >= 2007:
        paths = [p for p in journal_index("House", int(y)) if "Day" in p and f"{m}-{d}-{y[2:]}" in p]
        journals[day] = tidy("\n".join(journal_text(p) or "" for p in paths))
        return journals[day]
    senate = {x[2]: int(x[3]) for path in journal_index("Senate", int(y))
              for x in [re.search(r"SJ_((\d\d-\d\d)-\d{4})_Day_(\d+)", path)] if x}
    near = [n for k, n in sorted(senate.items()) if k <= f"{m}-{d}"]
    guess = near[-1] if near else 1
    for path, lo, hi in sorted(volumes(int(y)), key=lambda v: max(v[1] - guess, guess - v[2], 0))[:2]:
        text = journal_text(path) or ""
        heads = [(x.start(), f"{digits(x[3])}-{MONTHS.index(x[1]) + 1:02}-{digits(x[2]):02}") for x in DATE_LINE.finditer(text)]
        pages = text.split("\f")
        # both chambers share day numbers; pages are headed "... JOURNAL - 47th DAY"
        mine = [i for i, p in enumerate(pages) if lo <= guess <= hi and re.search(rf"(?<!\d){guess}\s?(?:st|nd|rd|th)\s+DAY", p)]
        if mine and any(w == day for _, w in heads):
            journals[day] = tidy("\n".join(pages[max(mine[0] - 1, 0):mine[-1] + 1]))
            return journals[day]
        for i, (start, when) in enumerate(heads):
            if when == day:
                end = next((s for s, w in heads[i + 1:] if w != day), len(text))
                journals[day] = tidy(text[start:end])
                return journals[day]
    journals[day] = ""
    return ""


def journal_votes(day, kind, num):
    """Counted votes on a bill in the House Journal: (reading, ayes, noes, names no, names excused, names aye)."""
    text = house_day(day)
    call = re.escape(CALL[kind]) + r"\s*No\.\s*" + num + r"(?!\d)"
    found = []
    for m in re.finditer(call + r"(?P<mid>(?:(?!entitled).){0,80}?entitled:(?:(?!entitled:).){5,1500}?)passed (?P<r>Third|Final) "
                         r"Reading by a vote of\s*(?P<a>[\dlIO]+) ayes?(?: (?:to|and) (?P<n>[\dlIO]+) noe?s?)?(?P<tail>[^\"“]{0,900})", text):
        tail = m["tail"]
        no = re.search(r"with Representatives?\s((?:(?! voting no).)*?) voting no", tail)
        rest = tail[no.end():] if no else tail
        exc = re.match(r"[, ]*(?:and,?)?\s*(?:with )?Representatives?\s((?:(?! being excused).)*?) being excused", rest)
        found.append((m["r"], digits(m["a"]), digits(m["n"] or "0"), split_names(no[1]) if no else [],
                      split_names(exc[1]) if exc else [], []))
    for m in re.finditer(r"override the veto of " + call + r"(?:(?!override the veto).){0,900}?show of Ayes[^:,]*:\s*"
                         r"Ayes[:,]\s*(\d+):?(?P<a>.*?)\.?\s*(?:Noes[:,]\s*(\d+|[Nn]one):?(?P<n>.*?)\.?\s*)?Excused[:,]\s*(\d+|[Nn]one):?"
                         r"(?P<e>.{0,600})", text):
        count = number(m[5])
        found.append(("Override", int(m[1]), number(m[3]), split_names(m["n"]),
                      split_names(re.split(r"(?<=[a-z]{3})\. ", m["e"])[0])[:count], split_names(m["a"])))
    return found


# Rosters -----------------------------------------------------------------
TWO_WORD = ("Chun Oakland", "Ahu Isa", "De Costa")
rosters = {}


# misread in the scanned front sections
OCR = {"Jeny": "Jerry", "ScottY.": "Scott Y.", "Sanson": "Sonson", "MarkS .": "Mark S.", "HelT~ne": "Helene", "Helt~ne": "Helene",
       "Berkes": "Herkes", "Kaho 'ohalahala": "Kaho'ohalahala", "Tamayo-Gabbard, Tulsi": "Tamayo, Tulsi Gabbard",
       " ..": ".", "..": ".", "Ahu lsa": "Ahu Isa", "Emily ].": "Emily J."}


def person(name, district=None):
    """A roster entry from 'First Last' (2007 on, Senate) or 'Last, First' (the scanned journals)."""
    name = name.replace("`", "'").replace("’", "'").replace(":", "")
    for wrong, right in OCR.items():
        name = name.replace(wrong, right)
    name = re.sub(r"(?<=[a-z])(?=[A-Z]\.)", " ", name)
    name = re.sub(r",?\s+(?:Ph\.?\s?D\.?|M\.?\s?D\.?|Jr\.?|Sr\.?|II+|IV)(?=\W|$)\.?", "", name).strip(" ,")
    if "," in name:
        last, first = (x.strip() for x in name.split(",", 1))
    else:
        last = next((t for t in TWO_WORD if name.endswith(t)), name.split()[-1])
        first = name[:-len(last)]
    return dict(last=last, first=re.sub(r"\s+", " ", first.strip(" ,")), district=district)


def front_members(year):
    """House members in district order, from the front section of that year's journal."""
    path = next(p for p in journal_index("House", year) if "Front" in p and "SpSession" not in p)
    text = journal_text(path, columns=False)
    return [person(m[1], i + 1) for i, m in
            enumerate(re.finditer(r"^\s*(\S[^\n]*?)\s*\((?:D|R)\)", text, re.M))]


def roster(chamber, day):
    """Members on a date: the House from the journal's front section, the Senate from HI/code/senators.csv."""
    year = int(day[:4])
    if (chamber, year) not in rosters:
        if chamber == "H":
            rosters[chamber, year] = front_members(year)
        else:
            with open("HI/code/senators.csv", encoding="utf-8") as f:
                rosters[chamber, year] = [person(r["name"], int(r["district"]) if r["district"] else None)
                                          for r in csv.DictReader(f) if int(r["from"]) <= year <= int(r["to"])]
    return rosters[chamber, year]


def resolve(name, members):
    """Roster entry for a printed name ('Lee', 'B. Oshiro', 'Kim'); None when it fits no one or more than one."""
    initial, last = re.match(r"(?:([A-Z])[A-Za-z.]*\.\s*)?(.*)", name).groups()
    flat = lambda x: re.sub(r"[^a-z]", "", x.lower())
    hits = [p for p in members if flat(p["last"]) == flat(last)]
    if initial:
        hits = [p for p in hits if p["first"].startswith(initial)]
    return hits[0] if len(hits) == 1 else None


def full_name(p):
    return f"{p['last']}, {p['first']}".upper()


def entry(p, response):
    return {"name": full_name(p), "response": response, **({"district": p["district"]} if p["district"] else {})}


def member_list(vote, chamber, day):
    """Every member's response, or [] and the reason when the names do not add up to the printed counts."""
    members = roster(chamber, day)
    named = {}
    for response, key in (("Yea", "aye_names"), ("Nay", "no_names"), ("Excused", "excused_names")):
        for name in vote[key]:
            p = resolve(name, members)
            if p is None:
                return [], f"{name} not on the roster"
            if full_name(p) in named:
                return [], f"{name} named twice"
            named[full_name(p)] = entry(p, response)
    count = Counter(e["response"] for e in named.values())
    if count["Nay"] != vote["noes"] or count["Excused"] != vote["excused"]:
        return [], "names do not match the count of noes or excused"
    if vote["kind"] == "floor":
        if not vote["aye_names"]:
            named.update({full_name(p): entry(p, "Yea") for p in members if full_name(p) not in named})
        if len(named) != len(members):
            return [], "names do not cover the roster"
    if sum(e["response"] == "Yea" for e in named.values()) != vote["ayes"]:
        return [], "ayes do not match the count"
    return sorted(named.values(), key=lambda e: e["name"]), ""


# One bill ----------------------------------------------------------------
ready = {}


def write(folder, name, record):
    """Held until the whole run is built, so output is never half a set."""
    ready[f"{OUT}/{folder}/{name}.json"] = json.dumps(record, indent=2, ensure_ascii=False)


def flush(uuids):
    old = [f for folder in ("bill_metadata", "bill_history", "sponsors", "votes") for f in glob.glob(f"{OUT}/{folder}/*.json")
           if os.path.basename(f)[:-5].split("_")[0] in uuids]
    for file, text in ready.items():
        with open(file + ".tmp", "w", encoding="utf-8") as f:
            f.write(text)
    for file in ready:
        os.replace(file + ".tmp", file)
    for file in set(old) - set(ready):
        os.remove(file)


def load_record(kind, num, term, year):
    """The latest status record of the legislature, as (record, url). Bills carry over and the second year's page
    repeats the first; resolution numbers start again each year, so only the page of their own year counts."""
    bill = kind + num
    if term == 2007:
        first = page_text(f"/sessions/session2007/Status/{bill}.htm", f"{CACHE}/html/2007_{bill}.html") if int(num) < 2000 else None
        feed = page_text(f"/sessions/session2008/rss/{bill}.xml", f"{CACHE}/html/2008_{bill}.xml")
        if first is False or feed is False:
            return False, ""
        record = parse_page(first) if first else dict(title="", description="", introducers="", actions=[], generated="")
        url = f"{HOST}/sessions/session2007/Status/{bill}.htm"
        if feed:
            record["actions"] = parse_feed(feed)
            url = f"{HOST}/sessions/session2008/rss/{bill}.xml"
            if not first:
                record.update(introduced_2008(bill))
        return (record, url) if first or feed else (None, "")
    for year in (term + 1, term) if kind in ("HB", "SB") else (year,):
        path = f"/sessions/session{year}/Status/{bill}.asp"
        page = page_text(path, f"{CACHE}/html/{year}_{bill}.html")
        if page is False:
            return False, ""
        if page and "not found" not in page[:400]:
            return parse_page(page), HOST + path
    return None, ""


def final_status(kind, actions):
    texts = [t for _, _, t in actions]
    if any(re.search(r"\bAct \d+|Constitutional Amendment filed", t, re.I) for t in texts):
        return "Enacted: " + next(t for t in texts if re.search(r"\bAct \d+|Constitutional Amendment filed", t, re.I))
    vetoed = [t for t in texts if re.match(r"Vetoed|Returned from the Governor without", t)]
    if vetoed:
        return vetoed[0]
    if kind in ("HCR", "SCR"):
        done = {c for _, c, t in actions if re.search(r"^Adopted|Resolution Adopted", t)}
        if done == {"H", "S"}:
            return "Enacted: adopted by both chambers"
    return texts[-1]


def introduced_2008(bill):
    """Title and introducers of a measure introduced in 2008 (from the site's introduction lists), which the feeds leave out."""
    file = f"{CACHE}/index/2008_intro_{bill[:2]}.html"
    if not os.path.exists(file):
        get("/sessions/session2008/Lists.zip", f"{CACHE}/index/2008_Lists.zip")
        with zipfile.ZipFile(f"{CACHE}/index/2008_Lists.zip") as z, open(file, "wb") as f:
            f.write(z.read(f"Lists/Backup/intro_list{bill[:2]}_pf_all.htm"))
    with open(file, encoding="cp1252", errors="replace") as f:
        m = re.search(rf"<big>{bill}</u></big><br />(.*?)</td>\s*<td[^>]*>(.*?)</td></tr>\s*<tr><td[^>]*>(.*?)</td>", f.read(), re.S)
    return dict(title=clean(m[1]), description=clean(m[3]), introducers=clean(m[2])) if m else {}


def sponsors(introducers):
    names = re.sub(r"\((?:BR|by request)\)?|\bby request\b|\bBR\)", "", introducers, flags=re.I)
    return [{"sponsor_name": re.sub(r"^((?:[A-Z]\.\s?)+)\s*(.+)$", lambda m: f"{m[2]}, {m[1].strip().rstrip('.')}", n).upper(),
             "sponsor_type": "sponsor" if i == 0 else "cosponsor"} for i, n in enumerate(split_names(names))]


def bill_votes(kind, num, actions):
    """Recorded votes with counts, and notes on votes that could not be counted or named."""
    votes, notes, missing, tally_only = [], [], False, False
    for day, chamber, text in dict.fromkeys(actions):
        vote = parse_vote(chamber, text)
        if vote is None:
            continue
        if vote["kind"] == "floor" and chamber == "H" and (vote["ayes"] is None or "overrid" in text):
            reading = re.search(r"Passed (Third|Final) Reading|(overrid)", text, re.I)
            if not reading:
                # second readings and referrals pass by voice, with dissenters noted but no count; so do resolutions,
                # but there it is the final vote
                if re.match("Adopted", text):
                    notes.append(f"{day} House adoption: noes and excused named, no count printed")
                    missing = True
                continue
            want = "Override" if reading[2] else reading[1].title()
            counted = [v for v in journal_votes(day, kind, num) if v[0] == want]
            if len({v[1:3] for v in counted}) != 1:
                notes.append(f"{day} House {want}: no single count in the journal")
                missing = True
                continue
            _, ayes, noes, no_names, excused_names, aye_names = counted[0]
            # the scans misread letters, so names agree when each has a close partner
            same = lambda a, b: len(a) == len(b) and all(difflib.get_close_matches(x, b, 1, 0.6) for x in a)
            agree = noes == vote["noes"] and (not no_names or same(no_names, vote["no_names"])) and \
                (not excused_names or same(excused_names, vote["excused_names"]))
            vote.update(ayes=ayes, noes=noes, aye_names=aye_names)
            if not agree:
                notes.append(f"{day} House {want}: journal and status record differ")
                missing = True
                continue
        roll, why = member_list(vote, chamber, day)
        if not roll:
            notes.append(f"{day} {chamber} {vote['kind']}: {why}")
            tally_only |= vote["kind"] == "floor"
        votes.append(dict(chamber=chamber, date=day, description=text, yeas=vote["ayes"], nays=vote["noes"],
                          other=vote["excused"], roll_call=roll))
    return votes, notes, "none" if missing else "tally" if tally_only else "member"


def words(x):
    return {w[:5] for w in re.findall(r"[a-z]{4,}", (x or "").lower())} - {"relat", "bill", "state", "hawai"}


def same_bill(row, record):
    """Our title, or the words of our text where we have no title, against the official title."""
    ours = re.sub(r"\W", "", row["title"] or "").lower()
    official = re.sub(r"\W", "", record["title"]).lower()
    if ours and official and (ours in official or official in ours):
        return True
    need = words(record["title"] + " " + record["description"])
    return bool(need) and len(need & words(row["text_start"] + " " + (row["title"] or ""))) / len(need) >= 0.5


def main():
    with open(f"{OUT}/HI_bills_to_process.csv", encoding="utf-8") as f:
        rows = list(csv.DictReader(f))
    parsed = []
    for row in rows:
        m = re.match(r"([A-Z]+?)0*(\d+)$", row["bill_num"])
        parsed.append((row, {"H": "HB", "S": "SB"}.get(m[1], m[1]), m[2], int(row["term"][:4])))
    listed = Counter((k, n, t) for _, k, n, t in parsed)
    log = []
    for row, kind, num, term in sorted(parsed, key=lambda x: (-x[3], x[1], int(x[2]))):
        if term not in TERMS:
            continue
        uuid, bill = row["uuid"], kind + num
        record, url = load_record(kind, num, term, int(row["year"]))
        if not record:
            log.append(dict(uuid=uuid, found="" if record is False else "FALSE"))
            continue
        notes = []
        if listed[kind, num, term] > 1:
            notes.append("twin: " + next(r["uuid"] for r, k, n, t in parsed if (k, n, t) == (kind, num, term) and r["uuid"] != uuid))
        if not same_bill(row, record):
            log.append(dict(uuid=uuid, found="TRUE", same_bill="", page_title=record["title"], note="title not confirmed"))
            continue
        votes, vote_notes, covered = bill_votes(kind, num, record["actions"])
        notes += vote_notes
        status = final_status(kind, record["actions"])
        ids = dict(uuid=uuid, state="HI", session=f"{(term - 1959) // 2}th Legislature, {term}-{term + 1}".replace("21th", "21st")
                   .replace("22th", "22nd").replace("23th", "23rd"), state_bill_id=bill)
        names = sponsors(record["introducers"])
        write("bill_metadata", uuid, {**ids, "title": record["title"], "description": record["description"] or record["title"],
                                      "status": status, "state_url": url, "votes_covered": covered})
        chamber = {"H": "House: ", "S": "Senate: "}
        write("bill_history", uuid, {**ids, "history": [dict(date=d, action=chamber.get(c, "") + t) for d, c, t in record["actions"]]})
        write("sponsors", uuid, {**ids, "sponsors": names})
        for i, vote in enumerate(votes, 1):
            write("votes", f"{uuid}_{vote['date'].replace('-', '')}_{i}", {**ids, **vote})
        log.append(dict(uuid=uuid, found="TRUE", same_bill="TRUE", page_title=record["title"], status=status, sponsors=len(names),
                        actions=len(record["actions"]), votes=len(votes), member_votes=sum(bool(v["roll_call"]) for v in votes),
                        note="; ".join(notes)))
    path = f"{OUT}/HI_scrape_log.csv"
    done = {r["uuid"] for r in log}
    flush(done)
    if os.path.exists(path):
        with open(path, encoding="utf-8") as f:
            log += [r for r in csv.DictReader(f) if r["uuid"] not in done]
    order = {r["uuid"]: i for i, r in enumerate(rows)}
    with open(path, "w", newline="", encoding="utf-8") as f:
        out = csv.DictWriter(f, ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"])
        out.writeheader()
        out.writerows(sorted(log, key=lambda r: order[r["uuid"]]))
    print(f"{len(log)} bills in the log; {sum(int(r.get('votes') or 0) for r in log)} votes, "
          f"{sum(int(r.get('member_votes') or 0) for r in log)} with members")


if __name__ == "__main__":
    main()
