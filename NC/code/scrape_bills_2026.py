##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape NC bills (metadata, history, sponsors, votes), 1995-2010
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Bill pages and 2001+ roll calls come from ncleg.gov. The 1995-2000 roll calls are scanned vote sheets that the
# Legislative Library posts as PDFs (about 370 MB each); the pages for our bills are read with tesseract (local OCR) and the PDF
# is then deleted. Pages and OCR text are cached in NC/intermediate, so a rerun only fetches what is missing.
# Needs tesseract and poppler. Usage (from the repo root): python3 NC/code/scrape_bills_2026.py

import csv
import functools
import html
import io
import itertools
import json
import multiprocessing
import os
import re
import ssl
import subprocess
import time
import urllib.parse
import urllib.request
from collections import Counter, defaultdict
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime, timedelta

import certifi
import numpy as np
import pypdf
from PIL import Image, ImageDraw, ImageFilter, ImageFont

OUT = "NC/output_2026"
CACHE = "NC/intermediate"
SITE = "https://www.ncleg.gov"
LIBRARY = "https://sites.ncleg.gov/library/roll-call-votes-by-bill-number-1995-1999/"
SSL = ssl.create_default_context(cafile=certifi.where())
last_request = {}
READERS = 3  # pages read at a time
os.environ["OMP_THREAD_LIMIT"] = "1"
os.environ["VECLIB_MAXIMUM_THREADS"] = "1"


# Downloads ---------------------------------------------------------------
def fetch(url, name):
    """Cached download. The site sometimes answers live pages with a bare IIS 404, so every failure is retried, then raised."""
    path = os.path.join(CACHE, name)
    if os.path.exists(path):
        return path
    os.makedirs(os.path.dirname(path), exist_ok=True)
    host = urllib.parse.urlparse(url).netloc
    for attempt in range(8):
        # robots.txt asks for two seconds between requests
        time.sleep(max(0, last_request.get(host, 0) + 2 - time.time()))
        try:
            req = urllib.request.Request(url, headers={"User-Agent": "Mozilla/5.0"})
            with urllib.request.urlopen(req, timeout=300, context=SSL) as resp, open(path + ".tmp", "wb") as f:
                while chunk := resp.read(1 << 20):
                    f.write(chunk)
            last_request[host] = time.time()
            os.replace(path + ".tmp", path)
            return path
        except Exception as e:
            last_request[host] = time.time()
            print("  retry", url, e, flush=True)
            time.sleep(10 * (attempt + 1))
    raise RuntimeError("no answer from " + url)


# Scanned vote sheets, 1995-2000 ------------------------------------------
def library_files():
    """PDF number -> (session, chamber, first bill, last bill) for the regular sessions."""
    with open(fetch(LIBRARY, "library_index.html"), encoding="utf-8") as f:
        page = f.read()
    session, files = None, {}
    for m in re.finditer(r"(\d{4})-\d{4} Session|ViewDocSiteFile/(\d+)\"[^>]*>(.*?)</a>", page[page.index("<main"):], re.S):
        if m.group(1):
            session = m.group(1)
            continue
        span = re.match(r"([HS])(\d+)-[HS](\d+)$", re.sub(r"<[^>]+>|\s", "", m.group(3)))
        if span:
            files[m.group(2)] = (session, span.group(1), int(span.group(2)), int(span.group(3)))
    return files


SENATE_SHEET = re.compile(r"RECORDED VOTE|NOT CAST|SEQ\. ?\d+/")


def ocr_page(pdf, page, folder):
    """Text of one page. Senate sheets also keep their image, because a seal is printed over the names."""
    path, picture = os.path.join(folder, f"p{page:04d}.txt"), os.path.join(folder, f"p{page:04d}.png")
    image = None
    if not os.path.exists(path):
        image = page_image(pdf, page)
        text = subprocess.run(["tesseract", "-", "-", "--psm", "6"], input=image, capture_output=True, check=True,
                              env={**os.environ, "OMP_THREAD_LIMIT": "1"}).stdout
        with open(path, "wb") as f:
            f.write(text)
    with open(path, encoding="utf-8") as f:
        senate = SENATE_SHEET.search(f.read())
    if senate and not os.path.exists(picture) and not os.path.exists(path[:-3] + "json"):
        Image.open(io.BytesIO(image or page_image(pdf, page))).convert("L").quantize(8).save(picture, optimize=True)


def read_picture(job):
    """Saves what the matching step reads off one Senate sheet, then deletes the picture."""
    picture, session = job
    try:
        with open(picture[:-3] + "txt", encoding="utf-8") as f:
            text = f.read()
        found = read_senate(picture, session, printed_counts(text), printed_names(text, session))
    except (ValueError, IndexError):
        found = None
    with open(picture[:-3] + "json", "w") as f:
        json.dump(found or {}, f, default=int)
    os.remove(picture)


def read_pictures(number, session):
    folder = f"{CACHE}/ocr/{number}"
    jobs = [(f"{folder}/{n}", session) for n in sorted(os.listdir(folder)) if n.endswith(".png")]
    if jobs:
        with multiprocessing.get_context("fork").Pool(READERS) as pool:
            pool.map(read_picture, jobs)


def page_image(pdf, page):
    return subprocess.run(["pdftoppm", "-r", "200", "-gray", "-f", str(page), "-l", str(page), pdf], capture_output=True, check=True).stdout


def read_sheets(number, session, wanted):
    """OCR the pages filed under the wanted bill numbers, using the PDF's bookmarks (H40_H79) to skip the rest."""
    folder = f"{CACHE}/ocr/{number}"
    done = f"{folder}/done.json"
    if os.path.exists(done):
        with open(done) as f:
            if set(wanted) <= set(json.load(f)["bills"]):
                read_pictures(number, session)
                return
    os.makedirs(folder, exist_ok=True)
    listing = f"{folder}/bookmarks.json"
    source = (f"https://webservices.ncleg.gov/ViewDocSiteFile/{number}", f"pdf/{number}.pdf")
    if not os.path.exists(listing):
        reader = pypdf.PdfReader(fetch(*source))
        found = [(item.title, reader.get_destination_page_number(item)) for item in reader.outline if hasattr(item, "title")]
        with open(listing, "w") as f:
            json.dump({"pages": len(reader.pages), "bookmarks": [(t, None if n is None else n + 1) for t, n in found]}, f)
    with open(listing) as f:
        contents = json.load(f)
    total, marks = contents["pages"], []
    for title, start in contents["bookmarks"]:
        m = re.match(r"[HS]\D*(\d+)\D+(\d+)", title)
        if m:
            # a bookmark without a target starts, at the earliest, where the one before it does
            marks.append((int(m.group(1)), int(m.group(2)), start or (marks[-1][2] if marks else 1)))
    pages = set()
    for i, (low, high, start) in enumerate(marks):
        end = marks[i + 1][2] if i + 1 < len(marks) else total
        if any(low <= w <= high for w in wanted):
            pages.update(range(max(1, start - 1), min(total, end + 1) + 1))
    if not marks or any(not any(low <= w <= high for low, high, _ in marks) for w in wanted):
        pages = set(range(1, total + 1))
    # text read elsewhere with the same settings is used as it is
    unread = [p for p in sorted(pages) if not os.path.exists(f"{folder}/p{p:04d}.txt")]
    if unread:
        pdf = fetch(*source)
        with ThreadPoolExecutor(READERS) as pool:
            list(pool.map(lambda p: ocr_page(pdf, p, folder), unread))
    read_pictures(number, session)
    with open(done, "w") as f:
        json.dump({"bills": sorted(wanted), "pages": total, "read": len(pages), "marks": marks}, f)
    if os.path.exists(f"{CACHE}/{source[1]}"):
        os.remove(f"{CACHE}/{source[1]}")
    print("  read", number, len(pages), "of", total, "pages", flush=True)


# Input -------------------------------------------------------------------
with open(f"{OUT}/NC_bills_to_process.csv", newline="") as f:
    bills = list(csv.DictReader(f))
for b in bills:
    # bills and resolutions of a chamber share one number series, so HR 12 is H12 on the site
    b["session"] = b["term"][:4]
    b["chamber"] = b["bill_num"][0]
    b["number"] = int(re.search(r"\d+", b["bill_num"]).group())


# Bill pages --------------------------------------------------------------
def clean(text):
    return re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", text or "")).replace("\xa0", " ")).strip()


# Senators told apart by county on the bill pages
COUNTY = {"Martin of Guilford": "MARTIN, W", "Martin of Pitt": "MARTIN, R", "Shaw of Guilford": "SHAW, R", "Shaw of Cumberland": "SHAW, L",
          "Berger of Rockingham": "BERGER, P", "Berger of Franklin": "BERGER, D"}


def sponsor_name(name):
    if name in COUNTY:
        return COUNTY[name]
    m = re.match(r"((?:[A-Z]\. ?)+)(.+)", name)
    return f"{m.group(2)}, {m.group(1)[0]}" if m else name


def parse_bill(page):
    title = re.search(r'<div class="row">\s*<div class="col-12">\s*<a href="[^"]*">(.*?)</a>', page, re.S) or \
        re.search(r'<div class="row">\s*<div class="col-12">(.*?)</div>', page, re.S)
    cell = lambda label: re.search(label + r':</div>\s*<div[^>]*>(.*?)(?=<div class="col-4 col-sm-3 col-xl-2)', page, re.S)
    sponsors = []
    text = cell("Sponsors")
    if text:
        # primary sponsors end with (Primary); the rest follow
        for part in re.split(r";|(?<=\(Primary\))", clean(text.group(1))):
            name = part.replace("(Primary)", "").strip(" ;")
            if name:
                sponsors.append({"sponsor_name": sponsor_name(name), "sponsor_type": "sponsor" if "(Primary)" in part else "cosponsor"})
        primary = [i for i, p in enumerate(re.split(r";|(?<=\(Primary\))", clean(text.group(1)))) if "(Primary)" in p]
        for i in range(max(primary, default=-1)):
            sponsors[i]["sponsor_type"] = "sponsor"
        for s in sponsors:
            if re.search(r"Committee|Redistricting|Rules,|Appropriations|Judiciary|Finance", s["sponsor_name"]):
                s["sponsor_type"] = "committee"
    actions = []
    block = r'Date:</div>\s*<div[^>]*>([^<]*)</div>\s*<div[^>]*>Chamber:</div>\s*<div[^>]*>(.*?)</div>\s*<div[^>]*>Action:</div>\s*<div[^>]*>(.*?)</div>'
    for day, chamber, action in re.findall(block, page, re.S):
        actions.append({"date": datetime.strptime(clean(day), "%m/%d/%Y").date(), "chamber": clean(chamber), "text": clean(action)})
    keywords = cell("Keywords") or re.search(r"Keywords:</div>\s*<div[^>]*>(.*?)</div>", page, re.S)
    last = re.search(r"Last Action:</div>\s*<div[^>]*>(.*?)</div>", page, re.S)
    session = re.search(r"\d{4}-\d{4} Session", page)
    return {"title": clean(title.group(1)) if title else "", "sponsors": sponsors, "actions": actions[::-1],
            "description": clean(keywords.group(1)) if keywords else "", "last": clean(last.group(1)) if last else "",
            "session": session.group() if session else None,
            "heading": clean(re.search(r'h2 text-center order-sm-2">(.*?)</div>', page, re.S).group(1))}


def bill_status(bill):
    texts = [a["text"] for a in bill["actions"]]
    last = re.sub(r" on \d+/\d+/\d{4}$", "", bill["last"])
    law = any(re.match(r"RATIFIED (CH|RES)|(CH|RES)\.? ?(SL|RES)|Ch\. ", t, re.I) for t in texts)
    if any(re.search(r"\bveto", t, re.I) for t in texts) and not law:
        return "Vetoed - " + last
    if law or ("Resolution" in bill["heading"] and "Joint" not in bill["heading"] and any(re.match(r"ADOPTED", t, re.I) for t in texts)):
        return "Enacted - " + last
    return last


# 2001+ roll-call pages ---------------------------------------------------
def page_votes(page, session, name):
    """Every roll call listed on the bill page, from its transcript."""
    votes = []
    for path in dict.fromkeys(re.findall(r'href="(/Legislation/Votes/RollCallVoteTranscript/\d+/[HS]/\d+)"', page)):
        chamber, number = path.split("/")[-2:]
        with open(fetch(SITE + path, f"votes/{session}_{chamber}{number}.html"), encoding="utf-8") as f:
            text = re.sub(r"(?is)<(script|style|head|nav|footer)\b.*?</\1>", "", f.read())
        text = re.sub(r"\n\s*", "\n", html.unescape(re.sub(r"<[^>]+>", "\n", text)).replace("\xa0", " "))
        flat = re.sub(r"\s+", " ", text)
        if not re.search(rf"\b{name[0]}[A-Z]* ?{name[1:]} ?:", flat):
            raise RuntimeError(f"roll call {path} is for another bill")
        count = {k: int(re.search(rf"{k}: ?(\d+)", flat).group(1)) for k in ("Ayes", "Noes", "Not Voting", "Excused Absence", "Excused Vote")}
        lists = []
        for label, response in (("Ayes", "Yea"), ("Noes", "Nay"), ("Not Voting", "NV"), ("Excused Absence", "Excused"), ("Excused Vote", "Excused")):
            for names in re.findall(rf"{label} \([A-Z][a-z]+\)\n([^\n]+(?:\n(?![A-Z][A-Za-z ]+ \(|North Carolina)[^\n]+)*)", text):
                lists += [(n.replace("(Speaker)", "").strip().rstrip("."), response) for n in re.sub(r"\s+", " ", names).split(";") if n.strip() not in ("", "None")]
        when = re.search(r"Time: ?(\d+/\d+/\d{4})", flat).group(1)
        question = re.search(r"Vote: ?(.*?) ?Roll Call #", flat).group(1).replace("\\", " ")
        votes.append({"chamber": chamber, "date": datetime.strptime(when, "%m/%d/%Y").date(), "description": f"{question} (RCS {number})",
                      "yeas": count["Ayes"], "nays": count["Noes"], "other": count["Not Voting"] + count["Excused Absence"] + count["Excused Vote"],
                      "roll_call": lists, "source": "page"})
    return votes


# Reading the vote sheets -------------------------------------------------
SPEAKERS = {"1995": "BRUBAKER", "1997": "BRUBAKER", "1999": "BLACK"}
SECTIONS = [("Yea", r"AYES"), ("Nay", r"NOES"), ("Excused", r"EXCUSED ABSENCE"), ("Excused", r"EXCUSED VOTE"), ("NV", r"NOT VOTING")]
DIGITS = str.maketrans("OoQDlILi|SB", "00001111158")
# numbers of the House's motions, from the clerks' notes beside them; the Senate numbers its own
MOTIONS = {"2": "To table", "3": "Previous question", "4": "To postpone indefinitely", "5": "To reconsider", "6": "To postpone", "7": "To refer", "11": "To concur", "12": "Other motion"}
SENATE_MOTIONS = {"1": "To table", "2": "For previous question", "4": "To postpone", "5": "To refer", "6": "To reconsider", "7": "To adopt", "8": "To concur"}
NAME = re.compile(r"[A-Za-z][A-Za-z'’-]+(?: ?[,.] ?[A-Z][.,]?(?![A-Za-z]))?")


def to_int(text):
    digits = re.sub(r"\D", "", text.translate(DIGITS))
    return int(digits) if digits else None


def squash(name):
    return re.sub(r"[^A-Z]", "", name.upper())


def distance(a, b):
    row = list(range(len(b) + 1))
    for i, x in enumerate(a, 1):
        row, prev = [i], row
        for j, y in enumerate(b, 1):
            row.append(min(prev[j] + 1, row[-1] + 1, prev[j - 1] + (x != y)))
    return row[-1]


def clock(head):
    m = re.search(r"\b(\d{1,2}[:;.]\d\d)\W{0,2}([AP])M", head)
    return "".join(m.groups()) if m else None


def parse_sheet(text):
    """One sheet: header fields, and for each section the printed count and the names as read."""
    lines = [x.strip() for x in text.split("\n") if x.strip()]
    marks = []
    for i, line in enumerate(lines):
        for response, label in SECTIONS:
            m = re.search(rf"(?i:{label})\s*[-—–=~.:_]+\s*(?:([\dOoQDlILi|SB]{{1,4}})(?![A-Za-z\d]))?", line)
            # a clerk's note such as "Ayes - 88" can repeat a label
            if m and label not in [k[2] for k in marks]:
                marks.append((i, response, label, to_int(m.group(1) or "")))
                break
    labels = [m[2] for m in marks]
    if "AYES" not in labels or "NOES" not in labels:
        return None
    sections = []
    for n, (i, response, label, count) in enumerate(marks):
        end = marks[n + 1][0] if n + 1 < len(marks) else min(len(lines), i + 32)
        names = [x for line in lines[i + 1:end] for x in NAME.findall(line)]
        sections.append({"label": label, "response": response, "count": count, "names": names})
        # writing after the count of ayes or noes is the clerk's late change, which the printed names do not show
        after = re.search(rf"(?i:{label})\W*[\dOoQDlILi|SB]{{1,4}}(.*)", lines[i])
        if label in ("AYES", "NOES") and after and re.search(r"\d|[A-Za-z]{2}", after.group(1)):
            sections[-1]["pen"] = True
    head = " \n ".join(lines[:marks[0][0]])
    foot = " \n ".join(lines[-4:])
    ids = [(m.group(1), to_int(m.group(2))) for part in (foot, head) for m in
           re.finditer(r"\b([HS])[BRJI]{0,2} ?([\dOSlI|B]{1,4})(?=$|[\s,.;:-]|HCS|SCS|CCS|PCS)", part) if to_int(m.group(2))]
    # OCR prints some of the S of Senate bills as $ or s
    ids = ids or [("S", int(n)) for n in re.findall(r"(?:\$|\bs)(\d{1,4})(?= ?(?:[HS]?CS|$|\n))", foot + " \n " + head, re.I | re.M)]
    date = re.search(r"\b(\d{1,2}) ?/ ?(\d{1,2}) ?/ ?(9\d|0\d)\b", head)
    day = re.search(r"DAY\s+(\d{1,3})\b", head)
    sequence = re.search(r"(?<!ND )(?<!ND)(?<!ION )#\s*(\d{1,4})\b", head) or re.search(r"\b(\d{2,4})\s+HOUSE\b", head)
    # the seal covers the first letters of some lines
    reading = re.search(r"(?:\b|D)ING[^\dA-Z\n]{0,4}([123])\b", head)
    amendment = re.search(r"\b(?:AME|ME|E)?ND\s*#\s*(\d+)", head)
    motion = re.search(r"(?i:MOTION)\s*#\s*(\d+)", head)
    when = None
    if date:
        m, d, y = map(int, date.groups())
        try:
            when = datetime(2000 + y if y < 50 else 1900 + y, m, d).date()
        except ValueError:
            pass
    what = []
    if reading:
        what.append({"1": "First", "2": "Second", "3": "Third"}[reading.group(1)] + " reading")
    if amendment or re.search(r"\b(?:AME|ME|E)?ND\s*#", head):
        what.append(f"Amendment {amendment.group(1)}" if amendment else "Amendment")
    if re.search(r"(?i)ERE\w{1,2}CE REPORT", head):
        what.append("Conference report")
    if motion:
        what.append("Not to concur" if motion.group(1) == "11" and re.search(r"\bNOT C[O0U]", head, re.I) else MOTIONS.get(motion.group(1), "Other motion"))
    return {"ids": ids, "date": when, "day": int(day.group(1)) if day else None, "sequence": int(sequence.group(1)) if sequence else None,
            "chamber": "H", "time": clock(head),
            "description": ", ".join(what), "sections": sections, "head": head, "together": "ROLL" in foot}


ANY = -1  # a count that OCR misread


def match_names(names, count, roster, taken):
    """Names read in one section to members. Noise words are dropped only when what is left equals the printed count."""
    by_key = {squash(r): r for r in roster}
    hits, rest = [], []
    for name in names if count is not None else ():
        key = squash(name)
        if key in by_key:
            hits.append(by_key[key])
        elif len(key) > 2:
            rest.append(key)
    for key in rest:
        scores = sorted((distance(key, squash(r)), r) for r in roster if r not in taken and r not in hits)
        if scores and scores[0][0] <= (2 if len(key) > 5 else 1) and (len(scores) == 1 or scores[1][0] > scores[0][0]):
            hits.append(scores[0][1])
    return hits if count in (len(hits), ANY) and len(set(hits)) == len(hits) and not set(hits) & taken else None


# Senate sheets -----------------------------------------------------------
# A seal is printed over the middle columns, so names are not read but tested: each slot of the printed grid is compared with every
# senator's name set in the sheet's typeface. Lists are alphabetical and every senator is in exactly one of them, which leaves one
# best arrangement for the printed counts; a sheet is used only when that arrangement beats every alternative clearly.
SENATORS = {
    "1995": "ALBERTSON,ALLRAN,BALLANCE,BALLANTINE,BASNIGHT,BLACKMON,BLUST,CARPENTER,CARRINGTON,CLARK,COCHRANE,CONDER,COOPER,DANNELLY,DAVIS,"
            "EAST,EDWARDS,FORRESTER,FOXX,GULLEY,HARTSELL,HOBBS,HORTON,HOYLE,JORDAN,KERR,KINCAID,LEDBETTER,LITTLE,LUCAS,MARTIN R.,"
            "MARTIN W.,MCDANIEL,MCKOY,ODOM,PAGE,PARNELL,PERDUE,PLEXICO,PLYLER,RAND,SAWYER,SHAW,SHERRON,SIMPSON,SMITH,SOLES,SPEED,WARREN,"
            "WEBSTER,WINNER",
    "1997": "ALBERTSON,ALLRAN,BALLANCE,BALLANTINE,BASNIGHT,BLUST,CARPENTER,CARRINGTON,CLARK,COCHRANE,CONDER,COOPER,DALTON,DANNELLY,"
            "EAST,FORRESTER,FOXX,GARWOOD,GULLEY,HARTSELL,HORTON,HOYLE,JENKINS,JORDAN,KERR,KINCAID,KINNAIRD,LEDBETTER,LEE,LUCAS,"
            "MARTIN R.,MARTIN W.,MCDANIEL,MILLER,MOORE,ODOM,PAGE,PERDUE,PHILLIPS,PLYLER,PURCELL,RAND,REEVES,RUCHO,SHAW L.,SHAW R.,"
            "SOLES,WARREN,WEBSTER,WEINSTEIN,WELLONS,WINNER",
    "1999": "ALBERTSON,ALLRAN,BALLANCE,BALLANTINE,BASNIGHT,CARPENTER,CARRINGTON,CARTER,CLODFELTER,COCHRANE,COOPER,DALTON,DANNELLY,"
            "EAST,FORRESTER,FOXX,GARROU,GARWOOD,GULLEY,HAGAN,HARRIS,HARTSELL,HORTON,HOYLE,JORDAN,KERR,KINNAIRD,LEE,LUCAS,MARTIN R,"
            "MARTIN W,METCALF,MILLER,MOORE,ODOM,PERDUE,PHILLIPS,PLYLER,PURCELL,RAND,REEVES,ROBINSON,RUCHO,SHAW L,SHAW R,SOLES,"
            "WARREN,WEBSTER,WEINSTEIN,WELLONS",
}
SERVING = (49, 50)  # a seat can be vacant
PITCH, LINE, WIDTH, HEIGHT = 20.0, 33.3, 14, 30
FONT = ImageFont.truetype("/System/Library/Fonts/Courier.ttc", 33)


def set_name(name):
    image = Image.new("L", (int(PITCH * WIDTH), HEIGHT), 0)
    draw = ImageDraw.Draw(image)
    for i, letter in enumerate(name):
        draw.text((i * PITCH, -1), letter, fill=255, font=FONT)
    return np.asarray(image.filter(ImageFilter.GaussianBlur(1)), dtype=float) / 255


def left_words(image, scales=(2, 3), width=350):
    """Words of the label and count columns, which the seal does not reach, as (x, right edge, y, text)."""
    words = []
    for scale in scales:
        strip = image.crop((0, 780, width, 1950))
        buffer = io.BytesIO()
        strip.resize((int(width * scale), int(1170 * scale)), Image.LANCZOS).save(buffer, "PNG")
        out = subprocess.run(["tesseract", "-", "-", "--psm", "6", "tsv"], input=buffer.getvalue(), capture_output=True, check=True).stdout.decode()
        for line in out.split("\n")[1:]:
            c = line.split("\t")
            if len(c) == 12 and c[11].strip():
                x, y, w = (int(v) / scale for v in c[6:9])
                words.append((x, x + w, y + 780, c[11].strip()))
    return words


@functools.lru_cache(None)
def name_matrix(names):
    return np.array([set_name(n).ravel() for n in names])


def match_at(dark, x, y, names, rx, ry, step=2):
    """Best score of every name near a position, and the shift of the best name."""
    matrix = name_matrix(names)
    ink, width = matrix.sum(axis=1), matrix.shape[1] // HEIGHT
    boxes, shifts = [], []
    for dy in range(-ry, ry + 1, step):
        for dx in range(-rx, rx + 1, step):
            top, left = int(round(y + dy)), int(round(x + dx))
            if top >= 0 and left >= 0:
                box = dark[top:top + HEIGHT, left:left + width]
                if box.shape == (HEIGHT, width):
                    boxes.append(box.ravel())
                    shifts.append((dx, dy))
    if not boxes:
        return np.full(len(names), -1e9), (0, 0)
    scores = np.array(boxes) @ matrix.T - 0.45 * ink
    return scores.max(axis=0), shifts[int(scores.max(axis=1).argmax())]


def measure_grid(dark, x, top, unit, names, wide=None):
    """Where the names sit: x of the first column, distance to the next one and its drop, from the first and last columns, which
    the seal does not reach."""
    first, last, wide = [], [], wide or unit
    for row in range(6):
        scores, shift = match_at(dark, x, top + row * LINE * unit, names, 24, 10)
        if scores.max() > 60:
            first.append(shift)
    if not first:
        return x, top, 17 * PITCH * wide, 0.0
    dx, dy = np.median(first, axis=0)
    for row in range(6):
        scores, shift = match_at(dark, x + dx + 51 * PITCH * wide, top + dy + row * LINE * unit, names, 24, 16)
        if scores.max() > 60:
            last.append(shift)
    cx, cy = np.median(last, axis=0) if last else (0, 0)
    return x + dx, top + dy, 17 * PITCH * wide + cx / 3, cy / 3


def slot_scores(dark, grid, y, count, names, memo):
    """Score of every name in every slot of a list whose first line is at y. Lists run down four columns."""
    x, step, across, drop = grid
    full, extra = divmod(count, 4)
    scores = []
    for col, row in [(col, row) for col in range(4) for row in range(full + (col < extra))]:
        key = (round(y), col, row)
        if key not in memo:
            memo[key] = match_at(dark, x + col * across, y + row * step + col * drop, names, 6, 8)[0]
        scores.append(memo[key])
    return np.array(scores).reshape(count, len(names))


NUMBERS = tuple(f"{n:>2}" for n in range(51))


@functools.lru_cache(None)
def number_matrix():
    return np.array([set_name(n)[:, :int(PITCH * 2)].ravel() for n in NUMBERS])


def count_scores(dark, x, y):
    """Correlation (x 100) of every count 0-50, right-aligned just left of the names, with what is printed there."""
    matrix = number_matrix()
    matrix = matrix - matrix.mean(axis=1, keepdims=True)
    size = np.linalg.norm(matrix, axis=1)
    boxes = []
    for dy in range(-8, 9):
        for dx in range(-7, 8):
            top, left = int(round(y + dy)), int(round(x - 4 * PITCH + dx))
            box = dark[max(top, 0):top + HEIGHT, left:left + int(PITCH * 2)]
            if box.shape == (HEIGHT, int(PITCH * 2)):
                boxes.append(box.ravel() - box.mean())
    if not boxes:
        return np.zeros(len(NUMBERS))
    boxes = np.array(boxes)
    return ((boxes @ matrix.T) / size / (np.linalg.norm(boxes, axis=1, keepdims=True) + 2)).max(axis=0) * 100


def rows_of(count):
    return max(1, -(-count // 4))


def clear_picks(scores, names):
    """Index of the name in each slot, None where no name stands out; None for the whole list when clear names are out of order."""
    picks, last = [], -1
    for row in scores:
        j = int(row.argmax())
        rivals = max(s for k, s in enumerate(row) if k != j and names[k].split()[0] != names[j].split()[0])
        clear = row[j] >= 30 and row[j] - rivals >= 8
        if clear and j <= last and not (last >= 0 and names[j].split()[0] == names[last].split()[0]):
            return None
        last = max(j, last) if clear else last
        picks.append(j if clear else None)
    return picks


def settle(lists, names):
    """Fill the few unclear slots: the name must fall between its clear neighbours, be in no other list and beat every other such name."""
    lists = [(scores, list(picks)) for scores, picks in lists]
    # MARTIN R. and MARTIN W. differ by one letter, so they are told apart together, by the better of the two arrangements
    for family in {n.split()[0] for n in names if sum(n.split()[0] == m.split()[0] for m in names) > 1}:
        members = [k for k, n in enumerate(names) if n.split()[0] == family]
        spots = [(a, i) for a, (_, picks) in enumerate(lists) for i, j in enumerate(picks) if j in members]
        if len(spots) > len(members):
            return None
        ways = sorted(((sum(lists[a][0][i][k] for (a, i), k in zip(spots, way)), way) for way in itertools.permutations(members, len(spots))
                       if all(spots[x][0] != spots[y][0] or way[x] < way[y] for x in range(len(way)) for y in range(x + 1, len(way)))), reverse=True)
        if spots and len(ways) > 1 and ways[0][0] - ways[1][0] < 3:
            return None
        for (a, i), k in zip(spots, ways[0][1] if spots else ()):
            lists[a][1][i] = k
    used = {j for _, picks in lists for j in picks if j is not None}
    if len(used) < sum(j is not None for _, picks in lists for j in picks) or sum(j is None for _, picks in lists for j in picks) > 4:
        return None
    out = []
    for scores, picks in lists:
        picks = list(picks)
        for i, j in enumerate(picks):
            if j is not None:
                continue
            low = max((k for k in picks[:i] if k is not None), default=-1)
            high = min((k for k in picks[i + 1:] if k is not None), default=len(names))
            left = sorted(((scores[i][k], k) for k in range(low + 1, high) if k not in used), reverse=True)
            if not left or left[0][0] < -30 or (len(left) > 1 and left[0][0] - left[1][0] < 8):
                return None
            picks[i] = left[0][1]
            used.add(picks[i])
        if any(x >= y for x, y in zip(picks, picks[1:])):
            return None
        out.append([names[j] for j in picks])
    return out


def printed_names(text, session):
    """Senators whose names OCR read without error, with the list (0-4) they are printed in."""
    start = re.search(r"^[\W_]*AYE\b", text, re.M)
    found, place, seen = defaultdict(set), 0, set()
    for line in text[start.start():].split("\n") if start else ():
        for i, label in enumerate((r"AYE\b", r"N[Oo0e]\b", r"EXCUSED\b", r"NOT\s+CAST\b", r"ABSENT\b", r"PAIRS\b")):
            if i >= place and re.match(rf"[\W_]*{label}", line):
                place = i
                seen.add(i)
        for name in SENATORS[session].split(",") if place < 5 else ():
            if re.search(rf"\b{name.replace(' ', r'.{0,3}').rstrip('.')}\b", line):
                found[name].add(place)
    # a list whose following label was not read may run on into the next list
    return {name: list(places)[0] for name, places in found.items() if len(places) == 1 and (list(places)[0] == 4 or list(places)[0] + 1 in seen)}


def arrange(lists):
    """Best way to put every senator in one list and slot, lists being alphabetical: (total score, smallest loss from moving any one
    senator to another list, arrangement). `lists` holds the scores of each slot (rows) for each name (columns)."""
    size = tuple(len(x) + 1 for x in lists)
    people = lists[0].shape[1]
    lanes = [i for i, x in enumerate(lists) if len(x)]
    gain = {}
    for i in lanes:
        shape = [1] * len(size)
        shape[i] = size[i] - 1
        gain[i] = [lists[i][:, k].reshape(shape) for k in range(people)]
    cut = lambda i, ahead: tuple(slice(1, None) if j == i and ahead else slice(None, -1) if j == i else slice(None) for j in range(len(size)))
    ahead = [np.full(size, -1e9) for _ in range(people + 1)]
    back = [np.full(size, -1e9) for _ in range(people + 1)]
    ahead[0][(0,) * len(size)] = 0
    back[people][tuple(n - 1 for n in size)] = 0
    for k in range(people):
        ahead[k + 1] = ahead[k].copy()
        for i in lanes:
            ahead[k + 1][cut(i, True)] = np.maximum(ahead[k + 1][cut(i, True)], ahead[k][cut(i, False)] + gain[i][k])
    for k in range(people - 1, -1, -1):
        back[k] = back[k + 1].copy()
        for i in lanes:
            back[k][cut(i, False)] = np.maximum(back[k][cut(i, False)], back[k + 1][cut(i, True)] + gain[i][k])
    margin, out = 1e9, [[] for _ in lists]
    for k in range(people):
        ways = [(float((ahead[k] + back[k + 1]).max()), None)] + \
            [(float((ahead[k][cut(i, False)] + gain[i][k] + back[k + 1][cut(i, True)]).max()), i) for i in lanes]
        ways.sort(key=lambda w: -w[0])
        margin = min(margin, ways[0][0] - ways[1][0])
        if ways[0][1] is not None:
            out[ways[0][1]].append(k)
    return ways[0][0], margin, out


def read_list(dark, x, y, count, names):
    scores = slot_scores(dark, (x, LINE, 17 * PITCH, 0.0), y, count, names, {})
    picks = clear_picks(scores, names)
    found = settle([(scores, picks)], names) if picks is not None else None
    return found[0] if found else None


LABEL_WIDTHS = {"EXCUSED": 136.5, "ABSENT": 119, "AYE": 57.5, "CAST": 77, "NOT": 57.5, "NO": 38, "PAIRS": 94.5, "RECORDED": 159, "ADJUSTED": 159}


def straighten(path):
    """Sheet rescaled and rotated so that the labels are set in 10-pitch type at x = 100, plus the label words in that frame."""
    image = Image.open(path).convert("L")
    words = left_words(image)
    if not all(any(w[3].strip("|.,") == label for w in words) for label in ("AYE", "EXCUSED")):
        words += left_words(image, (4, 1.5)) + left_words(image, (2, 3), 560)
    words = [(*w[:3], w[3].strip("|.,'").upper()) for w in words]
    # a label read with a letter or two wrong is still that label
    words = [(*w[:3], next((k for k in LABEL_WIDTHS if len(k) > 4 and 0 < distance(w[3], k) <= 2), w[3])) for w in words]
    labels = [w for w in words if w[3] in LABEL_WIDTHS]
    if not labels:
        return None
    scale = float(np.median([(w[1] - w[0]) / LABEL_WIDTHS[w[3]] for w in labels]))
    # a label run together with a punch hole or a stray mark has the wrong width
    fits = lambda w, scale: w[3] in LABEL_WIDTHS and abs(w[1] - w[0] - scale * LABEL_WIDTHS[w[3]]) < 7
    margin = [w for w in words if fits(w, scale) and w[3] not in ("CAST", "NO")]
    excused = [w[2] for w in margin if w[3] == "EXCUSED"]
    if not excused and not any(w[3] in ("AYE", "RECORDED") for w in margin):
        return None
    slopes = [(a[0] - b[0]) / (a[2] - b[2]) for a in margin for b in margin if a[3] != b[3] and a[2] - b[2] > 60]
    slope = float(np.median([v for v in slopes if abs(v) < 0.12] or [0]))
    tops = [w[2] for w in margin if w[3] in ("AYE", "RECORDED") and w[2] < min(excused or [9999])]
    # with the first AYE hidden by a punch hole the frame hangs from EXCUSED
    top = min(tops) if tops else excused[0] - 750 * scale
    # the AYE under PAIRS is indented, so the margin is the commonest left edge
    edges = [w[0] - slope * (w[2] - top) for w in margin]
    x0 = float(np.median([e for e in edges if sum(abs(e - f) < 8 for f in edges) == max(sum(abs(g - f) < 8 for f in edges) for g in edges)]))
    flat = image.transform((1780, 1300), Image.AFFINE, (scale, scale * slope, x0 - scale * (100 + 100 * slope),
                                                       -scale * slope, scale, top - scale * (100 - 100 * slope)), Image.BICUBIC, fillcolor=255)
    place = lambda x, y: (100 + (x - x0 - slope * (y - top)) / scale, 100 + (y - top + slope * (x - x0)) / scale)
    return flat, [(*place(w[0], w[2]), place(w[1], w[2])[0], w[3]) for w in words if w[3] not in LABEL_WIDTHS or fits(w, scale)]


def printed_counts(text):
    """Counts of the five lists as OCR read them, when they add up to the Senate; one unread count is filled from the others."""
    start = re.search(r"^\W*AYE\b", text, re.M)
    body = text[start.start():] if start else ""
    found = []
    for label in (r"^\W*AYE", r"^\W*N[O0]", "EXCUSED", r"NOT\s+CAST", "ABSENT"):
        m = re.search(label + r"\s+([\dOoefG°()\-]{1,3})(?=\s|[.|,]|$)", body, re.M)
        digits = re.sub(r"[OoefG°(]", "0", re.sub(r"[)\-]", "", m.group(1))) if m else ""
        found.append(int(digits) if digits.isdigit() else 0 if m else None)
    gaps = [i for i, n in enumerate(found) if n is None]
    if not gaps:
        return [found] if sum(found) in SERVING else []
    if len(gaps) > 1:
        return []
    short = [total - sum(n or 0 for n in found) for total in sorted(SERVING, reverse=True)]
    return [[n if n is not None else left for n in found] for left in short if left >= 0]


def read_senate(path, session, printed=(), known={}):
    """Counts and member lists of one Senate sheet, or its late changes when it is a continuation ("RECORDED ... ADJUSTED TOTAL")."""
    sheet = straighten(path)
    if not sheet:
        return None
    image, words = sheet
    names = tuple(SENATORS[session].split(","))
    dark = np.clip((255 - np.asarray(image.filter(ImageFilter.GaussianBlur(1)), dtype=float)) / 130, 0, 1)
    spot = lambda word, low=0: [(w[0], w[1]) for w in words if w[3] == word and w[0] < 125 and w[1] > low]
    aye = spot("AYE")
    low = [y for _, y in spot("EXCUSED")]
    if not (aye or low):
        return None
    top = min(y for _, y in aye + [(0, v) for v in low])
    edge = [w[2] for w in words if 346 < w[2] < 366 and w[2] - w[0] < 50 and re.fullmatch(r"[\dO]{1,2}", w[3])]
    x = (float(np.median(edge)) if edge else 355) + 45
    number = lambda y: count_scores(dark, x, y - 4)
    if spot("ADJUSTED"):
        middle = spot("ADJUSTED")[0][1]
        changes, totals = [], {}
        for word, response in (("AYE", "Yea"), ("NO", "Nay"), ("NOT", "NV"), ("ABSENT", "Absent")):
            for _, y in spot(word):
                n = int(number(y).argmax())
                if y > middle:
                    totals[response] = n
                elif y < middle - 15 and not any(response == c[0] for c in changes):
                    minus = any(w[3].startswith(("-", "~", "—")) for w in words if abs(w[1] - y) < 14 and w[0] > 230)
                    changes.append((response, [] if minus else read_list(dark, x, y - 5, n, names)))
        return {"changes": changes, "totals": totals}
    if not low:
        return None
    low = low[0]
    if top > low - 5 * LINE:
        # the first line of names is the highest one with a count beside it and no name above it
        rows = [(n, low - (n + 5) * LINE) for n in range(12, 17)]
        rows = [(number(y).max() - max(0, match_at(dark, x, y - 5 - LINE, names, 24, 10)[0].max()), y) for _, y in rows if y > 10]
        top = max(rows)[1]
    read = lambda grid, lift, y, count: (lambda scores: (scores, clear_picks(scores, names)))(slot_scores(dark, grid, y + lift, count, names, memo))
    layouts = []
    memo = {}
    # counts that OCR read and that add up to the Senate are tried first. They fix the number of lines, so the line height can be
    # measured even on a sheet that was scanned short or long
    found = []
    for counts in printed:
        total = rows_of(counts[0]) + rows_of(counts[1]) + 5
        start, step = top, (low - top) / total
        if not 0.85 < step / LINE < 1.1:
            start, step = low - total * LINE, LINE
        ys = [start, start + (rows_of(counts[0]) + 1) * step, low]
        for n in counts[2:4]:
            ys.append(ys[-1] + (rows_of(n) + 1) * step)
        for i, label in enumerate(("AYE", "NO", "EXCUSED", "NOT", "ABSENT")):
            near = [v for _, v in spot(label) if abs(v - ys[i]) < 0.8 * step]
            ys[i] = min(near, key=lambda v: abs(v - ys[i])) if near else ys[i]
        # the columns may be as wide as on other sheets or narrowed like the lines, and the gap from AYE to NO or the whole
        # distance to EXCUSED may give the better line height: the combination that fits the names best is taken
        gap = (ys[1] - ys[0]) / (rows_of(counts[0]) + 1)
        for height, wide in itertools.product(dict.fromkeys((gap, step)), (1, gap / LINE)):
            left, first_line, across, drop = measure_grid(dark, x, ys[0] - 5, height / LINE, names, wide)
            lists = [slot_scores(dark, (left, height, across, drop), y + first_line - ys[0], n, names, {}) for y, n in zip(ys, counts)]
            for name, i in known.items():
                lists[i][:, names.index(name)] += 60
            found.append((*arrange(lists), counts))
    if found:
        found.sort(key=lambda f: -f[0])
        total, margin, places, counts = found[0]
        if total / sum(counts) >= 60 and margin >= 25 and [len(p) for p in places] == counts:
            return {"lists": [(r, n, [names[k] for k in p]) for r, n, p in zip(("Yea", "Nay", "Excused", "NV", "Absent"), counts, places)], "paired": 0}
    memo.clear()
    # the distance from AYE to EXCUSED is a whole number of lines; the line height varies a little from sheet to sheet
    for total in range(7, 23):
        step = (low - top) / total
        if abs(step / LINE - 1) > 0.045:
            continue
        left, first_line, across, drop = measure_grid(dark, x, top - 5, step / LINE, names)
        grid, lift = (left, step, across, drop), first_line - (top - 5)
        count_at = functools.lru_cache(None)(lambda y, left=left: count_scores(dark, left, y - 4))
        rest, y = [], low
        for response in ("Excused", "NV", "Absent", "Paired"):
            scores = count_at(y)
            rest.append((response, int(scores.argmax()), y))
            y += (rows_of(rest[-1][1]) + 1) * step
        sure = sum(count_at(y).max() for _, _, y in rest)
        for a in range(51):
            rows = total - 5 - rows_of(a)
            if rows < 1:
                continue
            below = top + (rows_of(a) + 1) * step
            layouts += [(count_at(top)[a] + count_at(below)[b] + sure, a, b, below, grid, lift, rest)
                        for b in range(51 - a) if rows_of(b) == rows]
    layouts.sort(key=lambda o: -o[0])
    if not layouts:
        return None
    best = layouts[0]
    for score, a, b, below, grid, lift, rest in layouts[:60]:
        if best[0] - score > 40:
            break
        counts = [a, b] + [n for _, n, _ in rest[:3]]
        if sum(counts) not in SERVING:
            continue
        lists = [read(grid, lift, y - 5, n) for y, n in [(top, a), (below, b)] + [(y, n) for _, n, y in rest[:3]]]
        if any(picks is None for _, picks in lists):
            continue
        found = settle(lists, names)
        if found:
            return {"lists": list(zip(("Yea", "Nay", "Excused", "NV", "Absent"), counts, found)), "paired": rest[3][1]}
    counts = printed[0] if len(printed) == 1 else [best[1], best[2]] + [n for _, n, _ in best[6][:3]]
    # no member list; the tally stands only if it accounts for the whole chamber
    return {"lists": [(r, n, None) for r, n in zip(("Yea", "Nay", "Excused", "NV", "Absent"), counts)], "paired": best[6][3][1]}


def senate_header(text):
    """Bill, date, sequence and question from the top of a Senate sheet."""
    head = text.split("\nAYE")[0]
    bill = re.search(r"\b(HOUSE|SENATE)\s+(?:JOINT\s+|CONCURRENT\s+)?(?:BILL|RESOLUTION|RES\.?)\W{0,3}([\dOSlI|B]{1,4})\b", head)
    date = re.search(r"\b([A-Z]{3,9})\s+(\d{1,2})\s*[,.]\s*((?:19|20)\d\d)", head)
    sequence = re.search(r"SEQ\W{0,3}(\d+)\s*/", head)
    day = re.search(r"DAY\s+(\d{1,3})\b", head)
    when = None
    if date:
        try:
            when = datetime.strptime(" ".join(date.groups()).title(), "%B %d %Y").date()
        except ValueError:
            pass
    what = []
    reading, amendment, motion = (re.search(rf"\b{x}\s+(\d+)", head) for x in ("READING", "AMEND", "MOTION"))
    reading = reading or re.search(r"\bREADING\s+([Zz])\b", head)
    if reading:
        what.append({"1": "First", "2": "Second", "3": "Third"}.get(reading.group(1), "Second") + " reading")
    if amendment or re.search(r"\n\W*AMEND\b(?:.{0,4}|[^A-Z\n]*)(?=\n|$)", head):
        what.append(f"Amendment {amendment.group(1)}" if amendment else "Amendment")
    if re.search(r"(?i)ERE\w{1,2}CE REPORT", head):
        what.append("Conference report")
    if motion:
        named = re.search(r"\n\W*([A-Z]{2,} [A-Z][A-Z .]{3,40})", head[motion.end():]) or re.search(r"\n\W*((?:TO|FOR) [A-Z][A-Z .]{3,40})", head)
        what.append(named.group(1).strip().capitalize() if named else SENATE_MOTIONS.get(motion.group(1), "Other motion"))
    return {"head": head, "ids": [(bill.group(1)[0], to_int(bill.group(2)))] if bill and to_int(bill.group(2)) else [], "date": when,
            "day": int(day.group(1)) if day else None, "sequence": int(sequence.group(1)) if sequence else None,
            "chamber": "S", "time": clock(head), "description": ", ".join(what)}


def read_page(job):
    """One scanned page: None when it is no vote sheet."""
    number, session, name = job
    path = f"{CACHE}/ocr/{number}/{name}"
    with open(path, encoding="utf-8") as f:
        text = f.read()
    place = {"file": number, "page": int(name[1:5]), "session": session}
    if os.path.exists(path[:-3] + "json"):
        sheet = {**senate_header(text), **place}
        with open(path[:-3] + "json") as f:
            read = json.load(f)
        lists = read.get("lists")
        if lists:
            sheet["tally"] = {r: n for r, n, _ in lists}
            # a name that OCR reads but no list holds belongs to a list whose printed count was misread as one less
            held = {n for _, _, names in lists for n in names or []}
            extra = {n: i for n, i in printed_names(text, session).items() if n not in held}
            if len(held) == sum(sheet["tally"].values()) and extra and len(held) + len(extra) == 50:
                lists = [(r, n + sum(i == k for i in extra.values()), sorted([*(names or []), *(m for m, i in extra.items() if i == k)]))
                         for k, (r, n, names) in enumerate(lists)]
                sheet["tally"] = {r: n for r, n, _ in lists}
            sheet["roll_call"] = [(re.sub(r" ([A-Z])\.?$", r", \1", n), r) for r, _, names in lists for n in names or []]
            printed = re.search(r"\bAYE\s+(\d{1,2})\b", text)
            # without names, the counts must add up to the Senate and the OCR must agree on the ayes
            sheet["good"] = bool(sheet["roll_call"]) or (sum(sheet["tally"].values()) in SERVING and printed is not None and int(printed.group(1)) == sheet["tally"]["Yea"])
        return {**sheet, "changes": read.get("changes"), "totals": read.get("totals"), "late": "ADJUSTED" in text or "changes" in read}
    sheet = parse_sheet(text)
    return {**sheet, **place} if sheet else ({**place, "chamber": "H", "ids": [], "unread": True} if re.search(r"(AYES|NOES) ?[-—]", text) else None)


def house_rosters(sheets):
    """Members as the House sheets spell them: names read on many sheets of the session."""
    count, total = defaultdict(Counter), Counter()
    for s in sheets:
        total[s["session"]] += 1
        for name in {re.sub(r"\s*[,.]\s*([A-Z])[.,]?$", r", \1", n.upper()) for x in s["sections"] for n in x["names"]}:
            count[s["session"]][name] += 1
    junk = re.compile(r"(HCS|SCS|CCS|PCS|HJR|SJR|REP|SEN|NOT|VOTING|W+OOD(?<!^WOOD)|[EOANIPQD]+|[A-Z]{1,2}|[A-Z])$")
    full = {}
    for session, names in count.items():
        # a surname without initial stays: the clerks printed ROBINSON until a second Robinson took office
        full[session] = sorted(n for n, c in names.items() if c >= 0.04 * total[session] and (not junk.match(n) or n in ("NYE", "POPE")))
    return full


def house_members(sheet, roster, usual):
    """Member list of a House sheet when every Aye and No is accounted for, else None. `usual`: the members then serving."""
    lists, taken, failed = [], set(), []
    if any(x.get("pen") for x in sheet["sections"]):
        return None
    for x in sheet["sections"]:
        hits = match_names(x["names"], x["count"], roster, taken)
        if hits is None:
            failed.append(x)
        else:
            taken |= set(hits)
            lists += [(n, x["response"]) for n in hits]
    if len(failed) == 1 and len(sheet["sections"]) == 5 and failed[0]["count"]:
        # one or two names unreadable: the members in no other list belong to the one that is short
        x = failed[0]
        rest = {squash(r): r for r in usual if r not in taken}
        seen = {squash(n) for n in x["names"]} & set(rest)
        if len(rest) == x["count"] and len(rest) - len(seen) <= 2:
            return lists + [(n, x["response"]) for n in sorted(rest.values())]
    if len(sheet["sections"]) == 5 and len(failed) == 1:
        # one misread count: the names stand when the five lists together are the whole House
        whole, sizes = list(lists), []
        for x in failed:
            hits = match_names(x["names"], ANY, roster, taken)
            if hits is None:
                break
            taken |= set(hits)
            whole += [(n, x["response"]) for n in hits]
            sizes.append(len(hits))
        # a printed count one or two above the names means that names were missed, not that the count was misread
        near = any(x["count"] is not None and 0 < abs(x["count"] - n) <= 3 for x, n in zip(failed, sizes))
        if len(sizes) == len(failed) and len(whole) in (119, 120) and set(usual) <= {n for n, _ in whole} and not (near and len(whole) < 120):
            for x, n in zip(failed, sizes):
                x["count"] = n
            return whole
    return None if any(x["label"] in ("AYES", "NOES") for x in failed) else lists


def settle_dates(sheets):
    """Misread dates are replaced by the date the other sheets of that legislative day, or the neighbouring sequence numbers, carry."""
    valid = lambda s: s.get("date") and str(s["date"].year) in (s["session"], str(int(s["session"]) + 1))
    for chamber_session in {(s["chamber"], s["session"]) for s in sheets}:
        group = [s for s in sheets if (s["chamber"], s["session"]) == chamber_session and "sequence" in s]
        seen = Counter(s["date"] for s in group if valid(s))
        by_day = defaultdict(Counter)
        for s in group:
            if valid(s) and s["day"]:
                by_day[s["day"]][s["date"]] += 1
        for s in group:
            # the date that most sheets of the legislative day carry
            (top, n), own = (by_day[s["day"]].most_common(1) or [(None, 0)])[0] if s["day"] else (None, 0), by_day[s["day"]][s["date"]] if s["day"] else 0
            s["day_date"] = top if n >= 3 and (top == s["date"] or n >= 2 * own) else None
        for s in group:
            if valid(s) and seen[s["date"]] > 1:
                continue
            options = {d for d, _ in by_day[s["day"]].items()} if s["day"] else set()
            if s["date"]:
                near = [d for d in seen if (d.month, d.day) == (s["date"].month, s["date"].day) and d != s["date"]]
                options = set(near) or options
            if valid(s) and not options - {s["date"]}:
                continue
            if s["sequence"] and len(options) != 1:
                # sequence numbers run through a year, so the votes just before and after fix the date
                for year in (int(s["session"]), int(s["session"]) + 1):
                    other = [t for t in group if t is not s and valid(t) and t["date"].year == year and t["sequence"]]
                    before = max((t for t in other if t["sequence"] < s["sequence"]), key=lambda t: t["sequence"], default=None)
                    after = min((t for t in other if t["sequence"] > s["sequence"]), key=lambda t: t["sequence"], default=None)
                    if before and after and before["date"] == after["date"] and (not s["day"] or s["day"] in (before["day"], after["day"])):
                        options = {before["date"]}
            s["date"] = options.pop() if len(options) == 1 else (s["date"] if valid(s) else None)


@functools.lru_cache(None)
def bill_actions(key):
    with open(f"{CACHE}/bills/{key[0]}_{key[1]}{key[2]}.html", encoding="utf-8") as f:
        return parse_bill(f.read())["actions"]


@functools.lru_cache(None)
def file_marks(number):
    with open(f"{CACHE}/ocr/{number}/done.json") as f:
        return json.load(f)["marks"]


def in_place(key, sheet):
    """Sheets are filed by bill number, so one outside its bill's bookmark is another bill whose number was misread (S5 for S586)."""
    marks = file_marks(sheet["file"])
    ends = [m[2] for m in marks[1:]] + [10 ** 6]
    spans = [(start, end) for (low, high, start), end in zip(marks, ends) if low <= key[2] <= high]
    if marks and key[2] < marks[0][0]:
        # the first bills of some files have no bookmark
        spans = [(1, marks[0][2])]
    return library_files()[sheet["file"]][1] == key[1] and (not marks or any(start - 1 <= sheet["page"] <= end + 1 for start, end in spans))


def date_from_history(key, sheet):
    """Date of a sheet whose date line is smudged: the one day of action on the bill that the smudged text resembles."""
    actions = [a for a in bill_actions(key) if a["chamber"][:1] == sheet["chamber"]]
    days = {a["date"] for a in actions}
    smudged = sheet["chamber"] == "H" and re.search(r"(\S{1,3}) ?/ ?(\S{1,3}) ?/ ?(\S{1,3})", sheet["head"])
    if smudged:
        text = "/".join(smudged.groups()).translate(str.maketrans("oOaszlI", "0025211"))
        scores = sorted((distance(text, f"{d.month}/{d.day:02d}/{d:%y}"), d) for d in days)
        if scores and scores[0][0] <= 3 and (len(scores) == 1 or scores[1][0] > scores[0][0]):
            return scores[0][1]
    if sheet.get("printed_date") or re.search(r"CONCUR|CONFERENCE|AMEND|ND\s*#", sheet["head"]):
        return None
    # failing that, the only day with the reading named on the sheet
    reading = re.search(r"(?:\b|D)ING[^\dA-Z\n]{0,4}([123])\b", sheet["head"])
    read = {a["date"] for a in actions if reading and re.search(rf"(?i)(?:passed|failed).*{reading.group(1)}(?:st|nd|rd)", a["text"])}
    return read.pop() if len(read) == 1 else None


def question(key, sheet):
    """What was voted on: as printed or, when the seal hides it, the chamber's only vote that day in the bill's history."""
    what = sheet["description"]
    if not what:
        letter, votes = sheet["chamber"], r"PASSED|FAILED|CONCUR|ADOPT|TABLE|POSTPONE|RECONSID|VETO"
        that_day = {a["text"] for a in bill_actions(key) if a["chamber"][:1] == letter and a["date"] == sheet["date"] and re.search(votes, a["text"], re.I)
                    and not re.match(r"REC TO|COM SUB", a["text"], re.I)}
        what = f"Roll call ({that_day.pop()} in the bill history)" if len(that_day) == 1 else "Roll call (question not readable)"
    if "To concur" in what and sheet["chamber"] == "H" and sheet["tally"]["Yea"] > sheet["tally"]["Nay"]:
        # the same motion number serves a motion not to concur
        if any(a["date"] == sheet["date"] and a["chamber"][:1] == "H" and re.search(r"FAILED.*CONCUR|NOT CONCUR", a["text"], re.I) for a in bill_actions(key)):
            what = what.replace("To concur", "Not to concur")
    return what + (", several bills together" if sheet.get("together") and len(sheet["ids"]) > 1 else "")


def title_lines(head):
    """Lines of a sheet's heading that can be the bill's title."""
    other = r"CAROLINA|HOUSE|SENAT|CHAIR|SEQ|LEGISLATIVE|READING|PRESIDING|SESSION|RECORDED|EDITION|CONFERENCE|CONCUR|AMEND|MOTION|ADOPT|MAJORITY"
    return {squash(x) for x in re.sub(r" READING.*", "", head.upper()).split("\n") if len(squash(x)) >= 12 and not re.search(other, x)}


def library_votes():
    """Votes of 1995-2000 by (session, bill), and the number of vote sheets of each bill that could not be used."""
    jobs = []
    for number, (session, _, _, _) in library_files().items():
        folder = f"{CACHE}/ocr/{number}"
        if os.path.exists(f"{folder}/done.json"):
            jobs += [(number, session, n) for n in sorted(os.listdir(folder)) if re.match(r"p\d+\.txt$", n)]
    with multiprocessing.get_context("fork").Pool(READERS) as pool:
        sheets = [s for s in pool.imap(read_page, jobs, chunksize=20) if s]
    for s in sheets:
        s["printed_date"] = s.get("date")
    settle_dates(sheets)
    # 49 senators is a full list only while a seat was vacant, when the sheets of those weeks all have 49
    senate = [s for s in sheets if s["chamber"] == "S" and s.get("good") and s.get("date")]
    short = Counter((s["date"] + timedelta(k)) for s in senate if sum(s["tally"].values()) == 49 for k in range(-7, 8))
    for s in senate:
        size = sum(s["tally"].values())
        s["good"] = size == 50 or (size == 49 and short[s["date"]] >= 5)
    house = [s for s in sheets if s["chamber"] == "H" and not s.get("unread")]
    roster = house_rosters(house)
    exact = {id(s): {r for r in roster[s["session"]] if squash(r) in {squash(n) for x in s["sections"] for n in x["names"]}} for s in house}
    for session, names in roster.items():
        dated = sorted((s for s in house if s["session"] == session and s["date"]), key=lambda s: (s["date"], s["sequence"] or 0))
        for i, s in enumerate(dated):
            near = dated[max(0, i - 12):i + 13]
            seen = Counter(r for n in near for r in exact[id(n)])
            s["usual"] = [r for r in names if seen[r] >= len(near) / 2]
    for s in house:
        members = house_members(s, roster[s["session"]], s.get("usual", []))
        s["tally"] = Counter()
        for x in s["sections"]:
            s["tally"][x["response"]] += x["count"] or 0
        if sum(s["tally"].values()) not in (118, 119, 120):
            # a count of the members not voting was misread; the ayes and noes are checked by their names
            s["rest"] = None
        s["roll_call"] = [(SPEAKERS[s["session"]] if n == "SPEAKER" else n, r) for n, r in members or []]
        # without names, the counts must add up to the House
        s["good"] = bool(members) or (not any(x.get("pen") for x in s["sections"]) and len(s["sections"]) == 5 and abs(sum(s["tally"].values()) - 120) <= 1 and None not in [x["count"] for x in s["sections"]])
    votes, unused = defaultdict(list), Counter()
    wanted = {(b["session"], b["chamber"], b["number"]) for b in bills}
    previous = None
    for i, s in enumerate(sheets):
        near = [t for t in (sheets[i - 1] if i else None, sheets[i + 1] if i + 1 < len(sheets) else None) if t and t["file"] == s["file"]]
        letter = library_files()[s["file"]][1]
        ids = {x for x in s["ids"] if x[0] == letter} or set(s["ids"])
        around = [{x for x in t["ids"] if x[0] == letter} for t in near]
        if len(ids) > 1:
            # sheets are filed by bill number, which rules out a stray "H 3" in the text
            filed = {x for x in ids if in_place((s["session"], *x), s)}
            ids = filed if len(filed) == 1 else ids
        # an unreadable or doubtful bill number is accepted when the sheets on both sides are the same bill's
        if len(ids) != 1 and len(around) == 2 and len(around[0] & around[1]) == 1:
            ids = around[0] & around[1]
        elif len(ids) == 2 and around and len(ids & set.union(*around)) == 1:
            ids &= set.union(*around)
        elif not ids:
            # or when the sheet next to it has the same title line
            same = {x for t, one in zip(near, around) if len(one) == 1 and (any(q in squash(s.get("head", "").upper()) for q in title_lines(t.get("head", ""))) or any(p in squash(t.get("head", "").upper()) for p in title_lines(s.get("head", "")))) for x in one}
            ids = same if len(same) == 1 else ids
        if s.get("together") and len(s["ids"]) > 1:
            # one roll call on several bills, filed with each of them
            ids = {x for x in s["ids"] if (s["session"], *x) in wanted and in_place((s["session"], *x), s)}
        key = (s["session"], *next(iter(ids))) if len(ids) == 1 else None
        if s.get("late"):
            # late changes printed on a second sheet: applied to the sheet before it when the adjusted totals then agree
            if previous and previous.get("roll_call") and s.get("changes") and all(c[1] is not None for c in s["changes"]) and previous["sequence"] == s["sequence"]:
                moved = {n: r for r, names in s["changes"] for n in names}
                changed = [(n, moved.get(n, r)) for n, r in previous["roll_call"]]
                count = Counter(r for _, r in changed)
                if set(moved) <= {n for n, _ in changed} and count["Yea"] == s["totals"].get("Yea") and count["Nay"] == s["totals"].get("Nay"):
                    previous["roll_call"], previous["tally"] = changed, count
            continue
        previous = s
        if key is None:
            # a sheet that cannot be placed counts as unusable for the bill next to it
            beside = {(s["session"], *x) for one in around for x in one} & wanted
            unused.update(k for k in beside if in_place(k, s))
            continue
        if key not in wanted:
            continue
        if not in_place(key, s):
            continue
        days = {a["date"] for a in bill_actions(key) if a["chamber"][:1] == s["chamber"]}
        # the date as read stands when the history has it
        if s.get("day_date") and any(abs((d - s["day_date"]).days) <= (s["day_date"] not in days) for d in days):
            s["date"] = s["day_date"]
        elif s.get("printed_date") in days:
            s["date"] = s["printed_date"]
        # the history can record a vote a day before or after the sheet does
        if not s.get("date") or not any(abs((d - s["date"]).days) <= 1 for d in days):
            s["date"] = date_from_history(key, s) if s.get("good") else None
        if s.get("unread") or not s.get("good") or not s.get("date"):
            unused[key] += 1
            continue
        votes[key].append({"chamber": s["chamber"], "date": s["date"], "yeas": s["tally"]["Yea"], "nays": s["tally"]["Nay"],
                           "other": s.get("rest", sum(s["tally"].values()) - s["tally"]["Yea"] - s["tally"]["Nay"]), "roll_call": s["roll_call"],
                           "sequence": s["sequence"], "time": s.get("time"), "source": f"ViewDocSiteFile/{s['file']} page {s['page']}",
                           "description": question(key, s)})
    for key, found in votes.items():
        kept = {}
        for v in found:
            # clerks filed second copies of some sheets
            same = (v["chamber"], v["date"], v["time"] or v["sequence"] or v["source"], v["yeas"], v["nays"])
            if same not in kept or (v["roll_call"] and not kept[same]["roll_call"]):
                kept[same] = v
        votes[key] = sorted(kept.values(), key=lambda v: (v["date"], v["sequence"] or 0))
        seen = Counter()
        for v in votes[key]:
            v["description"] += f" (sequence {v['sequence']})" if v["sequence"] else ""
            seen[(v["date"], v["chamber"], v["description"])] += 1
            again = seen[(v["date"], v["chamber"], v["description"])]
            v["description"] += f" (vote {again})" if again > 1 else ""
    return votes, unused


# Main --------------------------------------------------------------------
def words(text):
    return {w for w in re.findall(r"[a-z]{3,}|\d{2,}", (text or "").lower()) if w not in {"the", "and", "for", "act"}}


def overlap(a, b):
    a, b = words(a), words(b)
    return len(a & b) / min(len(a), len(b)) if a and b else 0.0


def write_json(folder, name, ids, rest):
    with open(f"{OUT}/{folder}/{name}.json", "w") as f:
        json.dump({**ids, **rest}, f, indent=2, ensure_ascii=False)


def scrape_bill(row, library, unused):
    name = f"{row['chamber']}{row['number']}"
    url = f"{SITE}/BillLookUp/{row['session']}/{name}"
    with open(fetch(url, f"bills/{row['session']}_{name}.html"), encoding="utf-8") as f:
        page = f.read()
    bill = parse_bill(page)
    # the site's title is the short title; ours is one too, or the bill text opens with it
    shared = max(overlap(bill["title"], row["title"]), overlap(bill["title"], row["text_start"]))
    surname = re.split(r"[, ]", row["sponsor"].strip())[0].lower()
    sponsored = bool(surname) and surname in " ".join(s["sponsor_name"] for s in bill["sponsors"]).lower()
    # an enacted text has no short title, but both it and the page give the session law number
    numbers = lambda text: set(re.findall(r"\b(?:SL|SESSION LAW|Session Law) (\d{4}-\d+)", text))
    law = numbers(row["text_start"][:300]) & numbers(" ".join(a["text"] for a in bill["actions"]))
    result = {"found": True, "same_bill": True if law or shared >= 0.5 or (shared >= 0.2 and sponsored) else None, "page_title": bill["title"]}
    if not result["same_bill"]:
        return {**result, "note": "title and sponsor do not match ours"}
    key = (row["session"], row["chamber"], row["number"])
    scanned = row["session"] < "2001"
    votes = library.get(key, []) if scanned else sorted(page_votes(page, row["session"], name), key=lambda v: (v["date"], int(re.search(r"RCS (\d+)", v["description"]).group(1))))
    covered = "member" if votes or not unused[key] else "none"
    kind = re.match(r"(House|Senate) (Bill|Joint Resolution|Resolution|Concurrent Resolution)", bill["heading"])
    short = name[0] + {"Bill": "B", "Joint Resolution": "JR", "Resolution": "R", "Concurrent Resolution": "CR"}[kind.group(2)]
    ids = {"uuid": row["uuid"], "state": "NC", "session": bill["session"], "state_bill_id": f"{short} {row['number']}"}
    status = bill_status(bill)
    write_json("bill_metadata", row["uuid"], ids, {"title": bill["title"], "description": bill["description"], "status": status, "state_url": url, "votes_covered": covered})
    history = [{"date": str(a["date"]), "action": (a["chamber"] + ": " if a["chamber"] in ("House", "Senate") else "") + a["text"]} for a in bill["actions"]]
    write_json("bill_history", row["uuid"], ids, {"history": history})
    write_json("sponsors", row["uuid"], ids, {"sponsors": bill["sponsors"]})
    for n, v in enumerate(votes, 1):
        write_json("votes", f"{row['uuid']}_{v['date']:%Y%m%d}_{n}", ids, {
            "chamber": v["chamber"], "date": str(v["date"]), "description": v["description"], "yeas": v["yeas"], "nays": v["nays"], "other": v["other"],
            "roll_call_source": v["source"], "roll_call": [{"name": a, "response": b} for a, b in v["roll_call"]]})
    floor = {a["date"] for a in bill["actions"]}
    off = [str(v["date"]) for v in votes if v["date"] not in floor]
    notes = ([f"{unused[key]} vote sheet(s) unreadable"] if unused[key] else []) + ([f"no history action on vote date {', '.join(sorted(set(off)))}"] if off else [])
    return {**result, "status": status, "sponsors": len(bill["sponsors"]), "actions": len(history), "votes": len(votes),
            "member_votes": sum(bool(v["roll_call"]) for v in votes), "note": " | ".join(notes)}


def main():
    for number, (session, chamber, first, last) in library_files().items():
        wanted = [b["number"] for b in bills if b["session"] == session and b["chamber"] == chamber and first <= b["number"] <= last]
        if wanted:
            read_sheets(number, session, wanted)
    library, unused = library_votes()
    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        os.makedirs(f"{OUT}/{folder}", exist_ok=True)
        # everything in these folders is this script's own output, rebuilt from the cache
        for name in os.listdir(f"{OUT}/{folder}"):
            os.remove(f"{OUT}/{folder}/{name}")
    log, twins = [], defaultdict(list)
    for row in bills:
        twins[(row["session"], row["chamber"], row["number"])].append(row["uuid"])
    for row in bills:
        try:
            result = scrape_bill(row, library, unused)
        except Exception as e:
            result = {"found": None, "note": f"failed: {e!r}"}
        others = [u for u in twins[(row["session"], row["chamber"], row["number"])] if u != row["uuid"]]
        if others:
            result["note"] = " | ".join(x for x in (result.get("note"), "same bill as " + ", ".join(others)) if x)
        log.append({"uuid": row["uuid"], **result})
        print(row["uuid"], result.get("votes"), result.get("note"), flush=True)
    fields = ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"]
    with open(f"{OUT}/NC_scrape_log.csv", "w", newline="") as f:
        out = csv.DictWriter(f, fields, restval="")
        out.writeheader()
        for entry in log:
            out.writerow({k: {True: "TRUE", False: "FALSE", None: "NA"}[v] if isinstance(v, (bool, type(None))) else v for k, v in entry.items()})


if __name__ == "__main__":
    main()
