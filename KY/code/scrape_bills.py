##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape KY bills (metadata, history, sponsors, votes), 2001-2009
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Members' votes (2006 on) are scanned sheets, read with tesseract and poppler. A member list is kept only when its
# Yea and Nay counts equal the sheet's printed tally and the tally in the bill's history.
# House votes of 2002-2004 come from the roll call appendix of the printed House Journal (Internet Archive book scans).
# Usage (from the repo root): python3 KY/code/scrape_bills.py

import csv, html, io, json, os, re, subprocess, time
from collections import Counter
from datetime import datetime
from pathlib import Path
import numpy as np
import pandas as pd
import requests
from PIL import Image
from scipy import ndimage

# BILL_FOLDER=KY/output_missing runs the bill list in that folder and writes there
OUT = Path(os.environ.get("BILL_FOLDER", "KY/output"))
CACHE = Path("KY/intermediate")
RECORD = "https://apps.legislature.ky.gov/record"
LAST = {}


# Functions ----
def fetch(url, file):
    """Cached download; None for a 404. Errors are raised, never cached."""
    gone = file.with_name(file.name + ".404")
    if file.exists():
        return file
    if gone.exists():
        return None
    file.parent.mkdir(parents=True, exist_ok=True)
    host = url.split("/")[2]
    for attempt in range(4):
        time.sleep(max(0, LAST.get(host, 0) + 1 - time.time()))
        try:
            r = requests.get(url, headers={"User-Agent": "Mozilla/5.0"}, timeout=180)
        except requests.RequestException:
            r = None
        LAST[host] = time.time()
        if r is not None and r.status_code == 404:
            gone.touch()
            return None
        if r is not None and r.status_code == 200:
            tmp = file.with_name(file.name + ".tmp")
            tmp.write_bytes(r.content)
            tmp.rename(file)
            return file
        if r is not None and r.status_code in (403, 429):
            break
        time.sleep(5 * 2**attempt)
    raise RuntimeError(f"failed: {url} {r.status_code if r is not None else ''}")


def page_id(bill_num):
    kind, number = re.match(r"([A-Z]+?)R?(\d+)$", bill_num).groups()
    return {"H": "HB", "S": "SB"}.get(kind, kind) + str(int(number))



def split_name(name):
    """"C. Embry Jr" -> "EMBRY JR, C" """
    first, last = re.match(r"(\S+)\s+(.+)$", name.strip()).groups()
    return f"{last.strip(' .')}, {first.strip('.')}".upper()


def parse_page(text, year, own):
    body = re.search(r"\(BR \d+\)\s*-(.*?)<!last action>", text, re.S).group(1)
    body = re.sub(r"<(BR|P)>", "\n", body, flags=re.I)
    body = html.unescape(re.sub(r"<[^>]+>", "", body)).replace("\xa0", " ").replace("\t", " ")
    lines = [re.sub(r"\s+", " ", x).strip() for x in body.split("\n")]
    lines = [x for x in lines if x]
    sponsors = [split_name(x) for x in lines[0].split(",") if x.strip()]
    first = next(i for i, x in enumerate(lines) if re.match(r"[A-Z][a-z]{2} \d+\s*-", x))
    title = next((x for x in lines[1:first] if re.match(r"AN? (ACT|CONCURRENT|JOINT)", x)), lines[1])
    summary = next((x for x in lines[1:first] if x != title), "")

    actions, chamber = [], own
    for line in lines[first:]:
        day, rest = re.match(r"([A-Z][a-z]{2} \d+)\s*-\s*(.*)$", line).groups()
        date = datetime.strptime(f"{day} {year}", "%b %d %Y").strftime("%Y-%m-%d")
        for clause in filter(None, (x.strip() for x in rest.split(";"))):
            move = (re.match(r"(?:received in|returned to) (House|Senate)", clause) or re.match(r"(House|Senate) ", clause)
                    or re.search(r" in (House|Senate)$", clause) or re.search(r"\((H|S)\)$", clause))
            if move:
                chamber = move.group(1)[0]
            executive = re.search(r"Governor|Secretary of State|without signature", clause) and not re.match(r"delivered", clause)
            actions.append({"date": date, "chamber": None if executive else chamber, "text": clause})
    return title, summary, sponsors, actions


def parse_tallies(actions):
    votes, run = [], []
    for a in actions:
        if run and (run[-1]["date"], run[-1]["chamber"]) != (a["date"], a["chamber"]):
            run = []
        run.append(a)
        m = re.search(r"(?:passed|adopted|defeated|failed|rejected)\D{0,12}(\d{1,3})-(\d{1,3})(?:-(\d{1,3}))?", a["text"])
        if m:
            keep = [x["text"] for x in run if not re.match(r"posted|received|to |taken|reported|recommitted|floor amendments? .*filed|enrolled|returned", x["text"])]
            votes.append({"chamber": a["chamber"], "date": a["date"], "description": "; ".join(keep), "yeas": int(m[1]), "nays": int(m[2]), "other": int(m[3] or 0), "roll_call": []})
            run = []
    return votes


def status_of(actions):
    text = " | ".join(a["text"] for a in actions)
    if re.search(r"Acts ch|signed by Governor|became law|override", text, re.I):
        return "Enacted"
    return "Vetoed" if re.search(r"vetoed", text, re.I) else actions[-1]["text"]


def ocr(image, psm):
    buffer = io.BytesIO()
    image.save(buffer, "PNG")
    return subprocess.run(["tesseract", "stdin", "stdout", "--dpi", "300", "--psm", str(psm), "-c", "load_system_dawg=0", "tsv"],
                          input=buffer.getvalue(), capture_output=True, check=True).stdout.decode()


def words(image, psm):
    t = pd.read_csv(io.StringIO(ocr(image, psm)), sep="\t", quoting=3, dtype={"text": str}, keep_default_na=False)
    t = t[t["text"].str.strip() != ""]
    return t[["left", "top", "width", "height", "text"]].reset_index(drop=True)


def read_house(image, text, psm=11):
    """Name lists under YEAS / NAYS / ABSTAINED / NOT VOTING headings."""
    sheet = {"chamber": "H", "date": datetime.strptime(re.search(r"\d{1,2}/\d{2}/\d{4}", text)[0], "%m/%d/%Y").strftime("%Y-%m-%d")}
    w = words(image, psm)
    heads = [(r.top, r.left, m[1]) for r in w.itertuples() if (m := re.match(r"(YEAS|NAYS|ABSTAINED|VOTING)[:;.]?$", r.text))]
    # the summary block is right-aligned; the list headings start at the left margin
    margin = min(h[1] for h in heads)
    lists = [h for h in heads if h[1] < margin + (150 if h[2] == "VOTING" else 30)]
    if [h[2] for h in lists] != ["YEAS", "NAYS", "ABSTAINED", "VOTING"]:
        raise ValueError(f"headings {[h[2] for h in heads]}")
    bounds = [h[0] for h in lists] + [image.height]
    members = []
    for i, response in enumerate(["Yea", "Nay", "NV", "NV"]):
        part = w[(w.top > bounds[i] + 25) & (w.top < bounds[i + 1] - 25)]
        part = part[part.text.str.contains(r"[A-Z]")]
        cells = []
        for r in sorted(part.itertuples(), key=lambda r: r.left):
            # an initial or second half split from its surname: "LEE, J.", "WEBB-EDGINGTON"
            head = next((c for c in cells if abs(c[0] - r.top) < 20 and r.left - c[1] < 60), None)
            if head:
                head[1], head[2] = max(head[1], r.left + r.width), head[2] + r.text
            else:
                cells.append([r.top, r.left + r.width, r.text])
        for c in cells:
            name = re.sub(r"[^A-Z,\-]", "", c[2]).strip(",-")
            if len(name) > 2:
                members.append({"name": re.sub(r",+", ", ", name), "response": response})
    sheet["members"] = members
    return sheet


def read_senate(image, text):
    """A grid of three circles (Y, N, P) per senator; the marked circle has a dot in its centre."""
    sheet = {"chamber": "S", "date": datetime.strptime(re.search(r"[A-Z][a-z]+ \d{2}, 20\d{2}", text)[0], "%B %d, %Y").strftime("%Y-%m-%d")}
    dark = np.array(image.convert("L")) < 110
    labels, _ = ndimage.label(dark, structure=np.ones((3, 3)))
    circles = []
    for k, box in enumerate(ndimage.find_objects(labels), 1):
        h, w = box[0].stop - box[0].start, box[1].stop - box[1].start
        if not (20 <= h <= 60 and 20 <= w <= 60 and abs(h - w) <= 7):
            continue
        ring = labels[box] == k
        inside = ndimage.binary_fill_holes(ring) & ~ring
        y, x = h // 2, w // 2
        if inside.sum() < 0.3 * h * w or ring[y - 2 : y + 3, x - 2 : x + 3].any():
            continue
        circles.append((box[0].start + h / 2, box[1].start + w / 2, dark[box][y - 4 : y + 5, x - 4 : x + 5].mean() > 0.35))
    if not circles:
        raise ValueError("no circles")
    circles.sort(key=lambda c: c[1])
    rows = []
    left = [c for c in circles if c[0] > 0.3 * image.height]
    near = lambda c: next((m for m in left if abs(m[0] - c[0]) < 16 and 50 < m[1] - c[1] < 110), None)
    for c in left:
        second = near(c)
        third = near(second) if second else None
        if third:
            rows.append([c, second, third])
    rows.sort(key=lambda r: (round(r[0][1] / 250), r[0][0]))
    members = []
    for row in rows:
        marks = [c[2] for c in row]
        if sum(marks) > 1:
            raise ValueError("two marks in a row")
        y, x = int(row[0][0]), int(row[0][1])
        # the name cell runs from the previous block's edge to the circles
        start = max([int(r[2][1]) + 125 for r in rows if r[2][1] < x - 300], default=max(0, x - 720))
        cell = image.crop((start, y - 32, x - 34, y + 54))
        # two readings of each name, the second of a smaller copy
        small = cell.crop((10, 0, *cell.size)).resize((cell.width // 2, cell.height // 2))
        read = [re.sub(r"^[^A-Z]+|[^A-Z]+$", "", " ".join(words(c, 7).text).upper()) for c in (cell, small)]
        members.append({"name": read[0], "again": read[1], "response": "Yea" if marks[0] else "Nay" if marks[1] else "NV"})
    sheet["members"] = members
    return sheet


def read_sheets(pdf):
    sheets = []
    pages = int(re.search(r"Pages:\s+(\d+)", subprocess.run(["pdfinfo", pdf], capture_output=True, text=True).stdout)[1])
    for page in range(1, pages + 1):
        png = subprocess.run(["pdftoppm", "-r", "300", "-gray", "-png", "-f", str(page), "-l", str(page), pdf], capture_output=True, check=True).stdout
        image = Image.open(io.BytesIO(png))
        text = " ".join(words(image, 3).text)
        sheet = {"page": page, "text": text}
        house = re.search(r"House of Rep", text)
        # House sheets get up to three readings; one Senate sheet was scanned at about three times the usual size
        tries = [lambda m=m: read_house(image, text, m) for m in (11, 4, 6)] if house else [
            lambda: read_senate(image, text), lambda: read_senate(image.resize((int(image.width * 0.36), int(image.height * 0.36))), text)]
        for attempt in tries:
            try:
                found = attempt()
            except (ValueError, TypeError) as e:
                sheet.setdefault("error", str(e))
                continue
            sheet.setdefault("members", found["members"])
            sheet |= {"chamber": found["chamber"], "date": found["date"], "readings": [*sheet.get("readings", []), found["members"]]}
            if not house:
                break
        sheets.append(sheet)
    return sheets


# The red stamp on House sheets; words of it that fall inside the lists are not names
STAMP = re.compile(r"ROLL.?CA|CALL?|V?OT[EHR]|FACS|FAVE|[AE]SIMI|ACSIM|^SIMILE|MODIF|ICATION|^ATIONS|LINK|UNDER|HOUSE|SENA|FORV|SEEL|ORIN|^(ROLE?|OLA|BEA|SEB|EELIN)$")


def distance(a, b):
    row = list(range(len(b) + 1))
    for i, x in enumerate(a, 1):
        last, row[0] = row[0], i
        for j, y in enumerate(b, 1):
            last, row[j] = row[j], min(row[j] + 1, row[j - 1] + 1, last + (x != y))
    return row[-1]


def index_names(year, chamber):
    """Members of a session from the official sponsor index: [(full name, surname, first names)]."""
    session = year[2:] + "RS"
    page = fetch(f"{RECORD}/{session}/spon_{chamber}.htm", CACHE / "rosters" / f"{session}_{chamber}.html").read_text("latin-1")
    out = []
    for last, first in re.findall(r"<P>\s*([A-Z][^<,]+),\s*([^<,]+?)\s*<BR>", page):
        # the votes' "Butler, D.D"; the indexes give his middle initial only from 2006
        first = "Dwight D." if (last, first) == ("Butler", "Dwight") else first
        given = first.split()[0]
        out.append((f"{last.strip('. ')}, {given if len(given.strip('.')) > 1 else first}".upper(), last, first))
    return out


def roster(year, chamber):
    """{spelling on a vote sheet: set of full names}"""
    keys = {}
    for full, last, first in index_names(year, chamber):
        plain_last = re.sub(r" (Jr|Sr|II|III)\.?$", "", last)
        for stem in {last, plain_last}:
            for tail in ("", first[0], "".join(x[0] for x in first.split()), first.split()[0]):
                keys.setdefault(re.sub(r"[^A-Z]", "", (stem + tail).upper()), set()).add(full)
    return keys


def match_names(members, keys):
    """Official spelling for each name read; None when a word is neither a name nor part of the stamp."""
    out = []
    for m in members:
        found = []
        for name in filter(None, (m["name"], m.get("again"))):
            read = re.sub(r"[^A-Z]", "", name)
            # the sheet's initial can differ from the index (Leeper, R / Bob Leeper), so the surname is also tried alone
            for form in {read, re.sub(r"[^A-Z]", "", re.sub(r"[,. ]+[A-Z]$", "", name))}:
                near = min((distance(form, k) for k in keys if abs(len(k) - len(form)) < 3), default=9)
                if near <= min(3, len(form) // 4):
                    found.append((near, -len(form), sorted(set().union(*(keys[k] for k in keys if distance(form, k) == near)))))
        if found:
            out.append({"name": m["name"], "who": min(found)[2], "response": m["response"]})
        elif not STAMP.search(re.sub(r"[^A-Z]", "", m["name"])):
            return None, f"unread name {m['name']}"
    # a shared surname printed without its initial is settled when the namesake is also on the sheet
    known = {m["who"][0] for m in out if len(m["who"]) == 1}
    for m in out:
        rest = [w for w in m["who"] if w not in known] if len(m["who"]) > 1 else m["who"]
        m["name"] = rest[0] if len(rest) == 1 else m["name"]
    names = [m["name"] for m in out]
    if len(set(names)) < len(names):
        return None, "repeated name"
    return [{"name": m["name"], "response": m["response"]} for m in out], ""


# House Journal ----
JOURNAL = {"2002": "jhouseky2002v5", "2003": "jhouseky2003v3", "2004": "jhouseky2004v4"}


def journal_entries(year, pages):
    """Appendix entries of our bills, as text. The entries are cached; the full text (3-4 MB) is not kept."""
    # the cached entries cover one bill list, so another folder (output_missing) gets its own file
    file = CACHE / "journals" / f"{year}_house_votes{OUT.name.removeprefix('output')}.json"
    if not file.exists():
        item = JOURNAL[year]
        text_file = fetch(f"https://archive.org/download/{item}/{item}_djvu.txt", CACHE / "journals" / f"{item}.txt")
        lines = text_file.read_text("utf-8").split("\n")
        lines = [x for x in lines if not re.search(r"ROLL CALL VOTES|JOURNAL OF THE HOUSE|^\W*\d{4}\W*Regular Session\W*$|^\W*\d{4}\W*$", x)]
        text = re.sub(r"\s+", " ", " ".join(lines))
        head = r"\b([HS](?:B|CR|JR|R)) ?(\d+) ((?:(?!Yeas).){1,90}?)\((\w{3})\w*\.? (\d+)\)\W*Yeas"
        starts = list(re.finditer(head, text))
        entries = []
        for i, m in enumerate(starts):
            kind = {"HB": "HB", "SB": "SB", "HCR": "HC", "SCR": "SC"}.get(m[1])
            if kind and f"{kind}{m[2]}" in pages:
                end = starts[i + 1].start() if i + 1 < len(starts) else m.end() + 3000
                entries.append({"page": f"{kind}{m[2]}", "motion": m[3].strip(), "day": f"{m[4]} {m[5]}", "text": text[m.end() - 4 : min(end, m.end() + 3500)]})
        file.write_text(json.dumps(entries, indent=1, ensure_ascii=False))
        text_file.unlink()
    return json.loads(file.read_text())


def plain(x):
    """Letters only, with the scan's usual confusions (rn / m) made equal."""
    return re.sub(r"[^A-Z]", "", x.upper()).replace("RN", "M")


def journal_members(text, people):
    """Yea and Nay lists of one entry; None when any name does not fit exactly one member."""
    body = re.split(r"Modification", text)[0]
    m = re.match(r"Yeas\W*(\w+?)\W*[-—–~]+\s*(.*?)\.? ?\bNays\W*(\w+)(?:\W*[-—–~]+\s*(.*))?", body)
    if not m:
        return None, "entry not read"
    keys = {who: (plain(re.sub(r" (Jr|Sr|II|III)\.?$", "", last)), "".join(x[0] for x in first.split() if x[0].isalpha())) for who, last, first in people}
    found, unread = [], []
    for response, names in (("Yea", m[2]), ("Nay", m[4] or "")):
        # the scan drops some commas: "D Butler D.D Butler"
        names = re.sub(r"(?<=[a-z]) (?=(?:[A-Z]\.?){1,2} [A-Z][a-z])", ", ", names)
        for name in re.split("[,;]", names):
            name = re.sub(r"[^A-Za-z.' -]", "", name)
            # specks at the end of a list read as stray points and small letters
            name = re.sub(r"(?<=[a-z]{2})\.[ .a-z]*$", "", name).strip(" .'-")
            if len(plain(name)) < 2:
                continue
            parts = re.match(r"((?:[A-Z]\.? ?){1,2}(?= ?[A-Z][a-z]))?(.*)$", name)
            initials, last = re.sub(r"[^A-Z]", "", parts[1] or ""), plain(parts[2])
            same = [w for w, (l, i) in keys.items() if l == last]
            if initials:
                same = [w for w in same if keys[w][1] == initials] or [w for w in same if keys[w][1][0] == initials[0]]
            found.append({"read": name, "last": last, "initials": initials, "who": same[0] if len(same) == 1 else None, "response": response})
            if len(same) > 1:
                return None, f"{name} fits {len(same)} members"
    taken = {f["who"] for f in found}
    for f in found:
        if not f["who"]:
            fits = [w for w, (l, i) in keys.items() if w not in taken and distance(f["last"], l) <= max(1, len(l) // 4) and (not f["initials"] or i[0] == f["initials"][0])]
            if len(fits) != 1:
                return None, f"{f['read']} fits {len(fits)} members"
            f["who"] = fits[0]
            unread.append(f"{f['read']} = {fits[0]}")
    names = [f["who"] for f in found]
    if len(set(names)) < len(names):
        return None, "repeated name"
    return [{"name": f["who"], "response": f["response"]} for f in found], "; ".join(unread)


# Download ----
bills = list(csv.DictReader(open(OUT / "KY_bills_to_process.csv")))
for b in bills:
    b["session"], b["page"] = b["year"][2:] + "RS", page_id(b["bill_num"])
    b["url"] = f"{RECORD}/{b['session']}/{b['page']}.htm"
    b["html"] = fetch(b["url"], CACHE / "html" / f"{b['uuid']}.html")
    b["sheets"] = []
    if b["html"] and "vote_history.pdf" in b["html"].read_text("latin-1"):
        # resolutions' sheets sit under hcr43, not HC43
        folder = b["bill_num"].lower() if "R" in b["bill_num"] else b["page"]
        pdf = fetch(f"{RECORD}/{b['session'].lower()}/{folder}/vote_history.pdf", CACHE / "votes" / f"{b['uuid']}.pdf")
        parsed = CACHE / "votes" / f"{b['uuid']}.json"
        if pdf and not parsed.exists():
            parsed.write_text(json.dumps(read_sheets(str(pdf)), indent=1))
        if pdf:
            b["sheets"] = json.loads(parsed.read_text())


# Build output ----
def write(x, folder, name):
    path = OUT / folder / f"{name}.json"
    path.parent.mkdir(exist_ok=True)
    path.write_text(json.dumps(x, indent=2, ensure_ascii=False))


def title_words(x):
    return set(re.findall(r"[a-z]{4,}", x.lower()))


def printed_tally(sheet):
    t = sheet["text"]
    if sheet["chamber"] == "H":
        m = re.search(r"YEAS\W+(\d+).{0,60}?NAYS\W+(\d+)", t)
    else:
        m = re.search(r"YEA\W+(\d+)\D.*?NAY\W+(\d+)", t)
    return (int(m[1]), int(m[2])) if m else None


NOTES = {"KY2002H611": "closing of public offices on election day: borderline topic"}
log = []
for b in bills:
    row = {"uuid": b["uuid"], "found": "TRUE" if b["html"] else "FALSE", "same_bill": "NA", "page_title": "", "status": "", "sponsors": 0, "actions": 0, "votes": 0, "member_votes": 0, "note": ""}
    log.append(row)
    if not b["html"]:
        continue
    title, summary, sponsors, actions = parse_page(b["html"].read_text("latin-1"), b["year"], b["bill_num"][0])
    row["page_title"] = title
    surname = re.sub(r" (jr|sr|ii|iii)\b|\.", "", b["sponsor"].split(",")[0]).strip().upper()
    if b["title"]:
        same = title_words(title) == title_words(b["title"]) and any(x.startswith(surname) for x in sponsors)
    else:
        mine = title_words(title)
        same = len(mine & title_words(b["text_start"])) >= 0.5 * len(mine)
    if not same:
        row["note"] = "title or sponsor differs from our record"
        continue
    row["same_bill"] = "TRUE"

    votes, notes = parse_tallies(actions), []
    for sheet in b["sheets"]:
        if "members" not in sheet:
            notes.append(f"sheet {sheet['page']}: {sheet['error']}")
            continue
        number = re.sub(r"\D", "", b["bill_num"])
        tallies = {(v["yeas"], v["nays"]) for v in votes if (v["chamber"], v["date"]) == (sheet["chamber"], sheet["date"])} | {printed_tally(sheet)}
        for reading in sheet["readings"]:
            members, why = match_names(reading, roster(b["year"], sheet["chamber"]))
            if members and tuple(sum(m["response"] == r for m in members) for r in ("Yea", "Nay")) in tallies:
                break
        if not re.search(rf"\b0*{int(number)}\b", sheet["text"]) and not title_words(title) <= title_words(sheet["text"]):
            members, why = None, "bill number not read on the sheet"
        if not members:
            notes.append(f"sheet {sheet['page']}: {why}")
            continue
        count = Counter(m["response"] for m in members)
        mine, printed = (count["Yea"], count["Nay"]), printed_tally(sheet)
        motion = re.search(r"Motion to\W*(.*?)\s*(?:AN ACT|BillType|PASS \d)", sheet["text"])
        motion = re.sub(r"\W*NAY\W*\d*$", "", motion[1]).strip(" |[") if motion else ""
        passage = [v for v in votes if (v["chamber"], v["date"], v["yeas"], v["nays"]) == (sheet["chamber"], sheet["date"], *mine) and not v["roll_call"]]
        if passage and not re.match(r"(?!PASS|CONCUR)\S", motion):
            passage[0] |= {"roll_call": members, "other": count["NV"]}
        elif printed == mine and motion:
            votes.append({"chamber": sheet["chamber"], "date": sheet["date"], "description": f"Motion to {motion}", "yeas": mine[0], "nays": mine[1], "other": count["NV"], "roll_call": members})
        else:
            notes.append(f"sheet {sheet['page']}: list {mine[0]}-{mine[1]}, printed tally {printed}, no such vote in the history")

    if b["year"] in JOURNAL:
        pages = {x["page"] for x in bills if x["year"] == b["year"]}
        people = index_names(b["year"], "H")
        for v in (v for v in votes if v["chamber"] == "H"):
            day = datetime.fromisoformat(v["date"]).strftime("%b %-d")
            entries = [e for e in journal_entries(b["year"], pages) if (e["page"], e["day"]) == (b["page"], day)]
            fitting, whys = [], []
            for e in entries:
                members, why = journal_members(e["text"], people)
                count = Counter(m["response"] for m in members or [])
                if members and (count["Yea"], count["Nay"]) == (v["yeas"], v["nays"]):
                    fitting.append((e, members, why))
                whys.append(why or f"{e['motion']}: list {count['Yea']}-{count['Nay']}")
            passage = [x for x in fitting if re.search(r"Pass", x[0]["motion"])]
            if len(fitting) == 1 or len(passage) == 1:
                entry, v["roll_call"], read = (passage or fitting)[0]
                if read:
                    notes.append(f"H {v['date']} spelling read as: {read}")
                later = re.search(r"(?i)Modifications?\W*(.*?)\s*(?:\d* *APPENDIX|$)", entry["text"])
                if later:
                    notes.append(f"H {v['date']} later modifications, not applied: {later[1]}")
            else:
                notes.append(f"H {v['date']} {v['yeas']}-{v['nays']} no journal list: {' / '.join(whys) or 'no entry'}")

    status = status_of(actions)
    covered = "member" if int(b["year"]) >= 2006 or (votes and all(v["roll_call"] for v in votes)) else "tally"
    ids = {"uuid": b["uuid"], "state": "KY", "session": f"{b['year']} Regular Session", "state_bill_id": b["page"]}
    write(ids | {"title": title, "description": summary or title, "status": status, "state_url": b["url"], "votes_covered": covered}, "bill_metadata", b["uuid"])
    label = {"H": "House: ", "S": "Senate: ", None: ""}
    write(ids | {"history": [{"date": a["date"], "action": label[a["chamber"]] + a["text"]} for a in actions]}, "bill_history", b["uuid"])
    write(ids | {"sponsors": [{"sponsor_name": x, "sponsor_type": "cosponsor" if i else "sponsor"} for i, x in enumerate(sponsors)]}, "sponsors", b["uuid"])
    votes.sort(key=lambda v: v["date"])
    for i, v in enumerate(votes, 1):
        write(ids | v, "votes", f"{b['uuid']}_{v['date'].replace('-', '')}_{i}")
    row |= {"status": status, "sponsors": len(sponsors), "actions": len(actions), "votes": len(votes),
            "member_votes": sum(bool(v["roll_call"]) for v in votes), "note": "; ".join(notes + [x for u, x in NOTES.items() if u == b["uuid"]])}

with open(OUT / "KY_scrape_log.csv", "w", newline="") as f:
    writer = csv.DictWriter(f, log[0].keys())
    writer.writeheader()
    writer.writerows(log)
print(f"{sum(r['same_bill'] == 'TRUE' for r in log)} of {len(log)} bills; {sum(r['votes'] for r in log)} votes, {sum(r['member_votes'] for r in log)} with members")
