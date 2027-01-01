##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape RI bills (metadata, history, sponsors, votes), 2001-2024
## Date: December 2026
## Author: Joe Loffredo
##################################################

# 2007 on: status reports at status.rilegislature.gov. 2003-2006: BillStatus PDFs. 2001-2002: bill text pages and
# the Public Laws lists. Votes, 2003 on: the House and Senate roll-call databases, read for every session day.
# The Senate database shows votes before 2009 under the 2009 roster, so those keep their tally and no member list.
# The 2003 PDFs are scans, read with tesseract; the others need pdftotext.
# Downloads are cached in RI/intermediate, so a rerun only fetches what is missing.
# Usage (from the repo root): python3 RI/code/scrape_bills.py

import csv, html, json, os, re, subprocess, time, urllib.parse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from datetime import date, datetime, timedelta

import requests

# BILL_FOLDER=RI/output_missing runs the bill list in that folder and writes there
OUT = os.environ.get("BILL_FOLDER", "RI/output")
CACHE = "RI/intermediate"
WEB = "https://webserver.rilegislature.gov"
STATUS = "https://status.rilegislature.gov/bill_history_report.aspx"
FOLDERS = ["bill_metadata", "bill_history", "sponsors", "votes"]
for folder in FOLDERS:
    os.makedirs(f"{OUT}/{folder}", exist_ok=True)

last_request = {}
session = requests.Session()
session.headers["User-Agent"] = "Mozilla/5.0"


# Fetching ------------------------------------------------------------------
def fetch(url, name, good, data=None, gap=0.55, binary=False):
    """Cached download; `good` is text the right page must contain. Returns None for a 404."""
    path = f"{CACHE}/{name}"
    os.makedirs(os.path.dirname(path), exist_ok=True)
    if os.path.exists(path):
        return path if binary else decode(open(path, "rb").read())
    host = urllib.parse.urlparse(url).netloc
    for attempt in range(5):
        time.sleep(max(0, last_request.get(host, 0) + gap - time.time()))
        try:
            r = session.request("POST" if data else "GET", url, data=data, timeout=90)
            last_request[host] = time.time()
            if r.status_code == 404:
                return None
            if r.status_code in (403, 429):
                raise RuntimeError(f"refused ({r.status_code}): {url}")
            if r.status_code == 200 and good.encode() in r.content:
                with open(path + ".tmp", "wb") as f:
                    f.write(r.content)
                os.replace(path + ".tmp", path)
                return path if binary else decode(r.content)
            error = f"unexpected page, status {r.status_code}"
        except requests.RequestException as e:
            last_request[host] = time.time()
            error = e
        time.sleep(5 * 2**attempt)
    raise RuntimeError(f"failed ({error}): {url}")


def decode(content):
    try:
        return content.decode("utf-8")
    except UnicodeDecodeError:
        return content.decode("cp1252", errors="replace")


def squish(x):
    return re.sub(r"\s+", " ", x.replace("\xa0", " ")).strip()


def strip_tags(x):
    return squish(html.unescape(re.sub(r"<[^>]+>", " ", x)))


# Votes ---------------------------------------------------------------------
def day_votes(chamber, day):
    page = fetch(
        f"{WEB}/{chamber}Votes/votes.asp", f"votes/{chamber}_{day:%Y%m%d}.html", "Floor Votes for",
        {"votedate": f"{day.month}/{day.day}/{day.year}"},
    )
    votes = []
    for block in re.split(r'<div class="vote"', page)[1:]:
        head = re.search(r"<pre[^>]*>(.*?)</pre>", block, re.S).group(1)
        lines = [strip_tags(x) for x in re.split(r"<br\s*/?>", head)]
        tally = [int(re.search(rf"{k}\s*-\s*(\d+)", block).group(1)) for k in ("YEAS", "NAYS", "NOT VOTING")]
        votes.append({
            "chamber": chamber, "day": day, "lines": [x for x in lines if x],
            "yeas": tally[0], "nays": tally[1], "other": tally[2],
            "id": int(re.search(r"votereport\.asp\?id=(\d+)", block).group(1)),
        })
    return votes


def year_votes(chamber, year, extra_days):
    """Every vote of a session by day. The index page lists House days from 2003 but Senate days only from 2016, so
    the Senate starts from the House's days and the floor dates in our bills' histories; a jump in the vote ids
    between two days sends the days between them to be read too."""
    days = set(extra_days)
    for c in {chamber, "H"}:
        index = fetch(f"{WEB}/{c}Votes/", f"votes/{c}_index.html", "votedate")
        listed = {datetime.strptime(d, "%m/%d/%Y").date() for d in re.findall(r"<option>\s*([\d/]+)", index)}
        days |= {d for d in listed if d.year == year}
    votes = {d: day_votes(chamber, d) for d in sorted(days)}
    checked = set()
    while True:
        found = [(d, min(v["id"] for v in votes[d]), max(v["id"] for v in votes[d])) for d in sorted(votes) if votes[d]]
        found = [(date(year, 1, 1), None, found[0][1] - 1)] + found
        gaps = [(d1, d2) for (d1, _, top), (d2, low, _) in zip(found, found[1:]) if low > top + 1 and (d1, d2) not in checked]
        if not gaps:
            break
        for d1, d2 in gaps:
            checked.add((d1, d2))
            for i in range(1, (d2 - d1).days):
                day = d1 + timedelta(i)
                if day not in votes:
                    votes[day] = day_votes(chamber, day)
    ids = sorted(v["id"] for day in votes.values() for v in day)
    print(year, chamber, len(ids), "votes;", ids[-1] - ids[0] + 1 - len(ids), "ids missing", flush=True)
    return {(chamber, d): v for d, v in votes.items() if v}


MARKS = {"Y": "Yea", "N": "Nay", "NV": "NV", "A": "Absent", "E": "Excused"}


def vote_bills(vote, year):
    """Bills named in a vote's heading, e.g. `07H 5037 SUB A`, `2005S 0191`, as (chamber, number)."""
    found = re.findall(r"(?<![\w.])(?:20)?([\dO]\d)\s*-*\s*([HS])[\s-]*0*(\d{1,4})(?!\d)", " ; ".join(vote["lines"]))
    return {(c, int(n)) for y, c, n in found if int(y.replace("O", "0")) == year % 100}


def member_votes(vote):
    if vote["chamber"] == "S" and vote["day"].year < 2009:
        return []
    page = fetch(
        f"{WEB}/{vote['chamber']}Votes/votereport.asp?id={vote['id']}",
        f"rollcalls/{vote['chamber']}_{vote['id']}.html", "NOT VOTING",
    )
    rows = re.findall(r"display: inline-block;\">\s*([A-Za-z]{1,2})\s*</span>(?:&nbsp;|\s)*([^<]+)", page)
    roll = [{"name": clean_name(n), "response": MARKS.get(m.upper(), m)} for m, n in rows if n.strip()]
    roll = name_presiding(roll, vote)
    counts = Counter(x["response"] for x in roll)
    printed = [int(re.search(rf"{k}\s*-\s*(\d+)", page).group(1)) for k in ("YEAS", "NAYS")]
    ok = (
        printed == [vote["yeas"], vote["nays"]] == [counts["Yea"], counts["Nay"]]
        and set(counts) <= set(MARKS.values())
        and len({x["name"] for x in roll}) == len(roll)
    )
    return roll if ok else []


def name_presiding(roll, vote):
    """The presiding officer is listed by title. Gordon Fox is missing from every House list through 2013 and was
    Speaker from 2010, so the title is his; William Murphy, Speaker before him, is listed by name. Before 2011 the two
    could be switched, so they are named only when they voted alike."""
    year = vote["day"].year
    title = next((x for x in roll if re.match(r"^MR\.? (SPEAKER|PRESIDENT)$", x["name"], re.I)), None)
    if title is None:
        return roll
    title["name"] = title["name"].upper()
    murphy = next((x for x in roll if x["name"] == "MURPHY"), None)
    if vote["chamber"] == "H" and year <= 2013:
        if murphy is None or murphy["response"] == title["response"]:
            title["name"] = "FOX, GORDON"
        else:
            murphy["name"] = "NOT IDENTIFIED"
    elif year in (2023, 2024):
        title["name"] = "SHEKARCHI, K" if vote["chamber"] == "H" else "RUGGERIO, DOMINICK"
    return roll


def clean_name(x):
    x = squish(html.unescape(x)).replace("`", "'").strip(" .,")
    if re.match(r"^MR\b", x, re.I):
        return x
    m = re.match(r"^(.+?),?\s+([A-Z])\.?(?:\s*[A-Z]\.?)?$", x)  # "SMITH J"
    if m:
        return f"{m.group(1).strip(',')}, {m.group(2)}"
    m = re.match(r"^([A-Z]{1,2}|[A-Z]\.\s?(?:[A-Z]\.)?)\s+([A-Z][\w'-]+.*)$", x)  # "WH Murphy"
    return f"{m.group(2)}, {m.group(1)[0]}" if m else x


# Status reports ------------------------------------------------------------
PDF_FILES = {
    2003: ["H5000-5300", "H5301-5600", "H5601-5900", "H5901-6200", "H6201-6500", "H6501-6617", "S1-300", "S301-600", "S601-900", "S901-1207"],
    2004: [],
    2005: ["H5000", "H5300", "H5600", "H5900", "H6200", "H6500", "S1", "S300", "S600", "S900", "S1200"],
    2006: ["H6700", "H7000", "H7300", "H7600", "H7900", "H8200", "S2001", "S2301", "S2601", "S2901", "S3201"],
}
HEADING = re.compile(r"^(House|Senate)\s+(Bill|Resolution)\s+No\.\s+(\d+)(.*)$")


def parse_reports(text):
    """Split a status report into bills: {(chamber, number): {...}}. The PDFs and the web pages share one layout."""
    bills, bill, part = {}, None, None
    for raw in text.replace("\f", "\n").split("\n"):
        line = squish(raw)
        if not line or re.match(r"^(\d{4} (HOUSE|SENATE) NUMERICAL|Conditions?:|Page \d+)", line):
            continue
        if line.startswith(("Total Bills", "Legislative Data Systems")):
            break
        m = HEADING.match(line)
        if m:
            bill = {"kind": m.group(2), "version": squish(m.group(4)), "by": "", "title": "", "notes": [], "history": []}
            bills[(m.group(1)[0], int(m.group(3)))] = bill
            part = "head"
        elif bill is None:
            continue
        elif re.match(r"^\d\d/\d\d/\d{4} ", line):
            bill["history"].append([datetime.strptime(line[:10], "%m/%d/%Y").date(), line[11:]])
            part = "history"
        elif part == "history":
            bill["history"][-1][1] += " " + line
        elif re.match(r"^BY\b", line):
            bill["by"], part = line[2:].strip(), "by"
        elif line.startswith("ENTITLED,"):
            bill["title"], part = line[9:].strip(), "title"
        elif re.match(r"^\{LC", line):
            part = "lc"
        elif part in ("by", "title"):
            bill[part] += " " + line
        else:
            bill["notes"].append(line)
    return bills


def ocr(path):
    text_file = path[:-4] + ".txt"
    if not os.path.exists(text_file):
        pages = int(re.search(r"Pages:\s+(\d+)", subprocess.run(["pdfinfo", path], capture_output=True, text=True, check=True).stdout).group(1))

        def read(n):
            image = subprocess.run(["pdftoppm", "-r", "300", "-gray", "-f", str(n), "-l", str(n), path], capture_output=True, check=True).stdout
            return subprocess.run(["tesseract", "-", "-", "--psm", "6"], input=image, capture_output=True, check=True).stdout.decode()

        with ThreadPoolExecutor(4) as pool:
            text = "\n".join(pool.map(read, range(1, pages + 1)))
        with open(text_file, "w") as f:
            f.write(text)
    return re.sub(r"(?m)^\s*\d{1,3}\s*$", "", open(text_file).read())  # page numbers


def status_report(year, chamber, number):
    if year >= 2007:
        url = f"{STATUS}?year={year}&bills={number}"
        page = fetch(url, f"status/{year}_{chamber}{number}.html", "Total Bills", gap=1.05)
        text = html.unescape(re.sub(r"<[^>]+>", " ", re.sub(r"</div>|<br\s*/?>", "\n", page[page.index('id="lblBills"'):])))
        return parse_reports(text).get((chamber, number)), url
    for name in PDF_FILES[year]:
        low, high = (re.findall(r"\d+", name) + [None])[:2]
        if name[0] != chamber or (high and not int(low) <= number <= int(high)):
            continue
        url = f"{WEB}/Billstatus{year % 100:02d}/{name}.PDF"
        key = (year, name)
        if key not in pdf_bills:
            path = fetch(url, f"status/{year}_{name}.pdf", "%PDF", binary=True)
            pdf_bills[key] = parse_reports(ocr(path) if year == 2003 else subprocess.run(["pdftotext", "-layout", path, "-"], capture_output=True, text=True, check=True).stdout)
        if (chamber, number) in pdf_bills[key]:
            return pdf_bills[key][(chamber, number)], url
    return None, None


pdf_bills = {}


# 2001-2002 -----------------------------------------------------------------
def public_laws(year):
    """Bill -> (chapter, date) from the Law Revision Office's list of every law of the year."""
    page = fetch(f"{WEB}/Lawrevision/plshort/pl{year}nu.htm", f"laws/{year}.html", "PUBLIC LAWS LIST")
    text = strip_tags(re.sub(r"<style.*?</style>|<!--.*?-->", "", page, flags=re.S))
    starts = list(re.finditer(r"(?<!\d)(\d{3}) ([HS]) ?(\d{4})(?!\d)", text))
    laws = {}
    for m, following in zip(starts, starts[1:] + [None]):
        dates = re.findall(r"\b(\d{1,2}/\d{1,2}/\d{2})\b", text[m.end():following.start() if following else None])
        laws[(m.group(2), int(m.group(3)))] = (int(m.group(1)), datetime.strptime(dates[-1], "%m/%d/%y").date() if dates else None)
    return laws


def bill_text_page(year, chamber, number):
    body, folder = ("House", "H") if chamber == "H" else ("Senate", "S")
    url = f"{WEB}/BillText{year % 100:02d}/{body}Text{year % 100:02d}/{folder}{number:04d}.htm"
    page = fetch(url, f"text/{year}_{chamber}{number:04d}.html", "GENERAL ASSEMBLY")
    if page is None:
        return None, url
    text = strip_tags(re.sub(r"<style.*?</style>", "", page, flags=re.S))
    return text, url


def old_report(year, chamber, number):
    text, url = bill_text_page(year, chamber, number)
    if text is None:
        return None, url
    m = re.search(
        r"_{5,}\s*(.*?)\s*Introduced By\s*:\s*(.*?)\s*Date Introduced\s*:\s*(\w+ \d+, \d{4})\s*Referred To\s*:\s*(.*?)\s*(?:It is enacted|RESOLVED|WHEREAS|\d-\d|SECTION)",
        text, re.S,
    )
    if not m:
        raise RuntimeError(f"bill text not parsed: {url}")
    title, by, introduced, committee = m.groups()
    title = title.replace("~", "-")
    title = re.sub(r"\b(A N A C T|A N A C T)\b", "AN ACT", title)
    title = re.sub(r"J O I N T R E S O L U T I O N", "JOINT RESOLUTION", title)
    title = re.sub(r"(H O U S E|S E N A T E) R E S O L U T I O N", lambda x: x.group(1).replace(" ", "") + " RESOLUTION", title)
    by = re.sub(r"^(Representatives?|Senators?)\s+", "", by)
    names = [squish(x) for x in re.split(r",\s*and\s+|,|\s+and\s+", by) if squish(x)]
    if len(names) == 1 and len(names[0].split()) > 1 and not re.match(r"^[A-Z]{1,2} ", names[0]):
        first, *_, last = names[0].split()
        names = [f"{last}, {first}"]
    day = datetime.strptime(introduced, "%B %d, %Y").date()
    return {
        "kind": "Resolution" if "RESOLUTION" in title[:20] else "Bill", "version": "", "names": names, "title": title, "notes": [],
        "history": [[day, f"Introduced, referred to {committee}"]], "text": text,
    }, url


# One bill ------------------------------------------------------------------
def action_chamber(action, here):
    """RI actions name the chamber only for floor steps; committee steps happen where the bill last was."""
    m = re.match(r"^(House|Senate)\b", action)
    if m:
        return m.group(1)[0], here
    m = re.search(r"(?:referred to|transferred to|Placed on)(?: the)? (House|Senate)\b", action, re.I)
    if m:
        return m.group(1)[0], m.group(1)[0]
    return here, here


FLOOR = re.compile(r"^(House|Senate) (read and passed|passed)|overrid|sustains? the action|defeated", re.I)
PASSED = re.compile(r"^(House|Senate) (read and passed|passed)|overrid|sustains? the action", re.I)
LAW = re.compile(r"signed by governor|effective without governor|notwithstanding governor|became law|public laws of", re.I)


def final_status(bill):
    actions = [a for _, a in bill["history"]]
    if any(LAW.search(a) for a in actions):
        return "Enacted: " + next(a for a in actions if LAW.search(a))
    if any(re.search("veto", a, re.I) for a in actions):
        return "Vetoed"
    passed = {a[0] for a in actions if PASSED.search(a)}
    if bill["kind"] == "Resolution" and passed and (len(passed) == 2 or "JOINT" not in bill["title"][:20]):
        return "Enacted: adopted by " + ("both chambers" if len(passed) == 2 else "its chamber")
    return actions[-1]


def split_names(by):
    by = re.sub(r"\(.*?\)", " ", by)
    names, parts = [], [squish(x) for x in by.split(",")]
    for x in parts:
        if re.fullmatch(r"([A-Z]\.?\s*){1,2}", x) and names:  # "Paiva Weed, M."
            names[-1] += f", {x[0]}"
        elif x:
            names.append(x)
    return names


def write(folder, name, record):
    path = f"{OUT}/{folder}/{name}.json"
    with open(path + ".tmp", "w") as f:
        json.dump(record, f, indent=2, ensure_ascii=False)
    os.replace(path + ".tmp", path)


def words(x):
    stop = {"relating", "elections", "election", "state", "rhode", "island", "resolution", "joint", "laws", "general"}
    return {w[:6] for w in re.findall(r"[a-z]{4,}", x.lower())} - {s[:6] for s in stop}


def our_title(row):
    if row["title"]:
        return row["title"]
    text = re.sub(r"<[^>]+>", " ", row["text_start"])
    text = re.sub(r"\b(?:[A-Z] ){3,}", " ", text)
    return squish(re.split(r"Introduced By|SECTION 1|Representatives? |Senators? |RESOLVED|WHEREAS", text)[0])


def same_text(row, text):
    """Share of five-word runs in our copy of the text that are also on the page."""
    ours = re.sub(r"<[^>]+>", " ", open(row["text_file"], encoding="utf-8", errors="replace").read())
    runs = lambda x: {tuple(w[i:i + 5]) for w in [re.findall(r"[a-z]{3,}", x.lower())] for i in range(len(w) - 4)}
    a, b = runs(ours), runs(text)
    return len(a & b) / max(1, min(len(a), len(b)))


def bill_key(row):
    """Session year, chamber, number. Some rows carry the second year of the legislature; the text has the real one."""
    chamber = "H" if row["bill_num"].startswith("H") else "S"
    m = re.search(r"\b(20\d\d)\s*-+\s*[HS]\s*0*(\d+)", row["text_start"][:80])
    return int(m.group(1)) if m else int(row["year"]), chamber, int(re.sub(r"\D", "", row["bill_num"]))


def scrape_bill(row, report, days, laws):
    year, chamber, number = bill_key(row)
    entry = {"uuid": row["uuid"], "found": "FALSE", "same_bill": "", "note": ""}
    if year != int(row["year"]):
        entry["note"] = f"{year} bill, listed here under {row['year']}"
    bill, url = report
    if bill is None:
        return entry
    entry["found"] = "TRUE"

    title = bill["title"]
    cut = re.search(r"\s\((?=[^()]*(?:\([^()]*\)[^()]*)*\)?$)", title)
    short = title[:cut.start()] if cut and year >= 2003 else title
    a, b = words(short), words(our_title(row))
    share = len(a & b) / len(b) if b else None
    if year < 2003:
        share = same_text(row, bill["text"])
    entry["page_title"] = short
    entry["title_share"] = "" if share is None else round(share, 2)
    entry["same_bill"] = "TRUE"

    names = bill["names"] if year < 2003 else split_names(bill["by"])
    if year == 2003:  # the bill's own text page has the sponsors and title without reading errors
        try:
            names, short = [(r := old_report(year, chamber, number)[0])["names"], r["title"]]
        except (RuntimeError, TypeError) as e:
            entry["note"] = f"sponsors and title read from a scan ({e})"
    sponsors = [{"sponsor_name": clean_name(x), "sponsor_type": "cosponsor" if i else "sponsor"} for i, x in enumerate(names)]
    if year < 2003:
        law = laws[year].get((chamber, number))
        if law:
            bill["history"].append([law[1], f"Public Laws of {year}, chapter {law[0]}"])
    here, history, floor = chamber, [], []
    for day, action in bill["history"]:
        where, here = action_chamber(action, here)
        history.append({"date": str(day), "action": ("" if LAW.search(action) or "Governor" in action else {"H": "House: ", "S": "Senate: "}[where]) + re.sub(r"^(House|Senate) (?=read|passed|voted|held|resolution)", "", action)})
        if FLOOR.search(action):
            floor.append((where, day))
    status = final_status(bill) if year > 2002 or law else "Not enacted; last action not published online"

    votes, missing = [], []
    if year >= 2003:
        for (c, day), listed in days[year].items():
            votes += [v for v in listed if (chamber, number) in vote_bills(v, year)]
        for c, day in floor:
            if any(v["chamber"] == c and v["day"] == day for v in votes):
                continue
            consent = [v for v in days[year].get((c, day), []) if re.search("CONSENT CAL", " ".join(v["lines"])) and not vote_bills(v, year)]
            on_consent = any("Consent Calendar" in a and d <= day and a_ch == c for d, a in bill["history"] for a_ch in [re.search("House|Senate", a + " House").group(0)[0]])
            if on_consent and len(consent) == 1:
                votes.append(consent[0])
            else:
                missing.append(f"{c} {day}")
    # a count below half the chamber is a test of the board, not a roll call; an identical repeat is one vote entered twice
    votes = [v for v in votes if v["yeas"] + v["nays"] > (37 if v["chamber"] == "H" else 18)]
    votes.sort(key=lambda v: (v["day"], v["chamber"], v["id"]))

    unique = {}
    for v in votes:
        unique.setdefault((v["chamber"], v["day"], *v["lines"], v["yeas"], v["nays"], v["other"], str(member_votes(v))), v)
    votes = list(unique.values())

    senate_floor = chamber == "S" or any(c == "S" for c, _ in floor)
    covered = "none" if year < 2003 or (missing and not votes) else "tally" if year < 2009 and senate_floor else "member"
    if missing:
        entry["note"] = "; ".join(filter(None, [entry["note"], "no roll call listed for passage: " + ", ".join(missing)]))
    ids = {"uuid": row["uuid"], "state": "RI", "session": f"{year} session", "state_bill_id": f"{chamber}{number}"}
    write("bill_metadata", row["uuid"], ids | {"title": short, "description": title, "status": status, "state_url": url, "votes_covered": covered})
    write("bill_history", row["uuid"], ids | {"history": history})
    write("sponsors", row["uuid"], ids | {"sponsors": sponsors})
    with_members = 0
    for n, v in enumerate(votes, 1):
        roll = member_votes(v)
        with_members += bool(roll)
        write("votes", f"{row['uuid']}_{v['day']:%Y%m%d}_{n}", ids | {
            "chamber": v["chamber"], "date": str(v["day"]), "description": "; ".join(v["lines"]),
            "yeas": v["yeas"], "nays": v["nays"], "other": v["other"], "roll_call": roll,
        })
    return entry | {"status": status, "sponsors": len(sponsors), "actions": len(history), "votes": len(votes), "member_votes": with_members}


# Run -----------------------------------------------------------------------
if __name__ == "__main__":
    rows = list(csv.DictReader(open(f"{OUT}/RI_bills_to_process.csv", encoding="utf-8")))
    reports = {}
    for row in rows:
        year, chamber, number = bill_key(row)
        try:
            reports[row["uuid"]] = old_report(year, chamber, number) if year < 2003 else status_report(year, chamber, number)
        except (RuntimeError, subprocess.CalledProcessError) as e:
            reports[row["uuid"]] = e
    print("status reports read", flush=True)

    days = {}
    for year in sorted({bill_key(row)[0] for row in rows} - {2001, 2002}):
        histories = [r[0]["history"] for row in rows if isinstance(r := reports[row["uuid"]], tuple) and r[0] and bill_key(row)[0] == year]
        days[year] = {}
        for chamber in "HS":
            floor = {d for h in histories for d, a in h if FLOOR.search(a) and {"H": "House", "S": "Senate"}[chamber] in a}
            days[year] |= year_votes(chamber, year, floor)
    laws = {year: public_laws(year) for year in (2001, 2002)}

    log = []
    for row in rows:
        if isinstance(reports[row["uuid"]], Exception):
            print(row["uuid"], "failed:", reports[row["uuid"]], flush=True)
            log.append({"uuid": row["uuid"], "found": "", "note": str(reports[row["uuid"]])})
            continue
        log.append(scrape_bill(row, reports[row["uuid"]], days, laws))
    twins = Counter((row["term"], re.sub(r"\D", "", row["bill_num"]), row["bill_num"][0]) for row in rows)
    for row, entry in zip(rows, log):
        key = (row["term"], re.sub(r"\D", "", row["bill_num"]), row["bill_num"][0])
        if twins[key] > 1:
            others = [r["uuid"] for r in rows if r is not row and (r["term"], re.sub(r"\D", "", r["bill_num"]), r["bill_num"][0]) == key]
            entry["note"] = "; ".join(filter(None, [entry["note"], "twin: " + ", ".join(others)]))
    fields = ["uuid", "found", "same_bill", "page_title", "title_share", "status", "sponsors", "actions", "votes", "member_votes", "note"]
    with open(f"{OUT}/RI_scrape_log.csv", "w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(f, fields, restval="")
        writer.writeheader()
        writer.writerows(log)
    print(sum(x["found"] == "TRUE" for x in log), "of", len(rows), "bills scraped")
