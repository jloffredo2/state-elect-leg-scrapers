##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape LA bills (metadata, history, sponsors, votes), 2001-2009
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Bill pages and vote sheets come from legis.la.gov. Vote sheets start in 2005; members' votes for 2001-2004 come from
# the House and Senate journals. Downloads are cached in LA/intermediate, so a rerun only fetches what is missing.
# Needs pdftotext (poppler). Usage (from the repo root): python3 LA/code/scrape_bills.py

import csv
import html
import json
import re
import subprocess
import time
import urllib.parse
from datetime import date, timedelta
from pathlib import Path

CACHE = Path("LA/intermediate")
OUT = Path("LA/output")
LEGIS = "https://legis.la.gov/legis/"
KINDS = {"H": "HB", "S": "SB", "HCR": "HCR", "SCR": "SCR"}
LONG_KINDS = {"BILL": "B", "CONCURRENT RESOLUTION": "CR", "RESOLUTION": "R"}
# The journals and vote sheets list the presiding officer by title only
PRESIDING = {
    "H": [(2001, 2003, "DEWITT"), (2004, 2007, "SALTER"), (2008, 2011, "TUCKER")],
    "S": [(2001, 2003, "HAINKEL"), (2004, 2007, "HINES"), (2008, 2011, "CHAISSON")],
}
RESPONSES = {"YEAS": "Yea", "NAYS": "Nay", "ABSENT": "Absent", "NOT VOTING": "NV", "EXCUSED": "Excused"}
MONTHS = {m: i + 1 for i, m in enumerate("jan feb mar apr may jun jul aug sep oct nov dec".split())}
# Authors the site lists under a later name, or by nickname only
RENAMED = {'"Butch" Gautreaux': "GAUTREAUX, B", '"Tank" Powell': "POWELL, T", "Cheryl Gray Evans": "GRAY, CHERYL", "Gray Evans": "GRAY, CHERYL"}
last_request = {}


# Functions ---------------------------------------------------------------
def fetch(url, name):
    """Cached download (1 request a second per host); only complete 200 responses are kept."""
    file = CACHE / name
    if file.exists():
        return file
    file.parent.mkdir(parents=True, exist_ok=True)
    partial = file.with_suffix(".part")
    host = urllib.parse.urlsplit(url).netloc
    for attempt in range(4):
        time.sleep(max(0, last_request.get(host, 0) + 1 - time.time()))
        # curl rather than urllib: it uses the system's certificates
        run = subprocess.run(["curl", "-sSL", "-m", "120", "-A", "Mozilla/5.0", "-w", "%{http_code}", "-o", str(partial), url], capture_output=True, text=True)
        last_request[host] = time.time()
        code = run.stdout.strip()
        if run.returncode == 0 and code == "200" and (not name.endswith(".pdf") or partial.read_bytes()[:1024].lstrip().startswith(b"%PDF")):
            partial.rename(file)
            return file
        if code in ("403", "404"):
            break
        time.sleep(5 * 2**attempt)
    raise RuntimeError(f"HTTP {code} {run.stderr.strip()} {url}")


def text_of(fragment):
    return re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", fragment))).strip()


def span(page, name):
    found = re.search(rf'id="ctl00_PageBody_{name}"[^>]*>(.*?)</(?:span|a)>', page, re.S)
    return text_of(found[1]) if found else ""


def surname_first(name):
    """'Charles D. Lancaster, Jr.' -> 'LANCASTER, CHARLES D. JR.'"""
    if name in RENAMED:
        return RENAMED[name]
    listed = re.match(r"([A-Z][a-z]+), ([A-Z][a-z]+(?: [A-Z]\.)?)$", name)
    if listed:
        return f"{listed[1]}, {listed[2]}".upper()
    name = re.sub(r'["“”][^"“”]*["“”]|\([^)]*\)', " ", name)
    suffix = re.search(r",?\s+(Jr|Sr|II|III|IV)\.?\s*$", name)
    if suffix:
        name = name[: suffix.start()]
    words = name.replace(",", " ").split()
    if len(words) < 2:
        return " ".join(words).upper()
    size = 2 if words[-2] in ("St.", "Ste.", "de", "De", "La", "Le", "Van") else 1
    given = " ".join(words[:-size]) + (f" {suffix[1]}." if suffix and suffix[1] in ("Jr", "Sr") else f" {suffix[1]}" if suffix else "")
    return f"{' '.join(words[-size:])}, {given}".upper()


def member(raw, chamber, year):
    """A name as printed in a vote list -> {name, district}"""
    raw = re.sub(r"\s+", " ", raw).strip()
    if raw in RENAMED:
        return {"name": RENAMED[raw]}
    if re.match(r"(?:Mr|Madam)\.? (?:Speaker|President)$", raw):
        return {"name": next(n for a, b, n in PRESIDING[chamber] if a <= year <= b)}
    district = re.search(r"\s*(?:--|—|–|-)\s*(\d+)(?:st|nd|rd|th)$", raw)
    name = raw[: district.start()] if district else raw
    # "Gautreaux B" -> "Gautreaux, B"
    name = re.sub(r"^([A-Z][A-Za-z'. ]+?),? ([A-Z]\.?(?:[A-Z]\.?)*)$", r"\1, \2", name).rstrip(".").upper()
    return {"name": name, "district": district[1]} if district else {"name": name}


def is_page_furniture(line):
    return bool(re.search(r"^\s*\d*\s*$|Page\s+\d+\s+(HOUSE|SENATE)|(HOUSE|SENATE)\s+Page\s+\d+|PROCEEDINGS|Day['’]s Proceedings|^\s*[A-Z][a-z]+ \d+, 20\d\d\s*$", line))


def parse_lists(lines, chamber, year):
    """Member lists from YEAS to the last total. Returns tallies and members, members empty if any count is off."""
    side, names, totals = None, {}, {}
    for line in lines:
        line = line.replace("\f", "")
        head = re.match(r"^\s*(YEAS|NAYS|ABSENT|NOT VOTING|EXCUSED)\s*$", line)
        total = re.match(r"^\s*Total\s*(?:--|—|–|-)+\s*(\d+)", line)
        if head:
            if head[1] in names:
                break
            side = head[1]
            names[side] = []
        elif total and side:
            totals[side] = int(total[1])
            side = None
        elif side and not is_page_furniture(line):
            names[side] += [x for x in re.split(r"\s{2,}", line.strip()) if x]
        elif side is None and "NAYS" in totals and line.strip() and not is_page_furniture(line):
            break
    if "YEAS" not in totals or "NAYS" not in totals:
        return None
    members = [member(n, chamber, year) | {"response": RESPONSES[s]} for s in names for n in names[s]]
    good = all(len(names[s]) == totals.get(s) for s in names)
    unique = len({(m["name"], m.get("district")) for m in members}) == len(members)
    return {
        "yeas": totals["YEAS"],
        "nays": totals["NAYS"],
        "other": sum(v for s, v in totals.items() if s not in ("YEAS", "NAYS")),
        "roll_call": members if good and unique else [],
    }


def pdf_text(file, *options):
    return subprocess.run(["pdftotext", "-layout", *options, str(file), "-"], capture_output=True, check=True).stdout.decode("utf-8", "replace")


# Vote sheets (2005 on): one PDF per roll call, headed "HJVHB336 0531 409" (chamber, bill, date, number)
def vote_sheets(page_id, bill, year, key):
    listing = fetch(f"{LEGIS}BillDocs.aspx?i={page_id}&t=votes", f"votes/{key}.html").read_text("utf-8", "replace")
    sheets, problems = [], []
    for doc, label in re.findall(r'ViewDocument\.aspx\?d=(\d+)"[^>]*>([^<]*Vote on[^<]*)<', listing):
        label = text_of(label)
        text = pdf_text(fetch(f"{LEGIS}ViewDocument.aspx?d={doc}", f"votes/{doc}.pdf"))
        head = re.search(r"\b([HS])[A-Z]*?V\s*([HS](?:B|CR|R|JR|SR))\s*0*(\d+)\s+(\d\d)(\d\d)\s+(\d+)", text)
        chamber = label[0]
        votes = parse_lists(text.splitlines(), chamber, year)
        if head is None or head[2] + head[3] != bill or head[1] != chamber or votes is None:
            problems.append(f"vote sheet {doc} not used")
            continue
        description = re.sub(r"^(House|Senate) Vote on [A-Z]+ \d+,?\s*", "", label)
        sheets.append({"chamber": chamber, "date": date(year, int(head[4]), int(head[5])), "description": description, "source": doc} | votes)
    return sheets, problems


# Journals: two columns a page, read one half-page at a time
def journal_index(year):
    """{(chamber, date): url} from the journal pages legis.la.gov links for the session."""
    session = fetch(f"{LEGIS}SessionInfo/SessionInfo.aspx?sid={year % 100:02d}RS", f"journals/session_{year}.html").read_text("utf-8", "replace")
    links = {}
    house = re.search(r'href="(https://house\.louisiana\.gov/[^"]*ournal[^"]*)"', session)[1]
    page = fetch(house, f"journals/house_{year}.html").read_text("utf-8", "replace")
    for href, label in re.findall(r'<a [^>]*href="([^"]+\.pdf)"[^>]*>(.*?)</a>', page, re.S | re.I):
        day = re.match(r"([A-Z][a-z]{2})[a-z]*\.? (\d+), Day", text_of(label))
        if day:
            links["H", date(year, MONTHS[day[1].lower()], int(day[2]))] = urllib.parse.urljoin(house, href)
    senate = re.search(r'href="(https://senate\.la\.gov/[^"]*ournals[^"]*)"', session)[1]
    page = fetch(senate, f"journals/senate_{year}.html").read_text("utf-8", "replace")
    for href in re.findall(r'href="([^"]+\.pdf)"', page, re.I):
        day = re.search(r"(\d\d)-(\d\d)-(\d{4})\.pdf$", href, re.I)
        if day and int(day[3]) == year:
            links["S", date(year, int(day[1]), int(day[2]))] = urllib.parse.urljoin(senate, href).replace("http://", "https://")
            # the 2002 index links to a path that is gone; the files moved to the other years' folder
            links["S", date(year, int(day[1]), int(day[2]))] = links["S", date(year, int(day[1]), int(day[2]))].replace("senate.la.gov/2002/RS/Journals", "senate.la.gov/sessioninfo/Journals/2002")
    return links


def journal_votes(file, chamber, day):
    """Every roll call in a journal, with the bill whose heading it falls under."""
    pages = int(re.search(r"Pages:\s+(\d+)", subprocess.run(["pdfinfo", str(file)], capture_output=True, text=True, errors="replace").stdout)[1])
    halves = [pdf_text(file, "-x", x, "-y", "0", "-W", "306", "-H", "792").split("\f")[:pages] for x in ("0", "306")]
    lines = [line for pair in zip(*halves) for half in pair for line in half.splitlines()]
    found, bill, start = [], None, 0
    for i, line in enumerate(lines):
        # a heading, or a conference report's own title line
        head = re.match(r"^\s*(HOUSE|SENATE) (BILL|CONCURRENT RESOLUTION|RESOLUTION) NO\. ?(\d+)", line) or re.match(
            r"^\s*(House|Senate) (Bill|Concurrent Resolution|Resolution) No\. ?(\d+) [Bb]y (?:Representative|Senator)", line)
        if head:
            bill, start = head[1][0].upper() + LONG_KINDS[head[2].upper()] + head[3], i
        elif re.match(r"^\s*YEAS\s*$", line) and bill:
            votes = parse_lists(lines[i : i + 400], chamber, day.year)
            if votes:
                before = " ".join(x.strip() for x in lines[max(start, i - 25) : i] if x.strip() and not is_page_furniture(x))
                found.append({"bill": bill, "chamber": chamber, "date": day, "before": before} | votes)
    return found


def motion_of(before):
    """The sentence that put the question, from the journal text above a roll call."""
    text = re.sub(r"ROLL CALL.*$|The roll was called.*$", "", before)
    moved = re.findall(r"(?:Rep\.|Reps\.|Senator|On motion of|The question|The bill|Motion)[^.]*(?:\b[A-Z]\.[^.]*)*\.", text)
    # an objection makes sense only with the motion before it
    said = moved[-2:] if moved and "objected" in moved[-1] else moved[-1:]
    return re.sub(r"\s+", " ", " ".join(said)).strip()[:400] or "Roll call"


def parse_history(page, year):
    rows = []
    for row in re.findall(r"<tr[^>]*>(.*?)</tr>", page[page.find("ListViewHistory_") :], re.S):
        cells = [text_of(c) for c in re.findall(r"<td[^>]*>(.*?)</td>", row, re.S)]
        if len(cells) >= 4 and re.match(r"\d\d/\d\d$", cells[0]):
            rows.append((cells[0], cells[1], cells[3]))
    # Newest first, no year printed: a later month further down belongs to the year before
    history, last_month = [], 12
    for day, chamber, action in rows:
        month, dom = map(int, day.split("/"))
        if month >= last_month + 4:
            year -= 1
        last_month = month
        history.append({"date": date(year, month, dom), "chamber": chamber, "action": action})
    return history[::-1]


def history_tallies(history):
    tallies = []
    for row in history:
        floor = [(a, b) for a, b in re.findall(r"\b(\d+)\s+yeas?,? and\s+(\d+)\s+nays?", row["action"])]
        floor += re.findall(r"yeas\s+(\d+),?\s+(?:and\s+)?nays\s+(\d+)", row["action"])
        # a count too small for either floor's quorum is a committee's
        small = re.findall(r"By vote of (\d+) yeas, (\d+) nays", row["action"])
        committee = [x for x in small if int(x[0]) + int(x[1]) < 20] + re.findall(r"[Rr]eported.*?\((\d+)-(\d+)(?:-\d+)?\)", row["action"])
        for kind, pairs in (("", floor), ("Committee: ", committee)):
            for yeas, nays in pairs:
                tallies.append({"chamber": row["chamber"], "date": row["date"], "description": kind + row["action"],
                                "yeas": int(yeas), "nays": int(nays), "other": 0, "roll_call": [], "committee": kind != ""})
    return tallies


def write_json(folder, name, record):
    (OUT / folder).mkdir(parents=True, exist_ok=True)
    (OUT / folder / f"{name}.json").write_text(json.dumps(record, indent=2, ensure_ascii=False, default=str) + "\n")


def status_of(current, history):
    text = " | ".join(h["action"] for h in history)
    if re.search(r"^Signed by the Governor|^Act \d|Becomes? (?:law|Act)|- Act \d", current) or re.search(r"[Bb]ecomes? Act No", text):
        return f"Enacted: {current}"
    if re.match(r"(?:Sent to|Filed with|Taken by the Clerk of the House and presented to) the Secretary of State", current):
        return f"Enacted: {current}"
    if re.search(r"[Vv]eto", current):
        return "Vetoed" if not re.search(r"override", current, re.I) else f"Enacted: {current}"
    return current or (history[-1]["action"] if history else "")


def words(text):
    return {w[:5] for w in re.findall(r"[a-z]{4,}", text.lower())} - {"elect", "provi", "relat", "louis", "house", "senat", "regul", "sessi", "repre", "bill"}


def scrape_bill(row, journals):
    uuid, year = row["uuid"], int(row["year"])
    kind, number = re.match(r"LA\d{4}([A-Z]+)(\d+)$", uuid).groups()
    bill = KINDS[kind] + number
    url = f"{LEGIS}BillInfo.aspx?s={year % 100:02d}RS&b={bill}"
    page = fetch(url, f"bills/{uuid}.html").read_text("utf-8", "replace")
    if span(page, "LabelBillID") != bill:
        return {"uuid": uuid, "found": "FALSE", "note": "no bill page"}
    title = re.sub(r"\s*\((?:EN|RE|EG|OR|RR|SEE|NO|INCREASE|DECREASE)\b[^)]*\)?\s*$", "", span(page, "LabelShortTitle"))
    author = span(page, "LinkAuthor")
    notes = []

    # Same bill: our text carries this number, session and lead author, or the title and author agree with it
    text = Path(row["text_file"]).read_text("utf-8", "replace") if row["text_file"] and Path(row["text_file"]).exists() else row["text_start"]
    surname = surname_first(author).split(",")[0].lower()
    sponsor_ok = surname != "" and surname.replace("st. ", "saint") in (row["sponsor"] + " " + row["text_start"]).lower() or surname != "" and surname in row["text_start"].lower()
    printed = {"HB": "HOUSE BILL", "SB": "SENATE BILL", "HCR": "HOUSE CONCURRENT RESOLUTION", "SCR": "SENATE CONCURRENT RESOLUTION"}[KINDS[kind]]
    numbered = re.search(rf"{printed} NO\. ?{number}\b", text) is not None and re.search(rf"Regular Session, ?{year}", text, re.I) is not None
    shared = len(words(title) & words(text)) / max(1, len(words(title)))
    log = {"uuid": uuid, "found": "TRUE", "page_title": title}
    other_text = re.match(r".{0,300}?(?:HOUSE|SENATE) BILL NO\. ?(\d+)", row["text_start"])
    if other_text and other_text[1] != number and surname in row["sponsor"].lower() and re.search(r"ELECT|VOT|CAMPAIGN", title):
        notes.append(f"our text file is bill {other_text[1]}, not this one; confirmed by sponsor and subject")
    elif not (sponsor_ok and (numbered or shared >= 0.25)) and shared < 0.6:
        return log | {"same_bill": "NA", "note": f"not confirmed: page author {author}, shared words {shared:.2f}"}
    if not sponsor_ok:
        notes.append(f"page author {author} not in our record; title matches")

    ids = {"uuid": uuid, "state": "LA", "session": f"{year} Regular Session", "state_bill_id": bill}
    history = parse_history(page, year)
    status = status_of(re.sub(r"^Current Status:\s*", "", span(page, "LabelCurrentStatus")), history)
    page_id = re.search(r"BillDocs\.aspx\?i=(\d+)", page)[1]
    authors_page = fetch(f"{LEGIS}BillDocs.aspx?i={page_id}&t=authors", f"authors/{uuid}.html").read_text("utf-8", "replace")
    authors = [text_of(a) for a in re.findall(r'<td><a href="[^"]*" target="_blank">(.*?)</a>', authors_page, re.S)]
    if not authors:
        authors = [author]
        notes.append("no author list; lead author only")
    sponsors = []
    for i, name in enumerate(authors):
        is_committee = re.search(r"committee|affairs", name, re.I)
        sponsors.append({"sponsor_name": name if is_committee else surname_first(name),
                         "sponsor_type": "committee" if is_committee else "sponsor" if name == author or (i == 0 and author not in authors) else "cosponsor"})

    tallies = history_tallies(history)
    votes = []
    if year >= 2005:
        votes, problems = vote_sheets(page_id, bill, year, uuid)
        notes += problems
    votes = votes + journal_lookup(bill, history, tallies, votes, journals, year)
    unmatched = list(votes)
    for tally in tallies:
        match = next((v for v in unmatched if not tally["committee"] and v["chamber"] == tally["chamber"] and abs(v["date"] - tally["date"]) <= timedelta(1)
                      and (v["yeas"], v["nays"]) == (tally["yeas"], tally["nays"])), None)
        if match:
            unmatched.remove(match)
            match["description"] = tally["description"] if match.get("journal") else match["description"]
            continue
        # the journal's own list decides where it and the history differ by a member or two on the same vote
        close = [v for v in unmatched if v.get("journal") and not tally["committee"] and v["roll_call"] and (v["chamber"], v["date"]) == (tally["chamber"], tally["date"])
                 and "passage" in v["description"] + tally["description"] and abs(v["yeas"] - tally["yeas"]) + abs(v["nays"] - tally["nays"]) <= 2]
        if len(close) == 1:
            unmatched.remove(close[0])
            notes.append(f"history prints {tally['yeas']}-{tally['nays']} for the {tally['date']} vote, the journal {close[0]['yeas']}-{close[0]['nays']}")
        else:
            votes.append(tally)
    votes.sort(key=lambda v: (v["date"], v["chamber"] != bill[0]))

    write_json("bill_metadata", uuid, ids | {"title": title, "description": title, "status": status, "state_url": url, "votes_covered": "member"})
    write_json("bill_history", uuid, ids | {"history": [
        {"date": h["date"], "action": {"H": "House: ", "S": "Senate: "}.get(h["chamber"], "") + h["action"]} for h in history]})
    write_json("sponsors", uuid, ids | {"sponsors": sponsors})
    for old in OUT.glob(f"votes/{uuid}_*.json"):
        old.unlink()
    for i, v in enumerate(votes, 1):
        write_json("votes", f"{uuid}_{v['date']:%Y%m%d}_{i}", ids | {k: v[k] for k in ("chamber", "date", "description", "yeas", "nays", "other", "roll_call")})
    tally_only = sum(not v["roll_call"] and not v.get("committee") for v in votes)
    if tally_only:
        notes.append(f"{tally_only} floor votes without member names")
    return log | {"same_bill": "TRUE", "status": status, "sponsors": len(sponsors), "actions": len(history), "votes": len(votes),
                  "member_votes": sum(bool(v["roll_call"]) for v in votes), "note": "; ".join(notes)}


def journal_lookup(bill, history, tallies, sheets, journals, year):
    """Journal roll calls on this bill: all floor days to 2004, and later only for tallies with no vote sheet."""
    have = {(v["chamber"], v["yeas"], v["nays"]) for v in sheets}
    missing = [t for t in tallies if not t["committee"] and (t["chamber"], t["yeas"], t["nays"]) not in have]
    days = {(t["chamber"], t["date"]) for t in missing}
    if year < 2005:
        floor = re.compile(r"third (?:time|reading)|finally|passage|amendment|reconsider|failed|concur|adopted|conference", re.I)
        days |= {(h["chamber"], h["date"]) for h in history if h["chamber"] in ("H", "S") and floor.search(h["action"])}
    if not days:
        return []
    index = journals.setdefault(("index", year), journal_index(year))
    found = []
    for chamber, day in sorted(days):
        if (chamber, day) not in index:
            continue
        if (chamber, day) not in journals:
            try:
                file = fetch(index[chamber, day], f"journals/{chamber}_{day}.pdf")
                journals[chamber, day] = journal_votes(file, chamber, day)
            except RuntimeError as error:
                if "HTTP 404" not in str(error):
                    raise
                journals[chamber, day] = []
        for v in journals[chamber, day]:
            if v["bill"] != bill:
                continue
            if year >= 2005 and not any((t["chamber"], t["date"], t["yeas"], t["nays"]) == (chamber, day, v["yeas"], v["nays"]) for t in missing):
                continue
            found.append({**v, "description": motion_of(v["before"]), "journal": True})
    return found


# Bills to scrape ---------------------------------------------------------
def main():
    with open(OUT / "LA_bills_to_process.csv", newline="", encoding="utf-8") as file:
        bills = list(csv.DictReader(file))
    fields = ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"]
    journals, results = {}, []
    for row in bills:
        try:
            results.append(scrape_bill(row, journals))
        except Exception as error:
            results.append({"uuid": row["uuid"], "found": "NA", "same_bill": "NA", "note": f"failed: {error!r}"})
        r = results[-1]
        print(r["uuid"], r["found"], r.get("votes", ""), r.get("member_votes", ""), r.get("note", ""), flush=True)
    with open(OUT / "LA_scrape_log.csv", "w", newline="", encoding="utf-8") as file:
        writer = csv.DictWriter(file, fields, restval="NA")
        writer.writeheader()
        writer.writerows(results)


if __name__ == "__main__":
    main()
