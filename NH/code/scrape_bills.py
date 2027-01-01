##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build NH bills (metadata, history, sponsors, votes) from the General Court's public database, 2001-2024
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Query results are kept in NH/intermediate, so a rerun works offline; delete a file there to fetch it again.
# The database login is published in the General Court's guide, https://gc.nh.gov/downloads/ODBC%20and%20Data%20Table%20Structure.pdf
# Set NH_SQL_USER and NH_SQL_PASSWORD from it before the first run. Needs: pip install pymssql certifi
# Usage (from the repo root): python3 NH/code/scrape_bills.py

import csv
import html
import json
import os
import re
import ssl
import time
import urllib.request
from collections import Counter, defaultdict
from pathlib import Path

CACHE = Path("NH/intermediate")
# BILL_FOLDER=NH/output_missing runs the bill list in that folder and writes there
OUT = Path(os.environ.get("BILL_FOLDER", "NH/output"))
SERVER = "66.211.150.69"
DATABASE = "NHLegislatureDB"
MEMBER_PAGE = "https://gc.nh.gov/bill_Status/byAnyMember.aspx"
LEGACY = "https://gc.nh.gov/bill_status/legacy/bs2016"
FOLDERS = ("bill_metadata", "bill_history", "sponsors", "votes")
CACHE.mkdir(parents=True, exist_ok=True)
for folder in FOLDERS:
    (OUT / folder).mkdir(parents=True, exist_ok=True)


# Download ----------------------------------------------------------------
connection = None


def query(name, sql):
    """Run one SELECT, or read its saved result."""
    global connection
    file = CACHE / f"{name}.csv"
    if not file.exists():
        if connection is None:
            import pymssql
            connection = pymssql.connect(
                server=SERVER, user=os.environ["NH_SQL_USER"], password=os.environ["NH_SQL_PASSWORD"],
                database=DATABASE, timeout=300, login_timeout=30, autocommit=True)
        cursor = connection.cursor()
        cursor.execute(sql)
        temp = file.with_suffix(".tmp")
        with open(temp, "w", newline="") as f:
            writer = csv.writer(f)
            writer.writerow([d[0] for d in cursor.description])
            writer.writerows(cursor)
        temp.replace(file)
        time.sleep(1)
    with open(file, newline="") as f:
        return [{k: v.strip() for k, v in row.items()} for row in csv.DictReader(f)]


def web_page(name, url, marker):
    """Fetch one page of gc.nh.gov, whose robots.txt asks for 11 seconds between requests."""
    file = CACHE / "html" / f"{name}.html"
    if not file.exists():
        import certifi
        file.parent.mkdir(exist_ok=True)
        request = urllib.request.Request(url, headers={"User-Agent": "Mozilla/5.0"})
        context = ssl.create_default_context(cafile=certifi.where())
        page = urllib.request.urlopen(request, timeout=90, context=context).read().decode("utf-8", "replace")
        time.sleep(11)
        if marker not in page:
            raise RuntimeError(f"unexpected page: {url}")
        file.write_text(page)
    return file.read_text()


with open(OUT / "NH_bills_to_process.csv", newline="") as f:
    bills = list(csv.DictReader(f))
years = sorted({y for b in bills for y in map(int, b["term"].split("_"))})
in_years = f"({','.join(map(str, years))})"
legislation = query("PastLegislation", f"select * from PastLegislation where SessionYear in {in_years}")
docket = query("PastDocket", f"select id,SessionYear,LSR,CondensedBillNo,StatusDate,OrderDate,statusorder,LegislativeBody,Description from PastDocket where SessionYear in {in_years}")
sponsor_rows = query("PastSponsors", f"select * from PastSponsors where SessionYear in {in_years}")
summary = query("RollCallSummary", f"select * from RollCallSummary where SessionYear in {in_years}")
legislators = query("Legislators", "select PersonID,Employeeno,LastName,FirstName,MiddleName,LegislativeBody,countycode,District from Legislators")
body_codes = query("BodyStatusCodes", "select * from BodyStatusCodes")
votes_cast = []
for year in years:
    votes_cast += query(f"RollCallHistory_{year}", f"select SessionYear,LegislativeBody,VoteSequenceNumber,EmployeeNumber,CondensedBillNo,Vote from RollCallHistory where SessionYear={year}")


# Bills -------------------------------------------------------------------
def number(bill_num):
    kind, digits = re.match(r"([A-Z]+)0*(\d+)", bill_num).groups()
    return {"H": "HB", "S": "SB"}.get(kind, kind) + digits


def words(text):
    return {w for w in re.findall(r"[a-z]{4,}", (text or "").lower()) if w not in {"relative", "title", "establishing"}}


def share(a, b):
    return len(words(a) & words(b)) / len(words(a)) if words(a) else 0.0


law = {(x["SessionYear"], x["CondensedBillNo"]): x for x in legislation if x["CondensedBillNo"]}
records = {}
for bill in bills:
    bill_id = number(bill["bill_num"])
    for year in [bill["year"]] + bill["term"].split("_"):
        if (year, bill_id) in law:
            records[bill["uuid"]] = law[(year, bill_id)]
            break


def vote_years(record):
    """A carried-over bill has votes in both years, unless the number was used again."""
    first = (int(record["SessionYear"]) - 1) // 2 * 2 + 1
    return [str(y) for y in (first, first + 1) if str(y) == record["SessionYear"] or (str(y), record["CondensedBillNo"]) not in law]


# Names -------------------------------------------------------------------
# Member numbers come with a name from the members page or the Legislators table; about 50 older House members have neither
def clean_name(text):
    text = html.unescape(text).strip()
    text = re.sub(r",?\s+(Jr|Sr|II|III|IV)\.?(?=,|$)", "", text)
    return re.sub(r"\s+", " ", text)


member_chamber = {x["Employeeno"]: x["LegislativeBody"] for x in legislators}
names = {x["Employeeno"]: clean_name(f'{x["LastName"]}, {x["FirstName"]}') for x in legislators}
for value, label in re.findall(r'<option[^>]*value="(\d+)"[^>]*>([^<]*)', web_page("members", MEMBER_PAGE, "lstMembers")):
    member_chamber[value] = "S" if label.startswith("Sen") else "H"
    names[value] = clean_name(re.sub(r"\(.*", "", re.sub(r"^(Rep|Sen)\. ", "", label)))

cast = defaultdict(list)
for v in votes_cast:
    cast[(v["SessionYear"], v["LegislativeBody"], v["VoteSequenceNumber"])].append(v)
    member_chamber.setdefault(v["EmployeeNumber"], v["LegislativeBody"])
summaries = defaultdict(list)
for s in summary:
    summaries[(s["SessionYear"], s["CondensedBillNo"])].append(s)
our_votes = {u: [s for y in vote_years(r) for s in summaries[(y, r["CondensedBillNo"])]] for u, r in records.items()}
vote_key = lambda s: (s["SessionYear"], s["LegislativeBody"], s["VoteSequenceNumber"])

sponsors_of = defaultdict(list)
for s in sponsor_rows:
    if s["SponsorWithdrawn"] != "True":
        sponsors_of[(s["SessionYear"], s["lsr"])].append(s)
nameless = {v["EmployeeNumber"] for vs in our_votes.values() for s in vs for v in cast[vote_key(s)]}
nameless |= {s["employeeNo"] for r in records.values() for s in sponsors_of[(r["SessionYear"], r["LSR"])]}
nameless -= names.keys()

# Name them from the printed sponsor lines: the one surname left over on at least two of the member's bills
sponsored = {e: [k for k, rows in sponsors_of.items() if any(s["employeeNo"] == e for s in rows)] for e in nameless}
to_read = sorted({k for keys in sponsored.values() for k in sorted(keys, key=lambda k: (len(sponsors_of[k]), k))[:12]})
where = " or ".join(f"(sessionyear={y} and lsr={n})" for y, n in to_read)
texts = query("SponsorLines", f"select sessionyear, lsr, substring(text,1,3000) as text, substring(html,1,6000) as html from PastLegislationText where {where}")
lines = {}
for row in texts:
    text = re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", row["text"] or row["html"])))
    found = re.search(r"SPONSORS?:\s*(.*?)\s*(COMMITTEE:|ANALYSIS)", text)
    if found:
        lines[(row["sessionyear"], row["lsr"])] = [re.sub(r"^([A-Z]\. ?)+", "", n) for n in re.findall(r"(?:Rep|Sen)\. ([^;,]+), ", found[1])]
squash = lambda x: re.sub(r"[^a-z]", "", x.lower())
# 376865 is prime sponsor of 2010 LSRs 2595 and 2600, whose status pages name Peter Silva
surnames = {"376865": "Silva, Peter"}
for member, keys in sponsored.items():
    left = Counter()
    for key in keys:
        known = [squash(names[s["employeeNo"]].split(",")[0]) for s in sponsors_of[key] if s["employeeNo"] in names]
        left.update({n for n in lines.get(key, []) if not any(k and k in squash(n) for k in known)})
    best = left.most_common(2)
    if best and best[0][1] >= 2 and (len(best) == 1 or best[0][1] >= 2 * best[1][1]):
        surnames[member] = best[0][0]
print("members named from sponsor lines:", surnames, "| still without a name:", len(nameless - surnames.keys()))

LABELS = {"1": "Yea", "2": "Nay", "3": "Excused", "4": "NV", "5": "NV", "6": "NV"}
SITE_LABELS = {"Yea": "Yea", "Nay": "Nay", "Excused": "Excused", "Not Voting": "NV", "Presiding": "NV"}


def member_list(s, record):
    """Every member's vote, or an empty list when it cannot be matched to the printed tally."""
    rows = cast[vote_key(s)]
    listed = [(names[v["EmployeeNumber"]], LABELS.get(v["Vote"], "NV")) for v in rows if v["EmployeeNumber"] in names]
    unnamed = [v for v in rows if v["EmployeeNumber"] not in names]
    if unnamed:
        # the site's own roll-call page names most of them
        year, body, sequence = vote_key(s)
        url = f'{LEGACY}/Roll_calls/billstatus_rcdetails.aspx?vs={sequence}&sy={year}&lb={body}&lsr={record["LSR"]}&txtsessionyear={year}'
        page = web_page(f"rollcall_{year}_{body}_{sequence}", url, 'id="votes"')
        have = {n for n, _ in listed}
        extra = []
        for row in re.findall(r"<tr>(.*?)</tr>", page, re.S):
            cells = [html.unescape(re.sub(r"<[^>]+>", "", c)).strip() for c in re.findall(r"<t[hd][^>]*>(.*?)</t[hd]>", row, re.S)]
            if len(cells) == 5 and cells[4] != "Vote" and clean_name(cells[0]) not in have:
                extra.append((clean_name(cells[0]), SITE_LABELS.get(cells[4], "NV")))
        rest = [(surnames[v["EmployeeNumber"]], LABELS.get(v["Vote"], "NV")) for v in unnamed if v["EmployeeNumber"] in surnames and not any(n.split(",")[0].lower() == surnames[v["EmployeeNumber"]].split(",")[0].lower() for n, _ in extra)]
        if Counter(r for _, r in extra + rest) != Counter(LABELS.get(v["Vote"], "NV") for v in unnamed):
            # members who did not vote may stay unnamed; a missing Yea or Nay fails the tally check below
            print("  names incomplete:", vote_key(s), len(unnamed), "unnamed,", len(extra), "on the site,", len(rest), "from sponsor lines")
        listed += extra + rest
    count = Counter(r for _, r in listed)
    if count["Yea"] != int(s["Yeas"]) or count["Nay"] != int(s["Nays"]) or len({n for n, _ in listed}) != len(listed):
        return []
    return [{"name": n, "response": r} for n, r in sorted(listed)]


# Output ------------------------------------------------------------------
def write_output(folder, name, x):
    file = OUT / folder / f"{name}.json"
    temp = file.with_suffix(".tmp")
    temp.write_text(json.dumps(x, indent=2, ensure_ascii=False))
    temp.replace(file)


dockets = defaultdict(dict)
for d in docket:
    # PastDocket holds most entries twice
    dockets[(d["SessionYear"], d["CondensedBillNo"])].setdefault((d["StatusDate"], d["LegislativeBody"], d["Description"]), d)
chambers = {"H": "House", "S": "Senate"}
chamber_status = {(x["LegislativeGroupCode"], x["BodyStatusCode"]): x["StatusDescription"] for x in body_codes}


def bill_status(r, history):
    code = r["GeneralStatusCode"]
    if code == "05":
        return f'Enacted: signed by governor, chapter {r["ChapterNo"]}'
    if code == "06":
        return f'Enacted: law without signature, chapter {r["ChapterNo"]}'
    if code == "09":
        return "Enacted: veto overridden"
    if code in ("07", "08"):
        return "Vetoed by governor"
    passed = {"10", "11", "12", "17"}
    kind = re.match(r"[A-Z]+", r["CondensedBillNo"])[0]
    if kind in ("HR", "SR") and r["HouseStatusCode" if kind == "HR" else "SenateStatusCode"] in passed:
        return "Enacted: resolution adopted"
    if kind in ("HCR", "SCR", "HJR", "SJR", "CACR") and r["HouseStatusCode"] in passed and r["SenateStatusCode"] in passed:
        return "Enacted: adopted by both chambers"
    return history[-1]["action"]


NOTES = {"NH2005H347": "citizenship on driver licences, House Election Law Committee: borderline topic"}
log = []
for bill in bills:
    uuid, r = bill["uuid"], records.get(bill["uuid"])
    if r is None:
        log.append({"uuid": uuid, "found": "FALSE", "note": "number not in the database"})
        continue
    try:
        text = Path(bill["text_file"]).read_text(errors="ignore")[:8000]
    except OSError:
        text = bill["text_start"] or bill["title"]
    # the drafting (LSR) number printed on our text is the strongest match
    printed = re.search(r"\b\d\d-(\d{4})\b", text[:3000])
    same_lsr = bool(printed) and int(printed[1]) == int(r["LSR"])
    title_share, text_share = share(bill["title"], r["lsrtitle"]), share(r["lsrtitle"], text)
    row = {"uuid": uuid, "found": "TRUE", "page_title": r["lsrtitle"], "same_lsr": same_lsr, "title_share": round(title_share, 2), "text_share": round(text_share, 2)}
    if not ((same_lsr and max(title_share, text_share) >= .3) or title_share >= .6 or text_share >= .7):
        log.append(row | {"same_bill": "NA", "note": "page not confirmed as our bill"})
        continue

    ids = {"uuid": uuid, "state": "NH", "session": f'{r["SessionYear"]} Session', "state_bill_id": r["CondensedBillNo"]}
    entries = [d for y in vote_years(r) for d in dockets[(y, r["CondensedBillNo"])].values()]
    entries.sort(key=lambda d: (d["StatusDate"], d["OrderDate"], int(d["id"])))
    history = [{"date": d["StatusDate"][:10], "action": f'{chambers.get(d["LegislativeBody"], "")}: ' .lstrip(": ") + re.sub(r"\s+", " ", d["Description"]).strip()} for d in entries]
    status = bill_status(r, history)

    people = []
    unnamed_sponsors = 0
    for s in sorted(sponsors_of[(r["SessionYear"], r["LSR"])], key=lambda s: (s["PrimeSponsor"] not in ("1", "True"), int(s["LSRSequenceNo"]))):
        name = names.get(s["employeeNo"]) or surnames.get(s["employeeNo"])
        unnamed_sponsors += name is None
        if name and name not in {p["sponsor_name"] for p in people}:
            people.append({"sponsor_name": name, "sponsor_type": "sponsor" if s["PrimeSponsor"] in ("1", "True") else "cosponsor", "chamber": member_chamber.get(s["employeeNo"])})

    votes = []
    for s in sorted(our_votes[uuid], key=lambda s: (s["VoteDate"], int(s["VoteSequenceNumber"]))):
        members = member_list(s, r)
        rows = cast[vote_key(s)]
        other = len(rows) - sum(v["Vote"] in ("1", "2") for v in rows)
        votes.append({"chamber": s["LegislativeBody"], "date": s["VoteDate"][:10], "description": re.sub(r"\s+", " ", s["Question_Motion"]).strip(), "yeas": int(s["Yeas"]), "nays": int(s["Nays"]), "other": other, "roll_call": members})
    # Division votes are counted but not recorded by name; only the docket has them
    for d in entries:
        for found in re.finditer(r"([^;]*?)\b(?:DIV|Division)\b\.?\s*\(?(\d+)\s*Y?\s*-\s*(\d+)\s*N?\)?", d["Description"]):
            votes.append({"chamber": d["LegislativeBody"], "date": d["StatusDate"][:10], "description": f'{re.sub(chr(92) + "s+", " ", found[1]).strip(" ,:")} (division vote)', "yeas": int(found[2]), "nays": int(found[3]), "other": 0, "roll_call": []})
    votes.sort(key=lambda v: v["date"])

    for old in (OUT / "votes").glob(f"{uuid}_*.json"):
        old.unlink()
    for i, v in enumerate(votes, 1):
        write_output("votes", f'{uuid}_{v["date"].replace("-", "")}_{i}', ids | v)
    url = f'{LEGACY}/bill_docket.aspx?lsr={r["LSR"]}&sy={r["SessionYear"]}&txtsessionyear={r["SessionYear"]}'
    write_output("bill_metadata", uuid, ids | {"title": r["lsrtitle"], "description": r["lsrtitle"], "status": status, "state_url": url, "votes_covered": "member"})
    write_output("bill_history", uuid, ids | {"history": history})
    write_output("sponsors", uuid, ids | {"sponsors": people})
    log.append(row | {
        "same_bill": "TRUE", "status": status, "sponsors": len(people), "actions": len(history), "votes": len(votes),
        "member_votes": sum(bool(v["roll_call"]) for v in votes), "note": f"{unnamed_sponsors} sponsor(s) without a name in the database" if unnamed_sponsors else ""})

for row in log:
    row["note"] = "; ".join(x for x in (row.get("note"), NOTES.get(row["uuid"])) if x)
fields = ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note", "same_lsr", "title_share", "text_share"]
with open(OUT / "NH_scrape_log.csv", "w", newline="") as f:
    writer = csv.DictWriter(f, fields)
    writer.writeheader()
    writer.writerows(log)
print(len(log), "bills;", sum(x.get("same_bill") == "TRUE" for x in log), "confirmed;", sum(x.get("votes", 0) for x in log), "votes;", sum(x.get("member_votes", 0) for x in log), "with members")
