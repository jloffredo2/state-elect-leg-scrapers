##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape ND bills (metadata, history, sponsors, votes), 2001-2007
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Bill pages give history, status and tallies; member votes are read from the journal day each tally cites.
# 2001 and 2003 pages list no sponsors, so those come from the "Introduced by" line of our copy of the official text.
# Downloads are cached in ND/intermediate.
# Usage (from the repo root): python3 -I ND/code/scrape_bills.py   (needs curl and pdftotext)

import csv, html, json, os, re, subprocess, time
from collections import Counter
from datetime import datetime, timedelta

# BILL_FOLDER=ND/output_missing runs the bill list in that folder and writes there
OUT, CACHE = os.environ.get("BILL_FOLDER", "ND/output"), "ND/intermediate"
SITE = "https://ndlegis.gov"
ASSEMBLY = {"2001": "57-2001", "2003": "58-2003", "2005": "59-2005", "2007": "60-2007"}
BILL = r"\b([HS](?:B|CR|JR|MR)) ?(\d{4})\b"


def fetch(url, file, ok):
    if os.path.exists(file):
        return True
    for attempt in range(4):
        time.sleep(1 + 5 * attempt)
        subprocess.run(["curl", "-sSL", "-f", "-A", "Mozilla/5.0", "-o", file + ".part", url])
        if os.path.exists(file + ".part") and ok(file + ".part"):
            os.replace(file + ".part", file)
            return True
    print("  fetch failed:", url)
    return False


def is_pdf(file):
    return subprocess.run(["pdfinfo", file], capture_output=True).returncode == 0


def text(x):
    return re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", x))).strip()


def parse_actions(page):
    table = page[page.find('id="action-table"'):]
    actions = []
    for row in re.findall(r"<tr>.*?</tr>", table[:table.find("</table")], re.S):
        cells = re.findall(r"<td.*?</td>", row, re.S)
        if len(cells) < 6:
            continue
        stamp = datetime.strptime(re.search(r'data-sort="(\d{14})"', cells[0]).group(1), "%Y%m%d%H%M%S")
        # the site stores midnight UTC in Central time, so its dates show the evening before
        date = (stamp + timedelta(hours=6)).strftime("%Y-%m-%d")
        pdf = re.search(r"journals/([^\"#]+\.pdf)", row, re.I)
        actions.append({"date": date, "chamber": text(cells[1])[:1] or None, "action": text(cells[2]), "pdf": pdf and pdf.group(1)})
    return actions


def parse_rolls(file):
    """Every roll call in a journal day: bills named around it, counts and names by side."""
    if not os.path.exists(file[:-3] + "txt"):
        subprocess.run(["pdftotext", "-layout", file, file[:-3] + "txt"], stderr=subprocess.DEVNULL)
    lines = [l for l in open(file[:-3] + "txt", errors="replace").read().replace("\f", "\n").split("\n")
             if not re.search(r"JOURNAL OF THE (HOUSE|SENATE)|^\s*\d+(st|nd|rd|th) DAY\b.*\d+\s*$", l)]
    body = "\n".join(lines)
    rolls = []
    starts = [m.start() for m in re.finditer(r"^\s*ROLL CALL\s*$", body, re.M)] + [len(body)]
    for k, (start, end) in enumerate(zip(starts, starts[1:])):
        chunk = body[start:end]
        flat = re.sub(r"\s+", " ", chunk)
        count = re.search(r"there were (\d+) YEAS?, (\d+) NAYS?,(?: (\d+) EXCUSED,)? (\d+) ABSENT AND NOT VOTING", flat)
        if not count:
            continue
        question = flat[:count.start()].replace("ROLL CALL", "").strip()
        rest = flat[count.end():].lstrip(". ")
        parts = re.match(r"(?:YEAS: (?P<Yea>.*?))?(?: ?NAYS: (?P<Nay>.*?))?(?: ?EXCUSED: (?P<Excused>.*?))?(?: ?ABSENT AND NOT VOTING: (?P<Absent>.*?))?"
                         r"(?= (?:Engrossed |Reengrossed |The |So |" + BILL + r"))", rest)
        if not parts:
            continue
        sides = {s: [n.strip() for n in (parts.group(s) or "").split(";") if n.strip()] for s in ("Yea", "Nay", "Excused", "Absent")}
        before = re.sub(r"\s+", " ", body[starts[k - 1] if k else 0:start])
        heads = re.findall(r"(?<![\w.])([HS](?:B|CR|JR|MR)) (\d{4}): ", before)
        rolls.append({
            "question": question, "counts": [int(count.group(1)), int(count.group(2)), int(count.group(3) or 0), int(count.group(4))],
            "sides": sides, "head": "".join(heads[-1]) if heads else None,
            "asked": {a + b for a, b in re.findall(BILL, question)},
            "result": "".join(re.search(BILL, rest[parts.end():]).groups()) if re.search(BILL, rest[parts.end():parts.end() + 200]) else None})
    return rolls


_rolls = {}


def rolls_in(assembly, pdf):
    file = f"{CACHE}/journals/{assembly}_{pdf.lower()}"
    if file not in _rolls:
        found = fetch(f"{SITE}/assembly/{assembly}/regular/journals/{pdf}", file, is_pdf)
        _rolls[file] = parse_rolls(file) if found else None
    return _rolls[file]


def member(name):
    name = re.sub(r"^(Acting )?(Speaker|President)( Pro Tempore)? ", "", name)
    return re.sub(r"\s+", " ", name)


def clean_question(roll):
    q = re.sub(r"^The question being (on )?", "", roll["question"])
    return re.sub(r",? (the )?roll was called( and)?$|, which has been read", "", q).strip(" ,")


def find_votes(me, assembly, actions, notes):
    votes = []
    used = set()
    days = {}
    for a in actions:
        if a["pdf"] and re.search(r"reading|amend|division|reconsider|concur|veto|report|adopt|fail|emergency", a["action"], re.I):
            days.setdefault((a["date"], a["chamber"], a["pdf"]), []).append(a)
    for (date, chamber, pdf), acts in days.items():
        rolls = rolls_in(assembly, pdf)
        if rolls is None:
            notes.append(f"journal {pdf} unavailable")
            rolls = []
        mine = []
        for i, r in enumerate(rolls):
            named = {x for x in [r["result"], *r["asked"]] if x}
            if me in named and len(named) == 1 and (pdf, i) not in used and (r["head"] == me or r["asked"] or r["result"] == me):
                used.add((pdf, i))
                mine.append(r)
        for r in mine:
            yeas, nays, excused, absent = r["counts"]
            roll = [{"name": member(n), "response": s} for s in ("Yea", "Nay", "Excused", "Absent") for n in r["sides"][s]]
            good = len(r["sides"]["Yea"]) == yeas and len(r["sides"]["Nay"]) == nays and max(Counter(x["name"] for x in roll).values(), default=0) == 1
            if not good:
                notes.append(f"{date} {chamber} names do not match the tally {yeas}-{nays}, tally only")
            votes.append({"chamber": chamber, "date": date, "description": clean_question(r), "yeas": yeas, "nays": nays,
                          "other": excused + absent, "roll_call": roll if good else []})
        # A floor tally in the history must have its journal roll call; otherwise keep the tally alone
        for a in acts:
            m = re.search(r"yeas (\d+) nays (\d+)|, y (\d+) n (\d+)", a["action"])
            if not m or not re.search(r"reading", a["action"]):
                continue
            yeas, nays = [int(x) for x in m.groups() if x]
            if yeas + nays == 0 or any((v["yeas"], v["nays"]) == (yeas, nays) for v in votes if (v["date"], v["chamber"]) == (date, chamber)):
                continue
            notes.append(f"{date} {chamber} history says {yeas}-{nays}, journal has " + (", ".join("-".join(map(str, r["counts"][:2])) for r in mine) or "no roll call"))
            if not mine:
                votes.append({"chamber": chamber, "date": date, "description": a["action"], "yeas": yeas, "nays": nays, "other": 0, "roll_call": []})
    return votes


def split_names(part):
    out = []
    for name in re.split(r", ", part.strip()):
        out.append(re.sub(r"^((?:[A-Z]\. ?)+)(.+)$", lambda m: f"{m.group(2)}, {m.group(1).strip()}", name.strip()))
    return [n for n in out if n]


def sponsors_from_text(ours):
    """Groups such as (Representatives Galvin, M. Klein) (Senator Thane), or Introduced by ... Senators ..."""
    top = re.sub(r"\s+", " ", ours[:2500])
    top = re.split(r" (?:A BILL for|AN ACT |A concurrent resolution)", top)[0]
    if "Introduced by" in top:
        top = top.split("Introduced by", 1)[1]
        groups = re.findall(r"(Representatives?|Senators?) (.+?)(?= Representatives? | Senators? | \(|$)", top)
    else:
        groups = re.findall(r"\((Representatives?|Senators?) ([^)]+)\)", top)
    if groups:
        out = [{"sponsor_name": n, "sponsor_type": "cosponsor", "chamber": kind[0].replace("R", "H")} for kind, part in groups for n in split_names(part)]
        out[0]["sponsor_type"] = "sponsor"
        return out
    agency = re.search(r"(Legislative Council|[\w ]+ Committee)\)?( ?\(.*?\))?", top)
    return [{"sponsor_name": re.sub(r"[()]", "", agency.group(0)).strip(), "sponsor_type": "committee"}] if agency else []


def sponsors_from_page(overview):
    block = re.search(r"<h5>Sponsors</h5>(.*?)<hr>", overview, re.S)
    if not block:
        return None
    entries = [e.strip() for e in re.sub(r"^Introduced by ", "", text(block.group(1))).replace(" ,", ",").split(",") if e.strip()]
    out = []
    for e in entries:
        m = re.match(r"(Rep|Sen)\. (.+)", e)
        if m:
            out.append({"sponsor_name": split_names(m.group(2))[0], "sponsor_type": "cosponsor" if out else "sponsor", "chamber": {"Rep": "H", "Sen": "S"}[m.group(1)]})
        else:
            out.append({"sponsor_name": e, "sponsor_type": "committee"})
    return out


def status_of(actions, kind):
    joined = " | ".join(a["action"] for a in actions)
    last = actions[-1]["action"]
    if re.search(r"veto", joined, re.I) and not re.search(r"(veto overrid|overrid\w* veto|passed over|veto not sustained)", joined, re.I):
        return "Vetoed"
    if re.search(r"Signed by Governor|Governor signed|without signature", joined, re.I):
        return "Enacted: Signed by Governor"
    if kind[1:] in ("CR", "MR", "JR") and re.search(r"Signed by President|Filed with Secretary of State", joined):
        return "Enacted: Resolution adopted by both chambers"
    return last


def words(x):
    return {w[:6] for w in re.findall(r"[a-z]{4,}", x.lower())}


def write(folder, name, data):
    file = f"{OUT}/{folder}/{name}.json"
    with open(file + ".tmp", "w") as f:
        json.dump(data, f, indent=2, ensure_ascii=False)
    os.replace(file + ".tmp", file)


def main():
    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        os.makedirs(f"{OUT}/{folder}", exist_ok=True)
    for folder in ("html", "journals"):
        os.makedirs(f"{CACHE}/{folder}", exist_ok=True)
    log, written = [], set()
    for b in csv.DictReader(open(f"{OUT}/ND_bills_to_process.csv")):
        uuid, notes, assembly = b["uuid"], [], ASSEMBLY[b["year"]]
        prefix, number = re.match(r"([A-Z]+)0*(\d+)$", b["bill_num"]).groups()
        kind = {"H": "HB", "S": "SB"}.get(prefix, prefix)
        row = dict.fromkeys(["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"], "")
        row["uuid"] = uuid
        log.append(row)
        base = f"{SITE}/assembly/{assembly}/regular"
        files = {k: f"{CACHE}/html/{assembly}_{k}{number}.html" for k in ("ba", "bo")}
        shown = lambda f: f"{kind} {number}" in text(open(f, errors="replace").read())
        if not (fetch(f"{base}/bill-actions/ba{number}.html", files["ba"], shown) and fetch(f"{base}/bill-overview/bo{number}.html", files["bo"], shown)):
            row["found"] = "NA"
            continue
        overview = open(files["bo"]).read()
        actions = parse_actions(open(files["ba"]).read())
        title = text(re.search(r"<h5>Title</h5>(.*?)</p>", overview, re.S).group(1))
        row.update(found="TRUE", page_title=title, actions=len(actions))
        ours = b["text_start"] + " " + (open(b["text_file"], errors="replace").read() if os.path.exists(b["text_file"]) else "")
        share = len(words(title) & words(ours)) / max(1, len(words(title)))
        if share < 0.6:
            row.update(same_bill="NA", note=f"title shares {share:.0%} of words with our text")
            continue
        row["same_bill"] = "TRUE"
        sponsors = sponsors_from_page(overview)
        if sponsors is None:
            sponsors = sponsors_from_text(ours)
            notes.append("sponsors from the bill text")
        status = status_of(actions, kind)
        votes = find_votes(kind + number, assembly, actions, notes)
        ids = {"uuid": uuid, "state": "ND", "session": assembly.split("-")[0] + "th Legislative Assembly (" + b["year"] + ")", "state_bill_id": kind + number}
        write("bill_metadata", uuid, {**ids, "title": title, "description": title, "status": status,
                                      "state_url": f"{base}/bill-actions/ba{number}.html", "votes_covered": "member"})
        write("bill_history", uuid, {**ids, "history": [
            {"date": a["date"], "action": {"H": "House: ", "S": "Senate: "}.get(a["chamber"], "") + a["action"]} for a in actions]})
        write("sponsors", uuid, {**ids, "sponsors": sponsors})
        for k, v in enumerate(votes, 1):
            name = f"{uuid}_{v['date'].replace('-', '')}_{k}"
            write("votes", name, {**ids, **v})
            written.add(name + ".json")
        row.update(status=status, sponsors=len(sponsors), votes=len(votes), member_votes=sum(bool(v["roll_call"]) for v in votes), note="; ".join(dict.fromkeys(notes)))
    stale = set(os.listdir(f"{OUT}/votes")) - written
    if stale:
        print("vote files no longer produced:", sorted(stale))
    with open(f"{OUT}/ND_scrape_log.csv", "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=list(log[0]))
        w.writeheader()
        w.writerows(log)
    print(sum(r["same_bill"] == "TRUE" for r in log), "of", len(log), "bills;", len(written), "votes,", sum(r["member_votes"] or 0 for r in log), "with members")


if __name__ == "__main__":
    main()
