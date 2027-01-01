##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape NE bills (metadata, history, sponsors, votes), 2001-2010
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Everything is read from the Legislative Journals (two volumes per legislature, 97th to 101st, and 103rd for one bill). Our copy of the
# official slip law shows whether a bill became law.
# Nebraska has one chamber, written as S.
# Downloads are cached in NE/intermediate.
# Usage (from the repo root): python3 -I NE/code/scrape_bills.py   (needs curl and pdftotext)

import csv, difflib, json, os, re, subprocess, time
from collections import Counter
from datetime import datetime

# BILL_FOLDER=NE/output_missing runs the bill list in that folder and writes there
OUT, CACHE = os.environ.get("BILL_FOLDER", "NE/output"), "NE/intermediate"
SITE = "https://nebraskalegislature.gov"
LEGISLATURE = {"2001_2002": 97, "2003_2004": 98, "2005_2006": 99, "2007_2008": 100, "2009_2010": 101, "2013_2014": 103}
MONTHS = "January|February|March|April|May|June|July|August|September|October|November|December"
ORDINAL = {97: "97th", 98: "98th", 99: "99th", 100: "100th", 101: "101st", 103: "103rd"}


def curl(*args):
    time.sleep(3)
    return subprocess.run(["curl", "-sSL", "--connect-timeout", "30", "--max-time", "600", "-A", "Mozilla/5.0", *args], capture_output=True).stdout


def fetch_pdf(path):
    """Local path of a journal PDF."""
    file = f"{CACHE}/journals/" + re.sub(r"^FloorDocs/|PDF/|Journal/", "", path).replace("/", "_")
    if os.path.exists(file):
        return file
    for attempt in range(4):
        code = curl("-o", file + ".part", "-w", "%{http_code}", f"{SITE}/{path}").decode()
        if code == "200" and subprocess.run(["pdfinfo", file + ".part"], capture_output=True).returncode == 0:
            os.replace(file + ".part", file)
            return file
        time.sleep(5 * (attempt + 1))
    raise RuntimeError(f"could not fetch {path}")


def pdf_text(file):
    txt = file[:-3] + "txt"
    if not os.path.exists(txt):
        subprocess.run(["pdftotext", "-layout", file, txt], stderr=subprocess.DEVNULL)
    return open(txt, errors="replace").read()


def squish(x):
    return re.sub(r"\s+", " ", x).strip()


# Journal ------------------------------------------------------------------
def segments(leg):
    """The journals of both sessions cut into pieces: {bill, header, date, lines}. bill is None outside a bill's entry."""
    out = []
    for session in ("r1", "r2"):
        text = pdf_text(fetch_pdf(f"FloorDocs/{leg}/PDF/Journal/{session}journal.pdf"))
        date, header, current = None, "", None
        for line in re.sub(r"(?<=ati) ve\b", "ve", text.replace("\f", "\n")).split("\n"):
            day = re.search(rf"DAY\s*[-–—·]\s*({MONTHS})\s*(\d+),?\s*(\d{{4}})|^\s+\w+day,\s+({MONTHS})\s+(\d+),\s*(\d{{4}})\s*$", line, re.I)
            if day:
                m, d, y = [g for g in day.groups() if g]
                date = datetime.strptime(f"{m.title()} {d} {y}", "%B %d %Y").strftime("%Y-%m-%d")
                if current:
                    current["turn"] = date
                continue
            if re.search(r"LEGISLATIVE JOURNAL\s*$|^\s*\d+\s+LEGISLATIVE JOURNAL", line):
                continue
            # the 2001-2002 scan damages some headings ("LEGISLA TIVE BILL 873"); one that is missed would pass its votes to the bill before it
            entry = re.match(r"[\s.\"]{0,5}LEG\W?IS[A-Z~}. ]{1,5}TIVE\s*(BILL|RESOLUTION)\b\.?\s*(.*)", line)
            title = re.match(r"\s{6,}([A-Z][A-Z'’]{3,}[A-Z '’&,-]*(?: ?[-–—·] ?.*)?)$", line)
            if entry:
                kind = "LB" if entry.group(1) == "BILL" else "LR"
                n = re.match(r"(\d+) ?([A-Z]{0,2})\s*[.,](.*)", entry.group(2))
                current = {"bill": kind + n.group(1) + n.group(2) if n else "number not readable", "header": header, "date": date, "turn": date, "lines": [n.group(3) if n else entry.group(2)]}
                out.append(current)
                continue
            if title and "PRESIDING" not in line:
                header = squish(title.group(1))
                named = set(re.findall(r"\b(L[BR]) ?(\d+[A-Z]{0,2})\b", header))
                current = {"bill": "".join(named.pop()) if len(named) == 1 else None, "header": header, "date": date, "turn": date, "lines": [header] if named else []}
                out.append(current)
                continue
            if current is None:
                current = {"bill": None, "header": header, "date": date, "turn": date, "lines": []}
                out.append(current)
            current["lines"].append(line if current["turn"] == current["date"] else "\x01" + current["turn"] + "\x01" + line)
    # pages before the first legislative day are front matter
    return [s for s in out if s["date"]]


def number(x):
    x = x.strip().replace("O", "0").replace("o", "0").replace("I", "1").replace("l", "1").replace("S", "5")
    return int(x) if x.isdigit() else None


BLOCK = re.compile(r"^\s*(Voting in the affirmative|Voting in the negative|Present and not voting|Excused and not voting|Absent and not voting|Not voting)[,.]\s*([\dOoIlS]+)\s*[:.]?\s*\.?\s*$")
RESPONSE = {"Voting in the affirmative": "Yea", "Voting in the negative": "Nay", "Excused and not voting": "Excused", "Absent and not voting": "Absent"}


def split_names(line):
    line = re.sub(r"[·•]", "", line)
    line = re.sub(r"Ow\.", "Dw.", line)
    line = re.sub(r"(,) ?(Dw|D)\.? ", r"\1 \2.  ", line + " ")
    out = []
    for cell in re.split(r"\s{2,}", line.strip()):
        cell = cell.strip()
        if cell:
            cell = cell.lstrip(",")
            out.extend([cell] if re.search(r", \S", cell) else cell.rstrip(",").split(" "))
    return [n for n in out if re.match(r"[A-Z]", n)]


def lines_with_dates(segment):
    for line in segment["lines"]:
        m = re.match("\x01(.*?)\x01(.*)$", line)
        yield (m.group(1), m.group(2)) if m else (segment["date"], line)


def named_votes(segment):
    """Roll calls printed with names inside one journal entry."""
    lines = list(lines_with_dates(segment))
    votes, k, floor = [], 0, 0
    while k < len(lines):
        m = BLOCK.match(lines[k][1])
        if not m or m.group(1) != "Voting in the affirmative":
            k += 1
            continue
        start, date = k, lines[k][0]
        sides, current = {}, None
        while k < len(lines):
            m = BLOCK.match(lines[k][1])
            if m:
                if m.group(1) in sides:
                    break
                current = m.group(1)
                sides[current] = [number(m.group(2)), []]
            elif lines[k][1].strip():
                n, who = sides[current]
                if n is None or len(who) >= n:
                    break
                who.extend(split_names(lines[k][1]))
            k += 1
        before = squish(" ".join(l for _, l in lines[floor:start]))
        after = squish(" ".join(l for _, l in lines[k:k + 8]))
        floor = k
        votes.append({"date": date, "sides": sides, "before": before, "after": after})
    return votes


def read_rosters(parts):
    """The legislature's senators: names printed in at least 100 of its roll calls."""
    seen = Counter(n for s in parts for v in named_votes(s) for _, who in v["sides"].values() for n in set(who))
    return [n for n, k in seen.items() if k >= 100]


def correct_scan(who, roster):
    """Scanning errors in the 2001-2002 volumes ('Bmning') become the one missing senator they resemble, if only one does."""
    missing = [n for n in roster if n not in who]
    out = []
    for name in who:
        if name not in roster:
            near = difflib.get_close_matches(name, missing, n=2, cutoff=0.6)
            if len(near) == 1 or len(near) == 2 and difflib.SequenceMatcher(None, name, near[0]).ratio() - difflib.SequenceMatcher(None, name, near[1]).ratio() > 0.15:
                name = near[0]
                missing.remove(name)
        out.append(name)
    return out


def adjourned(parts):
    """Date of the motion that postpones every bill left over at the end of the second session."""
    for s in reversed(parts):
        if re.search(r"[Aa]ll bills not otherwise disposed of", squish(" ".join(l for _, l in lines_with_dates(s)))):
            return s["date"]


def describe(vote, kind):
    tail = vote["before"][-700:]
    if re.search(r"Shall the (bill|resolution)[^?]{0,60}pass|Shall the resolution[^?]*\?", tail):
        override = "notwithstanding" in tail
        return "Veto override: Shall the bill pass notwithstanding the objections of the Governor?" if override else f"Final Reading: Shall the {'bill' if kind == 'LB' else 'resolution'} pass?"
    sentences = re.split(r"(?<=[.?])\s+(?=[A-Z\"])", tail)
    asked = sentences[-1]
    result = re.split(r"(?<=[a-z)])\.\s", vote["after"])[0]
    result = result if re.search(r"prevailed|failed|adopted|lost|[Aa]dvanced|sustained|became law", result) else ""
    return squish(asked + (" Result: " + result + "." if result else ""))[:400]


def count_votes(segment):
    """Votes the Journal prints as counts only: advancing the bill, amendments and motions. 'The motion prevailed' (calls of the house) is skipped."""
    text, dates = "", []
    for date, line in lines_with_dates(segment):
        dates.append((len(text), date))
        text += line.strip() + " "
    text = re.sub(r"\b(?:SENATOR|SPEAKER|PRESIDENT)((?: [A-Z]+)+) PRESIDING ", lambda m: " " * len(m.group(0)), text)
    advance = r"[Aa]dvanced? to (?:E ?& ?R|Enrollment and Review) ?(?:for )?(?:[Rr]eview|[Ee]ngrossment|[Ii]nitial)|[Ff]ailed to advance[^.]{0,80}?"
    other = r"(?:The|Committee) (?!motion (?:prevailed|failed))(?:[^.]|(?<=[A-Z])\.){3,160}?(?:adopted|lost|failed|prevailed)"
    for m in re.finditer(rf"(?:{advance}|{other})[^.]{{0,60}}? with (\d+)\W? \W?ayes?, (\d+)\W? nays?([^.]*)\.", text):
        vote = {"date": [d for pos, d in dates if pos <= m.start()][-1], "description": squish(m.group(0)), "yeas": int(m.group(1)), "nays": int(m.group(2)),
                "other": sum(int(x) for x in re.findall(r"(\d+) (?:present|excused|absent|not voting)", m.group(3)))}
        if vote["yeas"] + vote["nays"] + vote["other"] == 49:
            yield vote


OUTCOME = re.compile(r"Advanced to|failed to advance|declared passed|declared (?:the )?(?:bill )?(?:failed|lost)|(?:was|were) adopted|(?:amendment|motion)[^.]* (?:failed|lost|prevailed)|[Ii]ndefinitely postponed|[Bb]racketed|Laid over|Refe(?:rr|n)ed to the Executive Board|Pending\.|withdrawn|sustained|passed over")


def listed(kind, n, text):
    """Is the bill in one of the text's lists, such as 'LBs 58, 235, and 1072A'?"""
    word = "(?:LBs?|Legislative Bills?)" if kind == "LB" else "(?:LRs?|Legislative Resolutions?)"
    for m in re.finditer(rf"\b{word}((?:[\s,]|and|\d+ ?[A-Z]{{0,2}}e?\b)+)", text):
        if re.search(rf"(?<!\d){n}e?(?![\dA-Z])", m.group(1)):
            return True
    return False


def journal_history(bill, parts):
    kind, n = re.match(r"(L[BR])(\d+[A-Z]*)", bill).groups()
    rows = []
    for s in parts:
        if s["bill"] == bill:
            text, last = "", s["date"]
            pieces = []
            for date, line in lines_with_dates(s):
                if date != last:
                    pieces.append((last, text))
                    text, last = "", date
                text += line + "\n"
            pieces.append((last, text))
            for i, (date, text) in enumerate(pieces):
                if i == 0:
                    first = squish(re.split(r"\n\s*\n", text.strip())[0])
                    lead = first if re.search(r"Introduced by|Placed on|Title read|Considered|postponed|Read|Laid", first) else ""
                    if lead:
                        rows.append((date, re.split(r" (?:Standing|E & R|Committee)[^.]{0,20} amendments? to L[BR]", lead)[0][:300]))
                    elif re.search(r"FINAL READING", s["header"]):
                        rows.append((date, "Read on Final Reading"))
                    elif first == s["header"]:
                        rows.append((date, first))
                    text = text.strip()[len(re.split(r"\n\s*\n", text.strip())[0]):] if lead else text
                text = re.sub(r"(?ms)^\s*Voting in the affirmative.*?(?=^\s*(?:A constitutional|The |Having|Senator|Advanced|Failed|[A-Z][a-z]+ (?:moved|asked|offered))|\Z)", "", text)
                # numbered lines are amendment text
                flow = squish("\n".join(l for l in text.split("\n") if not re.match(r"\s*\d+\s(?!ayes?\b|nays?\b|present|excused|absent|not voting)", l)))
                flow = re.sub(r"\b(?:SENATOR|SPEAKER|PRESIDENT)(?: [A-Z]+)+ PRESIDING ", "", flow)
                flow = re.sub(r"Whereupon the President stated:.*?(?:title agreed to\.|$)", "", flow)
                for sentence in re.split(r"(?<=[a-z)\d])\.\s+(?=[A-Z])", flow):
                    if OUTCOME.search(sentence) and len(sentence) < 500:
                        rows.append((date, sentence.replace("Refened", "Referred").rstrip(".") + "."))
            continue
        if s["bill"] is not None:
            continue
        slot = None
        for date, line in lines_with_dates(s):
            # from 2007 a hearing date heads a list of bare bill numbers
            if re.match(r"\s*(?:Mon|Tues|Wednes|Thurs|Fri)day, .*\d{4}", line):
                slot = squish(line)
            elif slot and "HEARING" in s["header"] and re.match(rf"\s*{kind} ?{n}\s*(?:\(.*)?$", line):
                rows.append((date, "Notice of hearing: " + slot))
            row = re.match(rf"\s*{kind} ?{n}\s{{2,}}(\S.*)$", line)
            if row and "REFERENCE" in s["header"]:
                rows.append((date, "Referred to " + squish(row.group(1))))
            elif row and "HEARING" in s["header"]:
                rows.append((date, "Notice of hearing: " + squish(row.group(1))))
        if s["lines"]:
            for paragraph in re.split(r"\n\s*\n", "\n".join(l for _, l in lines_with_dates(s))):
                flat = squish(paragraph)
                if len(flat) > 2500 or not listed(kind, n, flat):
                    continue
                for pattern, label in ((r"correctly (?:re-?)?engrossed", "Correctly engrossed"), (r"correctly (?:re-?)?enrolled|presented to the Governor", "Enrolled and presented to the Governor"),
                                       (r"signed the following", "President or Speaker signed"), (r"received in my office|[Ss]igned (?:these|the following) bills", "Message from the Governor: signed")):
                    if re.search(pattern, flat) and not (label.startswith("Message") and re.search(r"without my signature|veto", flat)):
                        rows.append((s["date"], label))
                        break
    unique = []
    for r in sorted(rows, key=lambda r: r[0]):
        if r not in unique:
            unique.append(r)
    return unique


def introduction(bill, parts):
    """Introducers and title from the bill's first entry."""
    for s in parts:
        text = "\n".join(l for _, l in lines_with_dates(s))
        if s["bill"] == bill and re.match(r"\s*Introduced by", text):
            chunks = re.split(r"\n\s*\n", text.strip())
            title = next((squish(c) for c in chunks if re.match(r"\s*A BILL FOR", c)), None)
            if title is None:
                title = squish(" ".join(chunks[1:3]))[:600]
            return re.sub(r"^Introduced by ", "", squish(chunks[0])), title
    return None, None


def parse_introducers(entry):
    """'Thompson, 14; Dw. Pedersen, 39' or 'X Committee: Schimek, 27, Chairperson; ...' to sponsor rows."""
    out = []
    entry = re.sub(r"[;,]? at the request of the Governor", "", entry or "").rstrip(". ")
    committee = re.match(r"([^:;\d]*Committee)\s*[:;,]?\s*(.*)", entry)
    if committee:
        out.append({"sponsor_name": committee.group(1).strip(), "sponsor_type": "committee"})
        entry = committee.group(2)
    for part in re.split(r"[;:]", entry):
        name = re.sub(r"^and |[,.]?\s*\d.*$", "", part.strip()).strip(" ,.")
        if re.match(r"[A-Z]", name):
            name = re.sub(r"^((?:[A-Z]\w?\. ?)+)(.+)$", lambda m: f"{m.group(2)}, {m.group(1).strip()}", name)
            out.append({"sponsor_name": name, "sponsor_type": "cosponsor" if out else "sponsor"})
    return out


def added_introducers(bill, parts):
    kind, n = re.match(r"(L[BR])(\d+[A-Z]*)", bill).groups()
    added, removed = [], []
    for s in parts:
        if "ointroducer" not in s["header"]:
            continue
        flat = squish(" ".join(l for _, l in lines_with_dates(s)))
        for sentence in re.split(r"(?<=\.)\s+(?=Senators? )", flat):
            if not re.search(rf"{kind}s? ?[^.]*?(?<!\d){n}(?![\dA-Z])", sentence):
                continue
            who = re.match(r"Senators? (.+?) (?:asked|withdrew)", sentence)
            if who:
                names = [x.strip() for x in re.split(r", (?:and )?| and ", who.group(1)) if x.strip()]
                (removed if "withdr" in sentence else added).extend(re.sub(r"^(Dw|D)\. (.+)$", r"\2, \1.", x) for x in names)
    return [n for n in dict.fromkeys(added) if n not in removed]


# Assemble -----------------------------------------------------------------
def words(x):
    return {w[:6] for w in re.findall(r"[a-z]{4,}", x.lower())} - {"relati", "revise", "statut", "nebras", "sectio", "amend", "provis", "change", "harmon", "origin", "repeal", "reissu"}


def write(folder, name, data):
    file = f"{OUT}/{folder}/{name}.json"
    with open(file + ".tmp", "w") as f:
        json.dump(data, f, indent=2, ensure_ascii=False)
    os.replace(file + ".tmp", file)


def main():
    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        os.makedirs(f"{OUT}/{folder}", exist_ok=True)
    for folder in ("journals",):
        os.makedirs(f"{CACHE}/{folder}", exist_ok=True)
    bills = list(csv.DictReader(open(f"{OUT}/NE_bills_to_process.csv")))
    keys = []
    for b in bills:
        prefix, n, suffix = re.match(r"(LR|L)0*(\d+)([A-Z]*)$", b["bill_num"]).groups()
        keys.append((LEGISLATURE[b["term"]], {"L": "LB"}.get(prefix, prefix) + n + suffix))
    journal = {leg: segments(leg) for leg in sorted({k[0] for k in keys})}
    rosters = {leg: read_rosters(journal[leg]) for leg in journal}
    log, written = [], set()
    for b, (leg, bill) in zip(bills, keys):
        uuid, notes, parts = b["uuid"], [], journal[leg]
        row = dict.fromkeys(["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"], "")
        row["uuid"] = uuid
        log.append(row)
        twins = [x["uuid"] for x, k in zip(bills, keys) if k == (leg, bill) and x["uuid"] != uuid]
        if twins:
            notes.append("same bill as " + ", ".join(twins))
        entry, title = introduction(bill, parts)
        if entry is None:
            row.update(found="NA", note="no introduction found in the journal")
            continue
        ours = b["text_start"] + " " + (open(b["text_file"], errors="replace").read() if os.path.exists(b["text_file"]) else "")
        share = len(words(title) & words(ours)) / max(1, len(words(title)))
        sponsors = parse_introducers(entry)
        first = sponsors[0]["sponsor_name"].split(",")[0] if sponsors else ""
        row.update(found="TRUE", page_title=title)
        if b["text_start"] and share < 0.5 and first.split(" ")[0].lower() not in b["text_start"].lower():
            row.update(same_bill="NA", note=f"title shares {share:.0%} of words with our text and the introducer differs")
            continue
        row["same_bill"] = "TRUE"
        if b["text_start"] and share < 0.7:
            notes.append(f"title shares {share:.0%} of words with our text; introducer matches")
        have = {s["sponsor_name"] for s in sponsors}
        sponsors += [{"sponsor_name": n, "sponsor_type": "cosponsor"} for n in added_introducers(bill, parts) if n not in have]

        votes, recorded = [], []
        for s in parts:
            if s["bill"] != bill:
                continue
            for v in named_votes(s):
                yea, nay = v["sides"].get("Voting in the affirmative"), v["sides"].get("Voting in the negative")
                if not yea or not nay or yea[0] is None or nay[0] is None:
                    notes.append(f"{v['date']} unreadable roll call, left out")
                    continue
                roll = [{"name": n, "response": RESPONSE.get(side, "NV")} for side, (count, who) in v["sides"].items() for n in who]
                fixed = correct_scan([r["name"] for r in roll], rosters[leg])
                roll = [{"name": n, "response": r["response"]} for n, r in zip(fixed, roll)]
                good = all(len(who) == count for count, who in v["sides"].values()) and len(set(fixed)) == len(fixed) and set(fixed) <= set(rosters[leg])
                if not good:
                    notes.append(f"{v['date']} names do not match the tally {yea[0]}-{nay[0]}, tally only")
                votes.append({"chamber": "S", "date": v["date"], "description": describe(v, bill[:2]), "yeas": yea[0], "nays": nay[0],
                              "other": sum(c or 0 for side, (c, _) in v["sides"].items() if not side.startswith("Voting")), "roll_call": roll if good else []})
                recorded.append(votes[-1])
            for t in count_votes(s):
                if not any(v["date"] == t["date"] and (v["yeas"], v["nays"]) == (t["yeas"], t["nays"]) for v in recorded):
                    votes.append({"chamber": "S", **t, "roll_call": []})
        votes.sort(key=lambda v: v["date"])

        history = journal_history(bill, parts)
        passed = [v for v in votes if v["description"].startswith(("Final Reading", "Veto override"))]
        for v in passed:
            at = next((k for k, r in enumerate(history) if r == (v["date"], "Read on Final Reading") and "notwithstanding" not in v["description"]), len(history) - 1)
            history.insert(at + 1, (v["date"], f"{v['description']} {v['yeas']}-{v['nays']}-{v['other']}"))
        # our copies of passed bills are the official slip laws, which open with the approval line
        history.sort(key=lambda r: r[0])
        law = re.search(rf"(Approved by the Governor|Passed over the Governor.s veto|Became law without[^.\d]*) ?(?:on )?((?:{MONTHS}) \d+, ?\d{{4}})", b["text_start"])
        if law:
            day = datetime.strptime(re.sub(r", ?", ", ", law.group(2)), "%B %d, %Y").strftime("%Y-%m-%d")
            history = [r for r in history if not r[1].startswith("Message from the Governor")] + [(day, law.group(1))]
            history.sort(key=lambda r: r[0])
        elif passed:
            notes.append("has a Final Reading vote but our text has no approval line")
        elif bill.startswith("LB") and not re.search(r"ndefinitely postponed|withdrawn", history[-1][1]) and adjourned(parts):
            history.append((adjourned(parts), "Indefinitely postponed with all bills not otherwise disposed of"))
        status = f"Enacted: {law.group(1)} {law.group(2)}" if law else history[-1][1]
        url = f"{SITE}/FloorDocs/{leg}/PDF/{'Slip' if law else 'Intro'}/{bill}.pdf"
        if status.startswith("Enacted") and not passed:
            notes.append("enacted but no Final Reading roll call found")
        ids = {"uuid": uuid, "state": "NE", "session": f"{ORDINAL[leg]} Legislature", "state_bill_id": bill}
        write("bill_metadata", uuid, {**ids, "title": title, "description": title, "status": status, "state_url": url, "votes_covered": "member"})
        write("bill_history", uuid, {**ids, "history": [{"date": d, "action": a} for d, a in history]})
        write("sponsors", uuid, {**ids, "sponsors": sponsors})
        for k, v in enumerate(votes, 1):
            name = f"{uuid}_{v['date'].replace('-', '')}_{k}"
            write("votes", name, {**ids, **v})
            written.add(name + ".json")
        row.update(status=status, sponsors=len(sponsors), actions=len(history), votes=len(votes), member_votes=sum(bool(v["roll_call"]) for v in votes), note="; ".join(dict.fromkeys(notes)))
    stale = set(os.listdir(f"{OUT}/votes")) - written
    if stale:
        print("vote files no longer produced:", sorted(stale))
    with open(f"{OUT}/NE_scrape_log.csv", "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=list(log[0]))
        w.writeheader()
        w.writerows(log)
    print(sum(r["same_bill"] == "TRUE" for r in log), "of", len(log), "bills;", len(written), "votes,", sum(r["member_votes"] or 0 for r in log), "with members")


if __name__ == "__main__":
    main()
