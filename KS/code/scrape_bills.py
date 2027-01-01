##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build KS bill records (metadata, history, sponsors, votes), 2001-2008
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Source: the daily House and Senate journals on the legislature's historical data site. Every mention of a listed bill
# becomes a history row, and every roll call on it a vote. Bill numbers run across a two-year term.
# The journals are downloaded to KS/intermediate/journals when missing (about 220 MB). Needs curl and pdftotext.
# Usage (from the repo root): python3 KS/code/scrape_bills.py

import csv
import json
import os
import re
import subprocess
import time
from collections import Counter, defaultdict
from urllib.parse import unquote

csv.field_size_limit(10**9)
# BILL_FOLDER=KS/output_missing runs the bill list in that folder and writes there
OUT = os.environ.get("BILL_FOLDER", "KS/output")
CACHE = "KS/intermediate/journals"
SITE = "https://www.kslegislature.gov/historical_data/journals/"
LATE_APPROVALS = {"KS2001S218": 159}  # uuid: session law chapter
TERMS = {"2002": "2001_2002", "2004": "2003_2004", "2006": "2005_2006", "2008": "2007_2008", "2010": "2009_2010"}
# House and Senate resolutions, read by hand in the journals: title, sponsors, introduction, final status (None: from the history)
ARTICLE_5 = "A proposition to amend section {} of article 5 of the constitution of the state of Kansas, relating to {}"
PURGE = ("A concurrent resolution urging Congress to modify the provisions of the National Voter Registration Act of 1993 "
         "to simplify the procedure for removal of voters from voter registration lists")
RESOLUTIONS = {
    "KS2010SCR1622": (ARTICLE_5.format(2, "qualification of voters"), "Committee on Judiciary", "2010-01-14", "Adopted by both chambers; presented to the Secretary of State 2010-05-04"),
    "KS2009SCR1605": (ARTICLE_5.format(2, "qualification of voters"), "Committee on Ethics and Elections", "2009-01-28", None),
    "KS2002HCR5042": (ARTICLE_5.format(1, "qualifications of electors"), "Committee on Ethics and Elections", "2002-01-29", None),
    "KS2002HCR5044": (ARTICLE_5.format(1, "qualifications of electors"), "LARKIN", "2002-02-06", None),
    "KS2003HCR5005": (PURGE, "MILLER, F", "2003-01-28", "Conference committee report not adopted by the House 2004-05-04"),
    "KS2005HCR5004": (PURGE, "MILLER, F|DAHL|FABER|FREEBORN|GOICO|HUY|JOHNSON, E|MCCREARY|MCLELAND|MERRICK|MORRISON, JUDY|MYERS|PECK|POWERS|SIEGFREID",
                      "2005-01-18", "Adopted by both chambers; enrolled 2005-03-25"),
}
# The 2004 conference report on HCR 5005 replaced its text with a marriage amendment
MARRIAGE_VOTES = {("KS2003HCR5005", "S", "2004-05-01"), ("KS2003HCR5005", "H", "2004-05-04")}
MARRIAGE_NOTE = "the 2004 conference report replaced the text with a marriage amendment; the votes of 2004-05-01 (Senate) and 2004-05-04 (House) are on that"


# Downloads -----------------------------------------------------------------
def fetch(url, path):
    got = subprocess.run(["curl", "-sS", "-m", "180", "--retry", "3", "-A", "Mozilla/5.0", "-w", "%{http_code}", "-o", path + ".part", url],
                         capture_output=True, text=True, check=True).stdout
    time.sleep(0.6)
    if got != "200":
        raise RuntimeError(f"{url}: HTTP {got}")
    os.replace(path + ".part", path)


def load_journals(terms):
    """{term: [(date, chamber, text)]} in date order"""
    os.makedirs(CACHE, exist_ok=True)
    out = defaultdict(list)
    for folder, term in TERMS.items():
        if term not in terms:
            continue
        index = f"{CACHE}/index_{folder}.html"
        if not os.path.exists(index):
            fetch(f"{SITE}{folder}/", index)
        with open(index) as f:
            names = sorted({unquote(n) for n in re.findall(r'href="([^"/]+\.pdf)"', f.read())})
        for name in names:
            m = re.match(r"(20\d\d)_([HS])_Journal_(\d\d)(\d\d)\.pdf$", name)
            if not m:
                continue
            base = f"{CACHE}/{name[:-4]}"
            if not os.path.exists(base + ".txt"):
                if not os.path.exists(base + ".pdf"):
                    fetch(f"{SITE}{folder}/{name}", base + ".pdf")
                subprocess.run(["pdftotext", "-layout", base + ".pdf", base + ".txt"], check=True)
            with open(base + ".txt", errors="replace") as f:
                out[term].append((f"{m[1]}-{m[3]}-{m[4]}", m[2], f.read()))
        out[term].sort(key=lambda j: j[:2])
    return out


# Journal text --------------------------------------------------------------
def paragraphs(text):
    """[(heading, paragraph)]; line breaks inside a paragraph are kept as newlines"""
    out, heading = [], ""
    for line in text.replace("\f", "\n").split("\n"):
        s = line.strip()
        if not s or re.search(r"JOURNAL OF THE (HOUSE|SENATE)|^[A-Z]+ \d+, 200\d\s+\d+$|^\d+\s+[A-Z]+ \d+, 200\d$", s):
            continue
        indent = len(line) - len(line.lstrip())
        if re.fullmatch(r"[A-Z][A-Z ,.'’&\-]+", s) and len(s) > 5:
            heading = s
            out.append([heading, None])
        elif indent or not out or out[-1][1] is None:
            out.append([heading, s])
        else:
            out[-1][1] += "\n" + s
    return [(h, p) for h, p in out if p]


def unwrap(text, known=frozenset()):
    """Undo line breaks; a hyphen at a break is dropped unless the hyphenated word is a known name"""
    def join(m):
        whole = m[1] + m[2]
        if f"{m[1]}-{m[2]}" in known and whole not in known:
            return f"{m[1]}-{m[2]}"
        return whole if m[2][0].islower() or m[1] in ("Mc", "De", "Di", "O’") or whole in known else f"{m[1]}-{m[2]}"
    text = re.sub(r"([A-Za-z’]+)-\n([A-Za-z’]+)", join, text)
    return re.sub(r"\s+", " ", text.replace("\n", " ")).strip()


# Votes ---------------------------------------------------------------------
TALLY = re.compile(r"vote was: ?Yeas:? (\d+)[;,.]? ?Nays:? (\d+)[;,.]? ?Present (?:and|but) (?:Passing|not voting):? (\d+)[;,.]? ?Absent or Not Voting:? (\d+)", re.I)
LISTS = [("Yea", r"Yeas"), ("Nay", r"Nays"), ("NV", r"Present (?:and|but) (?:Passing|not voting)"), ("Absent", r"Absent or not voting")]
LIST_START = re.compile(r"(Yeas|Nays|Present (?:and|but) (?:Passing|not voting)|Absent or not voting): ?", re.I)


def clean_name(name):
    name = name.strip(" .")
    m = re.fullmatch(r"((?:[A-Z]\.|Jim|Judy) ?)(.+)", name)
    if m:
        return f"{m[2]}, {m[1].strip(' .')}".upper()
    m = re.fullmatch(r"(.+?),? ([A-Z])\.?", name)
    return (f"{m[1]}, {m[2]}" if m else name).upper()


def split_names(text):
    text = text.strip(" .")
    return [] if re.match(r"None\b", text, re.I) or not text else [clean_name(n) for n in re.split(r",(?! [A-Z](?:,|$))| and ", text) if n.strip(" .")]


def read_vote(paras, i, known):
    """Vote whose tally is paragraph i: tally, members and the index after the name lists"""
    tally = [int(n) for n in TALLY.search(unwrap(paras[i][1])).groups()]
    chunks, j, after = [], i + 1, None
    while j < len(paras) and len(chunks) < 12:
        text = unwrap(paras[j][1], known)
        if not LIST_START.match(text):
            break
        chunks.append(text)
        j += 1
    joined, roll = " ".join(chunks), []
    marks = list(LIST_START.finditer(joined))
    for m, following in zip(marks, marks[1:] + [None]):
        label = next(r for r, pattern in LISTS if re.match(pattern, m[1], re.I))
        roll += [{"name": n, "response": label} for n in split_names(joined[m.end():following.start() if following else None])]
    counts = Counter(r["response"] for r in roll)
    complete = [counts[r] for r, _ in LISTS] == tally and len({r["name"] for r in roll}) == len(roll)
    return tally, roll if complete else [], roll, j


# Mentions ------------------------------------------------------------------
PREFIX = r"(?:(?:(?:H|S|House|Senate)\.? )?Sub(?:stitute|\.)?,? (?:for )?)?"
ITEM = PREFIX + r"(?:[HS]B|[HS]CR|[HS]R) \d+"
AMENDED = r"(?:,? as (?:further )?amended)?"
SERIES = re.compile(rf"{ITEM}{AMENDED}(?:(?:[;,] (?:and )?| and ){ITEM}{AMENDED})+")
ACTION = re.compile(r"An act|amended|pass|report|refer|concur|accede|conference|approved|enrolled|engross|introduc|motion|calendar|advanced|adopt|"
                    r"stricken|veto|signature|withdrawn|committee|reject|became law|thereupon|^[A-Z][^.]{3,60}: ", re.I)
SPEECH = re.compile(r"^(?:MR|MADAM)\.? ?(?:VICE )?(?:SPEAKER|PRESIDENT|CHAIR)(?! and).*|\bI (?:vote|voted|rise|support|oppose|cannot|believe|am)\b|Explanation of Vote", re.S)


def only(text, bill):
    """Reduce lists of bills to the one of interest"""
    def keep(m):
        found = re.search(rf"{PREFIX}{bill}\b{AMENDED}", m[0])
        return found[0] if found else "…"
    return re.sub(r"…(?:[;, ]*…)+", "…", SERIES.sub(keep, text))


def shorten(text, bill, limit=300):
    text = only(text, bill)
    at = re.search(rf"\b{bill}\b", text)
    if at and at.start() > limit - 60:
        text = "… " + text[at.start() - 120:].split(" ", 1)[1]
    return text if len(text) <= limit else text[:limit].rsplit(" ", 1)[0] + " …"


def final_status(history):
    text = [h["action"] for h in history]
    joined = " | ".join(text)
    if re.search(r"veto was overridden|notwithstanding the Governor’s veto[^|]*the bill did pass", joined):
        return "Enacted over veto"
    if re.search(r"approved (?:on )?[A-Z][a-z]+ \d|became law without|without (?:my|the Governor’s) signature", joined, re.I):
        return "Enacted"
    if re.search(r"veto", joined, re.I):
        return "Vetoed"
    return text[-1] if text else None


def describe(before, between, result, key):
    """Question and outcome of a vote"""
    outcome = result if re.search(r"prevail|passed|did not pass|adopted|rejected|concurred|failed|sustained", result) and len(result) < 400 else ""
    if re.search(rf"{key}, An act", before) and not re.search(r"motion of|moved", before):
        return f"Final action: {outcome}" if "concurred" not in outcome else f"Concurrence in the other chamber's amendments: {outcome}"
    question = shorten(re.sub(r", An act.*|, the vote was.*", ".", before), key, 250)
    moved = [t for t in between if re.search(r"^(?:Senator|Rep\.) .*(?:moved|offered)|’s amendment", t)]
    if moved:
        question = f"{question if 'moved' in question else key + ':'} {moved[-1][:250].rstrip()}"
    return f"{question} {outcome}".strip()


def session_law(term, chapter, key):
    """Approval of a bill signed after the last journal, read from the session laws"""
    year = term[:4]
    path = f"KS/intermediate/{year}_chapter{chapter}.html"
    if not os.path.exists(path):
        fetch(f"https://www.kslegislature.gov/historical_data/sessionlaws/{term[-4:]}/{year}_O_SessionLaws_Chapter{chapter}.html", path)
    with open(path, errors="replace") as f:
        text = re.sub(r"\s+", " ", re.sub(r"<[^>]*>", " ", f.read()))
    house = {"H": "HOUSE", "S": "SENATE"}[key[0]]
    signed = re.search(r"Approved ([A-Z][a-z]+ \d+, 20\d\d)", text)
    if not re.search(rf"{house} BILL No\. {key[3:]}\b", text) or not signed:
        raise RuntimeError(f"chapter {chapter} is not {key}")
    return {"date": time.strftime("%Y-%m-%d", time.strptime(signed[1], "%B %d, %Y")), "action": f"{key} approved {signed[1]}; {year} Session Laws, chapter {chapter}"}


def sponsor_rows(by):
    if re.match(r"(?:Joint )?Committee", by):
        return [{"sponsor_name": by.upper(), "sponsor_type": "committee"}]
    names = re.sub(r"\b(?:Representatives?|Senators?)\b", "", by)
    return [{"sponsor_name": clean_name(n), "sponsor_type": "cosponsor" if i else "sponsor"}
            for i, n in enumerate(p for p in re.split(r",| and ", names) if p.strip(" ."))]


# Build ---------------------------------------------------------------------
def build(bill, journals, known):
    key = re.sub(r"^([HS])(CR)?0*(\d+)$", lambda m: f"{m[1]}{m[2] or 'B'} {m[3]}", bill["bill_num"])
    pattern = re.compile(rf"\b{key}\b")
    history, votes, sponsors, titles, notes = [], [], [], [], []
    for date, chamber, paras, flat in journals:
        house = {"H": "House", "S": "Senate"}[chamber]
        if not any(pattern.search(t) for t in flat):
            continue
        last = None
        for i, text in enumerate(flat):
            heading = paras[i][0]
            if TALLY.search(text):
                # the measure is named in the paragraph itself or the nearest one before it
                subject = next((k for k in range(i, max(-1, i - 30), -1) if re.search(ITEM, flat[k]) and not SPEECH.search(flat[k])
                                and not re.match(r"Yeas|Nays|Absent|Present", flat[k])), None)
                before = flat[subject] if subject is not None else ""
                tally, members, raw, after = read_vote(paras, i, known)
                result = flat[after] if after < len(flat) else ""
                named = [m for m in re.findall(ITEM, before)]
                # a longer list of bills is an introduction or calendar entry, not the question voted on
                if pattern.search(before) and len(named) == 1:
                    vote = {"chamber": chamber, "date": date, "description": describe(before, flat[subject + 1:i], result, key), "yeas": tally[0], "nays": tally[1], "other": tally[2] + tally[3], "roll_call": members}
                    if "reopen roll call" in before and votes:
                        votes.pop()
                        vote["description"] = "Conference committee report adopted (roll call reopened to change one vote)"
                        notes.append(f"{chamber} vote {date}: reopened roll call replaces the first count")
                    if not members:
                        notes.append(f"{chamber} vote {date}: names do not add up to the tally, tally only")
                    votes.append(vote)
            if not pattern.search(text) or SPEECH.search(text) and not re.search(r"submits the following report", text):
                continue
            title = re.search(rf"{key}, (?:An act|A concurrent|A RES).*", text, re.I)
            if title:
                titles.append(title[0][len(key) + 2:])
                by = re.search(r"[,;.] by ((?:Joint )?Committee .*|Representatives? .*|Senators? .*)$", title[0])
                if by and not sponsors:
                    sponsors = sponsor_rows(by[1].strip(" ."))
            if not ACTION.search(text) and not SERIES.search(text):
                continue
            label = heading.capitalize() if re.search(r"INTRODUC|REFERENCE|REPORT|MESSAGE|COMMITTEE|CONSENT|FINAL ACTION|CHANGE|MOTION|CONFERENCE|CONCUR|GOVERNOR|CALENDAR|WITHDRAW", heading) else ""
            when = date
            signed = re.search(r"approved (?:on )?([A-Z][a-z]+) (\d+), (20\d\d)", text)
            if signed:
                when = time.strftime("%Y-%m-%d", time.strptime(" ".join(signed.groups()), "%B %d %Y"))
            history.append({"date": when, "action": f"{house}: {label + ': ' if label else ''}{shorten(text, key)}", "text": None})
    return key, history, votes, sponsors, titles, notes


def resolution(uuid, history, votes):
    """Hand-read title and sponsors; adds the introduction and drops votes on appointments listed next to the resolution"""
    title, by, introduced, status = RESOLUTIONS[uuid]
    sponsors = sponsor_rows(by) if by.startswith("Committee") else [{"sponsor_name": n, "sponsor_type": "cosponsor" if i else "sponsor"} for i, n in enumerate(by.split("|"))]
    history = [{"date": h["date"], "action": h["action"]} for h in history]
    if not any("ntroduced" in h["action"] and h["date"] == introduced for h in history):
        history.insert(0, {"date": introduced, "action": f"{'House' if uuid[6] == 'H' else 'Senate'}: Introduced"})
    votes = [v for v in votes if "appointments be confirmed" not in v["description"]]
    for v in votes:
        if (uuid, v["chamber"], v["date"]) in MARRIAGE_VOTES:
            v["description"] = "Conference committee report (replaced the text with a marriage amendment): " + v["description"]
    return history, votes, sponsors, [title], status


def write(folder, name, ids, body):
    path = f"{OUT}/{folder}/{name}.json"
    with open(path + ".part", "w") as f:
        json.dump({**ids, **body}, f, indent=2, ensure_ascii=False)
    os.replace(path + ".part", path)


def main():
    with open(f"{OUT}/KS_bills_to_process.csv") as f:
        bills = list(csv.DictReader(f))
    raw = load_journals({b["term"] for b in bills})
    known = set()
    for days in raw.values():
        for _, _, text in days:
            known.update(re.findall(r"(?<=[,:] )(?:[A-Z]\. )?([A-Z][A-Za-z’\-]+[a-z])(?=[,.])", text))
    journals = {}
    for term, days in raw.items():
        journals[term] = []
        for date, chamber, text in days:
            paras = paragraphs(text)
            journals[term].append((date, chamber, paras, [unwrap(p, known) for _, p in paras]))
    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        os.makedirs(f"{OUT}/{folder}", exist_ok=True)
    log, produced = [], set()
    for bill in bills:
        uuid = bill["uuid"]
        key, history, votes, sponsors, titles, notes = build(bill, journals[bill["term"]], known)
        if uuid in LATE_APPROVALS:
            history.append(session_law(bill["term"], LATE_APPROVALS[uuid], key))
        history.sort(key=lambda h: h["date"])
        row = {"uuid": uuid, "found": "TRUE" if history else "FALSE", "same_bill": "", "page_title": "", "status": "", "sponsors": "", "actions": "", "votes": "", "member_votes": "", "note": ""}
        log.append(row)
        if not history:
            continue
        status = final_status(history)
        if uuid in RESOLUTIONS:
            history, votes, sponsors, titles, known_status = resolution(uuid, history, votes)
            status = known_status or status
            notes = [MARRIAGE_NOTE] if uuid == "KS2003HCR5005" else []
        titles = [re.sub(r",? (?:was|were) considered on final action.*|[,;.]? by (?:Joint )?(?:Committee|Representative|Senator|[A-Z]).*|\. HOUSE .*|\. SENATE .*", "", t) for t in titles]
        text = re.sub(r"<[^>]+>", " ", bill["text_start"])
        named = bool(re.search(rf"{'HOUSE' if key[0] == 'H' else 'SENATE'} BILL No\. {key[3:]}\b", text))
        ours = set(re.findall(r"[a-z]{4,}", text.partition("AN ACT")[2].lower()))
        words = [set(re.findall(r"[a-z]{4,}", t.lower())) for t in titles]
        shared = max((len(ours & w) / max(1, len(w)) for w in words), default=0)
        if not sponsors:  # the journal sometimes omits or garbles the sponsor; the bill prints it
            by = re.search(r"\bBy ((?:Joint )?Committee on .*?|(?:Representatives?|Senators?) .*?)(?: \d+-\d+)? AN ACT", text)
            sponsors = sponsor_rows(by[1]) if by else []
        row["page_title"] = titles[0] if titles else ""
        row["note"] = "; ".join(notes)
        if uuid not in RESOLUTIONS and (not named or shared < 0.5):
            row["note"] = f"could not be matched to our text (number printed: {named}, title words shared: {shared:.0%}); " + row["note"]
            continue
        row["same_bill"] = "TRUE"
        ids = {"uuid": uuid, "state": "KS", "session": bill["term"].replace("_", "-"), "state_bill_id": key.replace(" ", "")}
        write("bill_metadata", uuid, ids, {"title": titles[0], "description": titles[-1], "status": status, "state_url": f"{SITE}{bill['term'][-4:]}/", "votes_covered": "member"})
        write("bill_history", uuid, ids, {"history": history})
        write("sponsors", uuid, ids, {"sponsors": sponsors})
        for i, vote in enumerate(votes, 1):
            name = f"{uuid}_{vote['date'].replace('-', '')}_{i}"
            write("votes", name, ids, vote)
            produced.add(name + ".json")
        row.update(status=status, sponsors=len(sponsors), actions=len(history), votes=len(votes), member_votes=sum(bool(v["roll_call"]) for v in votes))
    with open(f"{OUT}/KS_scrape_log.csv", "w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=list(log[0]))
        writer.writeheader()
        writer.writerows(log)
    stale = set(os.listdir(f"{OUT}/votes")) - produced
    if stale:
        print("vote files no longer produced:", sorted(stale))
    print(sum(r["found"] == "TRUE" for r in log), "of", len(log), "bills found")


if __name__ == "__main__":
    main()
