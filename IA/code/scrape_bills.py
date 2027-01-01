##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape IA bills (metadata, history, sponsors, votes), 2001-2008
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Bill histories give status, sponsors and tallies; member votes are read from the journal pages they cite.
# 2001-2002 journals are only published as year volumes. Downloads are cached in IA/intermediate.
# Usage (from the repo root): python3 -I IA/code/scrape_bills.py   (needs curl and pdftotext)

import csv, html, json, os, re, subprocess, time
from collections import Counter, defaultdict
from datetime import datetime

# BILL_FOLDER=IA/output_missing runs the bill list in that folder and writes there
OUT, CACHE = os.environ.get("BILL_FOLDER", "IA/output"), "IA/intermediate"
SITE = "https://www.legis.iowa.gov"
GA = {"2001_2002": 79, "2003_2004": 80, "2005_2006": 81, "2007_2008": 82}
VOLUMES = {("H", 2001): "YHJL/855148", ("H", 2002): "YHJL/855150", ("S", 2001): "YSJL/855316", ("S", 2002): "YSJL/855319"}
CHAMBER = {"H": "House", "S": "Senate"}
MONTHS = "JANUARY|FEBRUARY|MARCH|APRIL|MAY|JUNE|JULY|AUGUST|SEPTEMBER|OCTOBER|NOVEMBER|DECEMBER"
FLOOR = re.compile(r"pass|lost|adopt|reconsid|suspen|ruled|point of order|substitut|concur|refus|fail|defer|motion|withdrawn|veto|amended", re.I)


def fetch(path, file, ok):
    if os.path.exists(file):
        return True
    for attempt in range(4):
        time.sleep(1 + 5 * attempt)
        subprocess.run(["curl", "-sSL", "-f", "-A", "Mozilla/5.0", "-o", file + ".part", SITE + path])
        if os.path.exists(file + ".part") and ok(file + ".part"):
            os.replace(file + ".part", file)
            return True
    print("  fetch failed:", path)
    return False


def is_history(file):
    return "Bill History for" in open(file, errors="replace").read()


def is_pdf(file):
    return subprocess.run(["pdfinfo", file], capture_output=True).returncode == 0


def text(x):
    return re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", x))).strip()


def journal_lines(name):
    """Journal text as (date, line) pairs without page headers; name is HJNL/20040406_HJNL or a year volume."""
    base = f"{CACHE}/journals/{name.replace('/', '_') if name[0] == 'Y' else os.path.basename(name)}"
    if not fetch(f"/docs/publications/{name}.pdf", base + ".pdf", is_pdf):
        return None
    if not os.path.exists(base + ".txt"):
        subprocess.run(["pdftotext", "-layout", base + ".pdf", base + ".txt"], stderr=subprocess.DEVNULL)
    date = datetime.strptime(name[5:13], "%Y%m%d").strftime("%Y-%m-%d") if name[0] != "Y" else None
    lines = []
    for line in open(base + ".txt", errors="replace").read().replace("\f", "\n").split("\n"):
        if re.search(r"\bDay\b", line):
            found = re.search(rf"\b({MONTHS})\s+(\d+),\s*(\d{{4}})", line)
            if found and name[0] == "Y":
                date = datetime.strptime(" ".join(found.groups()), "%B %d %Y").strftime("%Y-%m-%d")
            if found or re.search(r"JOURNAL\s+OF\s+THE", line):
                continue
        lines.append((date, line.rstrip()))
    return lines


# Roll calls ---------------------------------------------------------------
HEAD = re.compile(
    r"(?:^|(?<=\.)) *(?:The +)?(ayes|yeas|nays|absent or not voting|absent|present|excused|not voting)\b"
    r" *(?:were)? *(?:,|and)? *(none|\d+) *([:.,]|$)", re.I)


def names_in(line):
    line = re.sub(r"^\s+", "", line)
    # the longest names run into the next column
    line = re.sub(r"(Engelenhoven|Kroeschell) (?=[A-Z])", r"\1  ", line)
    if re.search(r",.*,| and |\.$", line) and not re.search(r"\S {2,}\S", line) and not re.fullmatch(r"[A-Z][\w' .-]+, (?:[A-Z]\.)+", line):
        parts = re.split(r",? and |, (?![A-Z]\.)", line.rstrip("."))
    else:
        parts = re.split(r" {2,}", line)
    out = []
    for x in parts:
        x = re.sub(r",? *(Spkr\.?|Presiding)$|^(Mr|Madam)\.? (Speaker|President)$", "", x.strip()).strip(" ,")
        x = re.sub(r"^\((.*)\)$", r"\1", x)
        # the 2001-2002 volumes are letter-spaced in places ("G rundberg")
        x = re.sub(r" +(?=[a-z'’])", "", x).replace("’", "'")
        x = {"Carman": "Garman"}.get(x, x)
        if x:
            out.append(x)
    return out


def parse_rolls(lines):
    """Every roll call printed with names: date, question, bill, counts and names by side."""
    rolls = []
    for i, (date, line) in enumerate(lines):
        if not re.search(r"On the question", line):
            continue
        question, j = [], i
        while j < len(lines) and j < i + 9 and not HEAD.search(lines[j][1]):
            question.append(lines[j][1].strip())
            j += 1
        if j >= len(lines) or j == i + 9:
            continue
        sides, current, blank = {}, None, 0
        while j < len(lines):
            line = lines[j][1]
            pieces, last = [], 0
            for m in HEAD.finditer(line):
                pieces.append((line[last:m.start()], m))
                last = m.end()
            for before, m in pieces:
                if before.strip() and current:
                    sides[current][1].extend(names_in(before))
                current = m.group(1).lower()
                current = {"ayes": "Yea", "yeas": "Yea", "nays": "Nay"}.get(current, current)
                if current in sides:
                    current = None
                    break
                sides[current] = [0 if m.group(2).lower() == "none" else int(m.group(2)), []]
            rest = line[last:]
            if current is None:
                break
            if rest.strip() == "Presiding":
                j += 1
                continue
            done = len(sides[current][1]) >= sides[current][0]
            if rest.strip():
                if done and not pieces:
                    break
                if not done:
                    sides[current][1].extend(names_in(rest))
            j += 1
        q = re.sub(r"\s+", " ", " ".join(question))
        bill = re.findall(r"\(?\b([HS]) ?\. ?(F|J ?\. ?R|C ?\. ?R|R) ?\. ?(\d+)\)?", q)
        rolls.append({
            "date": date, "question": q,
            "bill": {a + re.sub(r"\W", "", b) + n for a, b, n in bill},
            "sides": sides})
    return rolls


_rolls = {}


def rolls_in(name):
    if name not in _rolls:
        lines = journal_lines(name)
        _rolls[name] = None if lines is None else parse_rolls(lines)
    return _rolls[name]


# Bill page ----------------------------------------------------------------
def parse_page(file):
    page = open(file, errors="replace").read()
    page = page[page.find("Bill History for"):]
    head, table = page.split("billActionTable", 1)
    table = table[:table.find("</table")]
    by = re.search(r'<div class="divideVert">\s*By\s(.*?)</div>', head, re.S)
    title = re.search(r'margin-left:10px;">(?:\s*<div class="divideVert">.*?</div>)?\s*<div>(.*?)</div>\s*</div>', head, re.S)
    actions = []
    for row in re.findall(r"<tr>.*?</tr>", table, re.S):
        cells = [text(c) for c in re.findall(r"<td.*?</td>", row, re.S)]
        if len(cells) < 2 or "END OF" in cells[-1] or not cells[-1]:
            continue
        # a row without a date continues the one above
        if cells[0]:
            date = datetime.strptime(cells[0], "%B %d, %Y").strftime("%Y-%m-%d")
        cite = re.search(r"\b([HS]) ?\. ?J ?\. ?(\d+)", cells[-1])
        action = re.sub(r"\s+([.,])", r"\1", cells[-1])
        said = re.search(r"Passed (House|Senate)|Message from (House|Senate)", action)
        actions.append({
            "date": date, "action": action, "chamber": cite.group(1) if cite else (said.group(1)[0] if said and said.group(1) else None),
            "page": int(cite.group(2)) if cite else None,
            "pdf": re.findall(r"/docs/publications/([HS]JNL/[^\"#]+)\.pdf", row)})
    return text(head.split("</a>")[0].split(">")[-1]), by and text(by.group(1)), title and text(title.group(1)), actions, text(head)


_squashed = {}


def sponsor_list(by):
    """'Hogg, T. Taylor and Van Fossen of Scott' to surname-first names."""
    if not by:
        return []
    if re.search(r"COMMITTEE", by, re.I):
        return [{"sponsor_name": by.title().replace(" On ", " on ").replace(" And ", " and "), "sponsor_type": "committee"}]
    names = [n.strip() for n in re.split(r",(?!\s*(?:[A-Z]\. ?)+(?:,|\s+and\b|$))\s*(?:and\s+)?|\s+and\s+", by) if n.strip()]
    out = []
    for name in names:
        name = re.sub(r" of [A-Z]\w+$", "", name)
        name = re.sub(r"\bMc([a-z])", lambda m: "Mc" + m.group(1).upper(), name)
        name = re.sub(r"^((?:[A-Z]\. ?)+) ?(.+)$", r"\2, \1", name).strip()
        out.append({"sponsor_name": name, "sponsor_type": "cosponsor" if out else "sponsor"})
    return out


def surname(name):
    return re.sub(r"[^a-z]", "", re.sub(r"\b[A-Z]\.|,.*| of [A-Z]\w+$", "", name).lower())


def sponsor_from_journal(kind, number, actions, page):
    """Sponsors in the journal's introduction entry, lead first, spelled as on the page where the page has them."""
    first = actions[0]
    volume = VOLUMES.get((first["chamber"], int(first["date"][:4])))
    lines = journal_lines(volume) if volume else None
    if not lines:
        return None
    # the scanned volumes space letters out, so match without spaces
    if volume not in _squashed:
        _squashed[volume] = re.sub(r"\s+", "", "".join(l for _, l in lines))
    name = {"SF": "SenateFile", "HF": "HouseFile", "SJR": "SenateJointResolution", "HJR": "HouseJointResolution"}[kind]
    found = set(re.findall(rf"{name}{number},by([^;:]{{3,300}}?),an?(?:bill|jointresolution)", _squashed[volume]))
    if len(found) != 1:
        return None
    by = found.pop()
    if by.lower().startswith("committee"):
        return page
    spelled = {surname(n["sponsor_name"]): n["sponsor_name"].split(",")[0] for n in sponsor_list(page)}
    names = []
    for n in re.split(r",(?:and(?=[A-Z]))?|(?<=[a-z])and(?=[A-Z])", by):
        initials, last = re.match(r"((?:[A-Z]\.)*)(.+)", n).groups()
        names.append(f"{initials} {spelled.get(surname(last), last)}".strip())
    return ", ".join(names)


def sponsor_from_heading(page, bill_text):
    """The site prints some members under another name (Young for Hogg); the bill's heading has the right one."""
    heading = re.search(r"(?:FILE|RESOLUTION)(?: NO\.)?\s+BY\s+(.+?)\s*(?:\(|Passed|A Concurrent)", bill_text)
    if not heading:
        return page
    printed = sponsor_list(heading.group(1).replace("=", "-"))
    shown = sponsor_list(page)
    if len(printed) != len(shown) or printed[0]["sponsor_type"] == "committee":
        return page
    names = []
    for h, p in zip(printed, shown):
        last, _, initials = p["sponsor_name"].partition(", ")
        head_last, _, head_initials = h["sponsor_name"].partition(", ")
        if surname(last) != surname(head_last):
            last, initials = head_last.title(), ""
        names.append(f"{initials or head_initials} {last}".strip())
    return ", ".join(names)


def status_of(actions, kind, head):
    joined = " | ".join(a["action"] for a in actions)
    if re.search(r"vetoed", joined, re.I) and not re.search(r"item veto", joined, re.I):
        return "Vetoed"
    if re.search(r"Signed by Governor|Became law|Item veto", joined, re.I):
        return "Enacted: Signed by Governor"
    if "JR" in kind and re.search(r"Secretary of State", joined + head):
        return "Enacted: Joint resolution passed and sent to Secretary of State"
    if "CR" in kind and re.search(r"(House|H\.J\.).*adopted|adopted.*(House|H\.J\.)", joined) and re.search(r"Resolution adopted.*S\.J\.", joined) and re.search(r"Resolution adopted[^|]*H\.J\.", joined):
        return "Enacted: Resolution adopted by both chambers"
    return actions[-1]["action"] if actions else None


def words(x):
    drop = {"relat", "provi", "inclu", "effec", "appli", "amend", "bill", "secti", "there", "const"}
    return {w[:5] for w in re.findall(r"[a-z]{4,}", (x or "").lower())} - drop


def write(folder, name, data):
    file = f"{OUT}/{folder}/{name}.json"
    with open(file + ".tmp", "w") as f:
        json.dump(data, f, indent=2, ensure_ascii=False)
    os.replace(file + ".tmp", file)


def votes_for(kind, number, actions, notes):
    me = kind + number
    sources = defaultdict(set)
    for a in actions:
        if not FLOOR.search(a["action"]) or not a["chamber"]:
            continue
        if a["pdf"]:
            sources[a["chamber"]] |= set(a["pdf"])
        elif (a["chamber"], int(a["date"][:4])) in VOLUMES:
            sources[a["chamber"]].add(VOLUMES[(a["chamber"], int(a["date"][:4]))])
    dates = {a["date"] for a in actions}
    votes, missing = [], False
    for chamber, names in sources.items():
        for name in sorted(names):
            rolls = rolls_in(name)
            if rolls is None:
                missing = True
                notes.append(f"journal {name} unavailable")
                continue
            for r in rolls:
                if r["bill"] != {me} or not {"Yea", "Nay"} <= set(r["sides"]):
                    continue
                if r["date"] not in dates:
                    notes.append(f"roll call on {r['date']} not in the history, skipped")
                    continue
                roll, good = [], True
                for side, (n, who) in r["sides"].items():
                    response = {"Yea": "Yea", "Nay": "Nay", "absent": "Absent", "excused": "Excused"}.get(side, "NV")
                    if len(who) == n:
                        roll += [{"name": w, "response": response} for w in who]
                    elif response in ("Yea", "Nay"):
                        good = False
                if max(Counter(x["name"] for x in roll).values(), default=0) > 1:
                    good = False
                if not good:
                    notes.append(f"{r['date']} {chamber} names do not match the tally, tally only")
                q = re.sub(r"^.*?On the question,? *|,? *(the )?vote was:?$", "", r["question"]).strip(" ,")
                q = re.sub(r"a ?m ?e ?n ?d ?m ?e ?n ?t", "amendment", q)
                q = re.sub(r"\b([HS]) ?[–—-] ?(?=\d)", r"\1-", q)
                votes.append({
                    "chamber": chamber, "date": r["date"], "description": re.sub(r"[“”]", '"', q),
                    "yeas": r["sides"]["Yea"][0], "nays": r["sides"]["Nay"][0],
                    "other": sum(n for s, (n, _) in r["sides"].items() if s not in ("Yea", "Nay")),
                    "roll_call": roll if good else []})
    # Each passage tally in the history must have its journal roll call; otherwise keep the tally alone
    for a in actions:
        m = re.search(r"(?:ayes|yeas) (\d+), nays (\d+|none)", a["action"])
        if not m:
            continue
        yeas, nays = int(m.group(1)), 0 if m.group(2) == "none" else int(m.group(2))
        if not any(v["chamber"] == a["chamber"] and v["date"] == a["date"] and (v["yeas"], v["nays"]) == (yeas, nays) for v in votes):
            notes.append(f"{a['date']} {a['chamber']} {yeas}-{nays} from the history has no matching journal roll call")
            same_day = [v for v in votes if v["chamber"] == a["chamber"] and v["date"] == a["date"] and "pass" in v["description"]]
            if not same_day:
                votes.append({"chamber": a["chamber"], "date": a["date"], "description": a["action"], "yeas": yeas, "nays": nays, "other": 0, "roll_call": []})
    unique = []
    for v in votes:
        if v not in unique:
            unique.append(v)
    return sorted(unique, key=lambda v: v["date"]), missing


def main():
    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        os.makedirs(f"{OUT}/{folder}", exist_ok=True)
    for folder in ("html", "journals"):
        os.makedirs(f"{CACHE}/{folder}", exist_ok=True)
    bills = list(csv.DictReader(open(f"{OUT}/IA_bills_to_process.csv")))
    parsed = []
    for b in bills:
        prefix, number = re.match(r"([A-Z]+)0*(\d+)$", b["bill_num"]).groups()
        parsed.append(({"H": "HF", "S": "SF"}.get(prefix, prefix), number, GA[b["term"]]))
    log, written = [], set()
    for b, (kind, number, ga) in zip(bills, parsed):
        uuid, notes = b["uuid"], []
        row = dict.fromkeys(["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"], "")
        row["uuid"] = uuid
        log.append(row)
        file = f"{CACHE}/html/{ga}_{kind}{number}.html"
        path = f"/legislation/billTracking/billHistory?billName={kind}{number}&ga={ga}"
        if not fetch(path, file, is_history):
            row["found"] = "NA"
            continue
        heading, by, title, actions, head = parse_page(file)
        row.update(found="TRUE", page_title=title, actions=len(actions))
        ours = open(b["text_file"], errors="replace").read() if os.path.exists(b["text_file"]) else b["text_start"] or b["title"]
        share = len(words(title) & words(ours)) / max(1, len(words(title)))
        twins = [x["uuid"] for x, p in zip(bills, parsed) if p == (kind, number, ga) and x["uuid"] != uuid]
        if twins:
            notes.append("same bill as " + ", ".join(twins))
        if share < 0.75:
            notes.append(f"title shares {share:.0%} of words with our text")
        row["same_bill"] = "TRUE"
        on_page = by
        if ga == 79:
            # 2001-2002 pages print a broken sponsor or list people who were not members
            found = sponsor_from_journal(kind, number, actions, by)
            if not found:
                notes.append("no introduction entry in the journal, sponsors from the page")
            by = found or by
        elif by and "COMMITTEE" not in by.upper():
            by = sponsor_from_heading(by, ours)
        if not by:
            notes.append("sponsor not shown by the source")
        if not by:
            # the bill's own heading: SENATE FILE BY COMMITTEE ON STATE GOVERNMENT (SUCCESSOR TO ...)
            heading_by = re.search(r"(?:FILE|RESOLUTION)(?: NO\.)?\s+BY\s+(.+?)\s*(?:\(|Passed)", b["text_start"])
            if heading_by:
                by = heading_by.group(1).title().replace("Committee", "COMMITTEE")
                notes[-1] = "sponsor from the bill text"
        sponsors = sponsor_list(by)
        if on_page and {surname(n["sponsor_name"]) for n in sponsors} != {surname(n["sponsor_name"]) for n in sponsor_list(on_page)}:
            notes.append(f"page lists {on_page}; sponsors from the {'journal' if ga == 79 else 'bill heading'}")
        status = status_of(actions, kind, head)
        votes, missing = votes_for(kind, number, actions, notes)
        covered = "tally" if missing else "member"
        ids = {"uuid": uuid, "state": "IA", "session": f"{ga}th General Assembly" if ga != 82 else "82nd General Assembly", "state_bill_id": kind + number}
        write("bill_metadata", uuid, {**ids, "title": title, "description": title, "status": status, "state_url": SITE + path, "votes_covered": covered})
        write("bill_history", uuid, {**ids, "history": [
            {"date": a["date"], "action": (CHAMBER[a["chamber"]] + ": " if a["chamber"] else "") + a["action"]} for a in actions]})
        write("sponsors", uuid, {**ids, "sponsors": sponsors})
        for k, v in enumerate(votes, 1):
            name = f"{uuid}_{v['date'].replace('-', '')}_{k}"
            write("votes", name, {**ids, **v})
            written.add(name + ".json")
        row.update(status=status, sponsors=len(sponsors), votes=len(votes), member_votes=sum(bool(v["roll_call"]) for v in votes), note="; ".join(dict.fromkeys(notes)))
    stale = set(os.listdir(f"{OUT}/votes")) - written
    if stale:
        print("vote files no longer produced:", sorted(stale))
    with open(f"{OUT}/IA_scrape_log.csv", "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=list(log[0]))
        w.writeheader()
        w.writerows(log)
    print(sum(r["found"] == "TRUE" for r in log), "of", len(log), "bills;", len(written), "votes,", sum(r["member_votes"] or 0 for r in log), "with members")


if __name__ == "__main__":
    main()
