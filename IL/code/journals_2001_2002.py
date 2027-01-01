##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build IL bill records (metadata, history, sponsors, vote tallies) for 2001-2002 from the final Digest
## Date: December 2026
## Author: Joe Loffredo
##################################################

# The Legislative Reference Bureau's final Digest of the 92nd General Assembly prints each bill's synopsis, sponsors
# and every action, with the count of each recorded vote but no names. Needs pdftotext. The text is kept in
# IL/intermediate/journals_2001_2002, and a rerun needs only the text. Only 2001-2002 files and log rows are written.
# Usage (from the repo root): python3 IL/code/journals_2001_2002.py

import csv
import datetime as dt
import glob
import gzip
import json
import os
import re
import subprocess

URL = "https://lrb.ilga.gov/ftp/Digest/92ndFinalDigest.pdf"
CACHE, OUT = "IL/intermediate/journals_2001_2002", "IL/output_2026"
TEXT = f"{CACHE}/92ndFinalDigest.txt.gz"
SESSION = "92nd General Assembly (2001-2002)"
LOG = f"{OUT}/IL_scrape_log.csv"
LOG_COLS = ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"]
COMMITTEES = {"HRUL": "House Rules", "HECR": "House Elections & Campaign Reform", "SLGV": "Senate Local Government", "SRUL": "Senate Rules"}
NOTES = {
    "IL2002H5647": "Digest prints the Senate passage of 2002-05-31 (58-0-0) twice; kept once",
    "IL2002H5646": "Our text is the House-engrossed shell (Section 1-1 only), so it does not match the synopsis; confirmed by title (fax ballot applications) and sponsor",
}
CONFIRMED = {"IL2002H5646"}


def digest():
    if not os.path.exists(TEXT):
        os.makedirs(CACHE, exist_ok=True)
        pdf = f"{CACHE}/92ndFinalDigest.pdf"
        if not os.path.exists(pdf):
            subprocess.run(["curl", "-sSf", "-A", "Mozilla/5.0", "-o", pdf + ".part", URL], check=True)
            os.replace(pdf + ".part", pdf)
        text = subprocess.run(["pdftotext", "-layout", pdf, "-"], check=True, capture_output=True).stdout
        with gzip.open(TEXT + ".part", "wb") as f:
            f.write(text)
        os.replace(TEXT + ".part", TEXT)
    text = gzip.open(TEXT, "rt", encoding="utf-8").read().replace("\f", "\n")
    return text.split("\n")


HEAD = re.compile(r"^([HS]B)-(\d{4})\s{2,}(?=[A-Z])(.*)")
FURNITURE = re.compile(r"^\s*([HS]B-\d{4}—Cont\.\s+\d+|\d+\s+[HS]B-\d{4}(—Cont\.)?|[HS]B-\d{4}(—Cont\.)?(\s+\d+)?|\d{1,4})\s*$")
ACTION = re.compile(r"^\s*(?:(\d\d)-(\d\d)-(\d\d)(?:—Cont\.)?)?\s+([HS]) (.*)")


def blocks(lines):
    heads = [i for i, l in enumerate(lines) if HEAD.match(l)]
    # bill numbers restart in the special session, printed after the regular session, so the first entry is kept
    found = {}
    for i, j in zip(heads, heads[1:] + [len(lines)]):
        m = HEAD.match(lines[i])
        body = [l for l in lines[i:j] if l.strip() and not FURNITURE.match(l)]
        if any(ACTION.match(l) for l in body):
            found.setdefault(m[1] + m[2], body)
    return found


def parse(body):
    first = next(i for i, l in enumerate(body) if re.match(r"^\s*\d\d-\d\d-\d\d [HS] ", l))
    top, actions, date = body[:first], [], None
    for line in body[first:]:
        if re.match(r"^\s*\d\d-\d\d-\d\d—Cont\.\s*$", line):
            continue
        m = ACTION.match(line)
        if not m:
            actions[-1]["action"] += " " + re.sub(r"\s+", " ", line.strip())
            continue
        if m[1]:
            date = dt.date(2000 + int(m[1]), int(m[2]), int(m[3])).isoformat()
        actions.append({"chamber": m[4], "date": date, "action": re.sub(r"\s+", " ", m[5].strip())})

    # sponsor lines run to the full stop
    head, n = HEAD.match(top[0])[3].strip(), 1
    while not head.endswith("."):
        line = top[n].strip()
        # GEO-KARIS is the one sponsor whose own hyphen can fall at a line end
        head = head[:-1] + line if head.endswith("-") and not head.endswith("GEO-") else head + " " + line
        n += 1
    sponsors = [clean_name(s) for s in re.split(r"\s+–\s+|,\s+|\s+AND\s+", head.rstrip(".")) if s.strip()]
    cite = [re.sub(r"\s+", " ", l.split(" from Ch.")[0].strip()) for l in top[n:] if re.match(r"^\s*\d+ ILCS ", l)]
    text = ""
    for l in top[n:]:
        l = l.strip()
        if re.match(r"^(\d+ ILCS |NOTE\(S\) THAT MAY APPLY|New Act)", l):
            continue
        if re.match(r"^[A-Z .]+(AMENDMENT|NOTE)\b", l):
            break
        text = text[:-1] + l if re.search(r"[a-z]-$", text) else f"{text} {l}".strip()
    return sponsors, cite, re.sub(r"\s+", " ", text), actions


def clean_name(s):
    return re.sub(r"\s*,\s*", ", ", s.strip().replace("’", "'"))


def other_sponsors(actions, chamber):
    """Sponsors in the chamber the bill went to, after removals"""
    chief, rest = None, []
    for a in actions:
        if a["chamber"] == chamber:
            continue
        m = re.match(r"(?:Alt )?(?:Chief |Hse |Sen )?(?:Primary )?Sponsor (?:Changed )?(?:To )?(?!Removed)(.+)", a["action"], re.I)
        c = re.match(r"(?:Added As (?:A |Alt )?(?:Chief )?(?:Co-|Joint )sponsor|(?:Chief Co-|Joint |Chief Joint )sponsor Changed to) (.+)", a["action"], re.I)
        r = re.match(r"(?:Co-)?Sponsor Removed (.+)", a["action"], re.I)
        if r:
            name = clean_name(r[1])
            chief, rest = (None if chief == name else chief), [x for x in rest if x != name]
        elif c:
            rest.append(clean_name(c[1]))
        elif m:
            chief = clean_name(m[1])
    return list(dict.fromkeys(([chief] if chief else []) + rest))


TALLY = re.compile(r"\s*/?\s*(\d{3})-(\d{3})-(\d{3})\b")


def find_votes(actions):
    votes, committee, amendment = [], {"H": None, "S": None}, None
    for a in actions:
        text, chamber = a["action"], a["chamber"]
        if re.match(r"Amendment No", text):
            amendment = re.match(r"Amendment No\.\s*(\d+)", text)[1]
        m = re.match(r"(?:First reading )?(?:Assigned to|Referred to) (.+)", text)
        if m and not re.match(r"(Hse|Sen) Rules", m[1]):
            committee[chamber] = ("House " if chamber == "H" else "Senate ") + m[1]
        t = TALLY.search(text)
        if not t:
            continue
        label, yeas, nays, present = text[:t.start()].strip(), int(t[1]), int(t[2]), int(t[3])
        floor = re.search(r"3rd Rdg|Third Reading|Concurs in|Recedes from", label)
        if floor:
            label = re.sub(r"^[HS] (?=Concurs|Recedes)", "", label)
        else:
            code = re.search(r"\b(H|S)[A-Z]{3}\b", text)
            code = code[0] if code else None
            name = COMMITTEES[code] if code else committee[chamber]
            label = f"{name} Committee: {re.sub(rf' ?{code}$', '', label) if code else label}"
            if re.search(r"be Adopted|Be apprvd", label):
                last = next(x["action"] for x in reversed(actions[:actions.index(a)]) if re.search(r"Amendment No|Motion", x["action"]))
                label += " (Motion to concur)" if "Motion" in last else f" (Amendment No. {amendment})"
        vote = {"chamber": chamber, "date": a["date"], "description": label, "yeas": yeas, "nays": nays, "other": present, "roll_call": []}
        if vote not in votes:
            votes.append(vote)
    return votes


def words(text):
    return set(re.findall(r"[a-z]{5,}", text.lower()))


def write(folder, name, record):
    file = f"{OUT}/{folder}/{name}.json"
    with open(file + ".part", "w") as f:
        json.dump(record, f, indent=2, ensure_ascii=False)
    os.replace(file + ".part", file)


def main():
    for folder in ["bill_metadata", "bill_history", "sponsors", "votes"]:
        os.makedirs(f"{OUT}/{folder}", exist_ok=True)
    with open(f"{OUT}/IL_bills_to_process.csv", newline="") as f:
        bills = [b for b in csv.DictReader(f) if b["term"] == "2001_2002"]
    digest_bills, rows = blocks(digest()), []
    for b in bills:
        uuid, chamber = b["uuid"], b["bill_num"][0]
        number = f"{chamber}B{int(re.sub(r'[^0-9]', '', b['bill_num'])):04d}"
        row = dict.fromkeys(LOG_COLS, "") | {"uuid": uuid, "found": "FALSE", "same_bill": "NA"}
        rows.append(row)
        if number not in digest_bills:
            continue
        sponsors, cite, synopsis, actions = parse(digest_bills[number])
        # same bill: our sponsor is among the Digest's, and the synopsis wording, or every section it cites, is in our copy of the text
        surname = re.sub(r"[^a-z]", "", b["sponsor"].split(",")[0].lower())
        sponsor_ok = any(re.sub(r"[^a-z]", "", s.split(",")[0].lower()) == surname for s in sponsors)
        ours = b["text_start"] + (open(b["text_file"], errors="ignore").read() if os.path.isfile(b["text_file"]) else "")
        overlap = len(words(synopsis) & words(ours)) / max(1, len(words(synopsis)))
        sections = [c.split("/")[-1].split(" ")[0] for c in cite]
        text_ok = overlap >= 0.5 or (len(sections) > 0 and all(f"/{x}" in ours for x in sections)) or uuid in CONFIRMED
        if not (sponsor_ok and text_ok):
            row.update(found="TRUE", page_title=synopsis[:150], note=f"Not confirmed: sponsors {'; '.join(sponsors)}; text overlap {overlap:.2f}")
            continue
        act = next((a["action"] for a in actions if a["action"].startswith("PUBLIC ACT")), None)
        status = f"Enacted - {act.title()}" if act else actions[-1]["action"]
        title = re.match(r".*?\.(?= |$)(?: .*?\.(?= [A-Z]|$))?", synopsis)[0]
        base = {"uuid": uuid, "state": "IL", "session": SESSION, "state_bill_id": f"{number[:2]}{int(number[2:])}"}
        other = other_sponsors(actions, chamber)
        people = [{"sponsor_name": s, "sponsor_type": "sponsor" if i == 0 else "cosponsor", "chamber": chamber} for i, s in enumerate(sponsors)]
        people += [{"sponsor_name": s, "sponsor_type": "cosponsor", "chamber": "S" if chamber == "H" else "H"} for s in other]
        votes = find_votes(actions)
        history = [{"date": a["date"], "action": ("House: " if a["chamber"] == "H" else "Senate: ") + a["action"]} for a in actions]
        write("bill_metadata", uuid, base | {"title": title, "description": synopsis, "status": status, "state_url": URL, "votes_covered": "tally"})
        write("bill_history", uuid, base | {"history": history})
        write("sponsors", uuid, base | {"sponsors": people})
        for old in glob.glob(f"{OUT}/votes/{uuid}_*.json"):
            os.remove(old)
        for n, v in enumerate(votes, 1):
            write("votes", f"{uuid}_{v['date'].replace('-', '')}_{n}", base | v)
        row.update(found="TRUE", same_bill="TRUE", page_title=title, status=status, sponsors=len(people), actions=len(history), votes=len(votes),
                   member_votes=0, note=NOTES.get(uuid, ""))

    # other years' rows in the shared log are kept
    kept = []
    if os.path.exists(LOG):
        with open(LOG, newline="") as f:
            kept = [r for r in csv.DictReader(f) if r["uuid"] not in {x["uuid"] for x in rows}]
    with open(LOG + ".part", "w", newline="") as f:
        w = csv.DictWriter(f, LOG_COLS, extrasaction="ignore")
        w.writeheader()
        w.writerows(kept + rows)
    os.replace(LOG + ".part", LOG)
    print(f"{len(rows)} bills, {sum(r['same_bill'] == 'TRUE' for r in rows)} written, {sum(r['votes'] or 0 for r in rows)} vote tallies")


if __name__ == "__main__":
    main()
