##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build the IL bill records our tables lack for 2003-2018 from the final Digest
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Source: the Legislative Reference Bureau's final Digest of each General Assembly, which prints every action and the
# count of each recorded vote but no names. Needs pdftotext. Only the entries used are kept, in IL/intermediate/digest.
# The bills of 2001-2002 come from journals_2001_2002.py; this script leaves their files and log rows alone.
# Usage (from the repo root): python3 IL/code/scrape_bills_2026.py

import csv
import json
import os
import re
import subprocess
from pathlib import Path

URL = "https://lrb.ilga.gov/ftp/Digest/{}FinalDigest.pdf"
# BILL_FOLDER=IL/output_missing runs the bill list in that folder and writes there
CACHE, OUT = Path("IL/intermediate/digest"), Path(os.environ.get("BILL_FOLDER", "IL/output_2026"))
ASSEMBLY = {2003: "93rd", 2005: "94th", 2007: "95th", 2009: "96th", 2011: "97th", 2015: "99th", 2017: "100th"}
COLUMNS = ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"]
HEAD = re.compile(r"^(HB|SB|HR|SR|HJR|SJR|HJRCA|SJRCA)-(\d{4})\s{2,}[A-Z]")
ACTION = re.compile(r"^\s*(?:(\d\d)-(\d\d)-(\d\d)\s+)?([HS]) (?=[A-Z])(.*)")
PERSON = r"(?:Rep|Sen)\. (.+?)"


def entries(assembly, labels):
    """{label: text of its Digest entry}; the PDF is fetched once and only these entries are kept."""
    number = re.match(r"\d+", assembly).group()
    files = {label: CACHE / f"{number}_{label}.txt" for label in labels}
    if not all(f.exists() for f in files.values()):
        CACHE.mkdir(parents=True, exist_ok=True)
        pdf, text = CACHE / f"{number}.pdf", CACHE / f"{number}.txt"
        if not text.exists():
            subprocess.run(["curl", "-sSf", "-A", "Mozilla/5.0", "--speed-limit", "1000", "--speed-time", "30", "--retry", "5", "--retry-all-errors", "-C", "-", "-o", str(pdf), URL.format(assembly)], check=True)
            subprocess.run(["pdftotext", "-layout", str(pdf), str(text)], check=True)
        lines = text.read_text(encoding="utf-8", errors="replace").replace("\f", "\n").split("\n")
        heads = [i for i, line in enumerate(lines) if HEAD.match(line)]
        for start, end in zip(heads, heads[1:] + [len(lines)]):
            label = re.match(r"([A-Z]+-\d{4})", lines[start]).group(1)
            if label in files and not files[label].exists() and any(ACTION.match(x) for x in lines[start:end]):
                files[label].write_text("\n".join(lines[start:end]), encoding="utf-8")
    return {label: f.read_text(encoding="utf-8") for label, f in files.items() if f.exists()}


def parse(text):
    """Synopsis and [(date, chamber, action)] of an entry."""
    number = re.match(r"([A-Z]+-\d{4})", text).group(1)
    lines = [x for x in text.split("\n") if x.strip() and not re.match(r"^\s*(?:[A-Z]+-\d{4}(?: to [A-Z]+-\d{4})?\s+\d+|\d+\s+[A-Z]+-\d{4}|[A-Z]+-\d{4}(?: to [A-Z]+-\d{4})?\s*$|\d+\s*$)", x)]
    first = next(i for i, x in enumerate(lines) if (m := ACTION.match(x)) and m.group(1))
    synopsis, actions, date = [], [], None
    for line in lines[1:first]:
        if re.match(r"^\s*[A-Z ]+(?:AMENDMENT|NOTE|NOTE\(S\))\b.*", line) and "AMENDMENT NO" in line or "NOTE(S) THAT MAY" in line:
            break
        if re.search(r"[a-z]", line) and not re.match(r"^\s*(?:\d+ ILCS|ILCON|Const|New Act|[A-Z ,.'-]+$)", line):
            synopsis.append(line.strip())
    for line in lines[first:]:
        m = ACTION.match(line)
        if m and (m.group(1) or date):
            if m.group(1):
                date = f"20{m.group(1)}-{m.group(2)}-{m.group(3)}"
            actions.append([date, m.group(4), m.group(5).strip()])
        else:
            actions[-1][2] += " " + line.strip()
    return number, " ".join(" ".join(synopsis).split()), [(d, c, re.sub(r"(\d{3})- (?=\d{3}\b)", r"\1-", " ".join(a.split()))) for d, c, a in actions]  # tallies can break at a line end


def last_first(name):
    name = name.strip(" .")
    suffix = re.search(r",? (Jr|Sr|II|III|IV)\.?$", name)
    core = name[:suffix.start()] if suffix else name
    given, _, family = core.rpartition(" ")
    particle = re.search(r" (De|Del|Van|Von|La)$", " " + given)
    if particle:
        given, family = given[:-len(particle.group(1))].strip(), f"{particle.group(1)} {family}"
    return f"{family}{' ' + suffix.group(1) if suffix else ''}, {given}"


def sponsor_rows(actions, chamber, heading):
    people = []
    for _, house, action in actions:
        chief = re.match(rf"(?:Prefiled with Clerk by|Filed with (?:the )?(?:Clerk|Secretary) by|Chief Sponsor Changed to|Chief (?:House|Senate) Sponsor|Alternate Chief Sponsor Changed to) {PERSON}$", action)
        more = re.match(rf"(?:Added|Added as|Chief Co-Sponsor Changed to) ?(?:Alternate )?(?:Chief )?(?:Co-Sponsor|Co-Sponsor Changed to)? ?{PERSON}$", action)
        gone = re.match(rf"(?:Removed|Remove) (?:Alternate )?(?:Chief )?Co-Sponsor {PERSON}$", action)
        if chief:
            name = last_first(chief.group(1))
            people = [p for p in people if not (p["chief"] and p["chamber"] == house) and not (p["sponsor_name"] == name and p["chamber"] == house)]
            people.insert(0 if house == chamber else len(people), {"sponsor_name": name, "chamber": house, "chief": True})
        elif more:
            name = last_first(more.group(1))
            if not any(p["sponsor_name"] == name and p["chamber"] == house for p in people):
                people.append({"sponsor_name": name, "chamber": house, "chief": False})
        elif gone:
            people = [p for p in people if not (p["sponsor_name"] == last_first(gone.group(1)) and p["chamber"] == house)]
    if not any(p["chief"] and p["chamber"] == chamber for p in people):  # some Senate resolutions name the chief sponsor only in the heading
        name = re.split(r" - |-|,|\.$| AND ", heading.strip())[0].strip().title()
        initial = re.match(r"([A-Z])\. (.+)", name)
        people.insert(0, {"sponsor_name": f"{initial[2]}, {initial[1]}" if initial else name, "chamber": chamber, "chief": True})
    return [{"sponsor_name": p["sponsor_name"], "sponsor_type": "sponsor" if p["chief"] and p["chamber"] == chamber else "cosponsor", "chamber": p["chamber"]} for p in people]


def read_votes(actions):
    votes = []
    for date, chamber, action in actions:
        tally = re.search(r"[;:]? ?\b(\d{3})-(\d{3})-(\d{3})\b", action)
        if not tally:
            continue
        label = action[:tally.start()].strip(" ;")
        floor = re.search(r"Third Reading|Concurs|Recedes?$|Conference Committee Report Adopted|Motion .*(?:Prevailed|Lost|Failed)|Resolution Adopted|House Floor|Veto", label)
        vote = {"chamber": chamber, "date": date, "description": label if floor and "Do Pass" not in label else f"Committee: {label}", "yeas": int(tally[1]), "nays": int(tally[2]), "other": int(tally[3]), "roll_call": []}
        if vote not in votes:
            votes.append(vote)
    return votes


def final_status(actions):
    act = next((a for _, _, a in actions if re.match(r"Public Act", a)), None)
    return f"Enacted - {re.sub(r'[ .]+', ' ', act).strip()}" if act else actions[-1][2]


def words(text):
    return set(re.findall(r"[a-z]{5,}", (text or "").lower()))


def write(folder, name, content):
    (OUT / folder).mkdir(parents=True, exist_ok=True)
    (OUT / folder / f"{name}.json").write_text(json.dumps(content, indent=2, ensure_ascii=False), encoding="utf-8")


def scrape_bill(row, text, label, twins):
    uuid, year = row["uuid"], int(row["term"][:4])
    if text is None:
        return {"uuid": uuid, "found": "FALSE", "note": f"{label} is not in the Digest"}
    _, synopsis, actions = parse(text)
    chamber = label[0]
    sponsors = sponsor_rows(actions, chamber, re.sub(r"^\S+\s+", "", text.split("\n")[0]))
    title = re.match(r".*?[a-z)]\.(?= [A-Z]|$)(?: .*?[a-z)]\.(?= [A-Z]|$))?", synopsis)
    title = title.group(0) if title else synopsis[:200]
    file = Path(row["text_file"])
    ours = (row["text_start"] or "") + (file.read_text(errors="ignore") if file.is_file() else "")
    alike = len(words(synopsis) & words(ours)) / max(1, len(words(synopsis)))
    lead = sponsors[0]["sponsor_name"].split(",")[0].lower()
    log = {"uuid": uuid, "found": "TRUE", "page_title": title}
    if ours and (alike < 0.5 or lead not in (row["sponsor"] + ours[:3000]).lower()):
        return log | {"same_bill": "NA", "note": f"not confirmed: wording {alike:.2f}, sponsor {lead}"}
    ids = {"uuid": uuid, "state": "IL", "session": f"{ASSEMBLY[year]} General Assembly ({year}-{year + 1})", "state_bill_id": re.sub(r"-0*", "", label)}
    votes, status = read_votes(actions), final_status(actions)
    write("bill_metadata", uuid, ids | {"title": title, "description": synopsis, "status": status, "state_url": URL.format(ASSEMBLY[year]), "votes_covered": "tally"})
    write("bill_history", uuid, ids | {"history": [{"date": d, "action": f"{'House' if c == 'H' else 'Senate'}: {a}"} for d, c, a in actions]})
    write("sponsors", uuid, ids | {"sponsors": sponsors})
    for stale in (OUT / "votes").glob(f"{uuid}_*.json"):
        stale.unlink()
    for n, vote in enumerate(votes, 1):
        write("votes", f"{uuid}_{vote['date'].replace('-', '')}_{n}", ids | vote)
    return log | {"same_bill": "TRUE", "status": status, "sponsors": len(sponsors), "actions": len(actions), "votes": len(votes), "member_votes": 0,
                  "note": f"same bill as {' '.join(twins)}" if twins else ""}


# Bills to scrape ---------------------------------------------------------
if __name__ == "__main__":
    bills = [b for b in csv.DictReader(open(OUT / "IL_bills_to_process.csv", encoding="utf-8")) if b["term"] != "2001_2002"]
    for b in bills:
        kind, number = re.match(r"([A-Z]+?)0*(\d+)$", b["bill_num"]).groups()
        b["label"] = f"{ {'H': 'HB', 'S': 'SB', 'SCA': 'SJRCA', 'HCA': 'HJRCA'}.get(kind, kind)}-{int(number):04d}"
    log = []
    for term in sorted({b["term"] for b in bills}):
        mine = [b for b in bills if b["term"] == term]
        if int(term[:4]) not in ASSEMBLY:
            log += [{"uuid": b["uuid"], "found": "NA", "note": "no final Digest yet for this General Assembly"} for b in mine]
            continue
        text = entries(ASSEMBLY[int(term[:4])], sorted({b["label"] for b in mine}))
        log += [scrape_bill(b, text.get(b["label"]), b["label"], [x["uuid"] for x in mine if x["label"] == b["label"] and x is not b]) for b in mine]
    done = {r["uuid"] for r in log}
    target = OUT / "IL_scrape_log.csv"
    kept = [r for r in csv.DictReader(open(target, encoding="utf-8")) if r["uuid"] not in done] if target.exists() else []
    with open(f"{target}.part", "w", newline="", encoding="utf-8") as out:
        writer = csv.DictWriter(out, COLUMNS, restval="NA")
        writer.writeheader()
        writer.writerows(kept + log)
    Path(f"{target}.part").replace(target)
    print(sum(r.get("same_bill") == "TRUE" for r in log), "of", len(log), "bills written;", len(kept), "other rows kept")
