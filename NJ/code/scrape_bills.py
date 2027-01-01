##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build NJ bill records (metadata, history, sponsors, votes) from the Legislature's bulk files
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Sources: bill databases and vote files at pub.njleg.state.nj.us, cached in NJ/intermediate.
# A roll call is kept only when its counts equal a tally in the bill's own history.
# Usage (from the repo root): python3 NJ/code/scrape_bills.py

import csv
import io
import json
import os
import re
import struct
import subprocess
import time
import zipfile
from collections import Counter, defaultdict
from datetime import datetime
from pathlib import Path

BASE = "https://pub.njleg.state.nj.us"
CACHE = Path("NJ/intermediate")
# BILL_FOLDER=NJ/output_missing runs the bill list in that folder and writes there
OUT = Path(os.environ.get("BILL_FOLDER", "NJ/output"))
SESSIONS = [2000, 2002, 2004, 2006, 2008, 2020, 2026]
for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
    (OUT / folder).mkdir(parents=True, exist_ok=True)
CACHE.mkdir(parents=True, exist_ok=True)


# Downloads ---------------------------------------------------------------
def fetch(url_path, name):
    file = CACHE / name
    if not file.exists():
        part = file.with_suffix(".part")
        subprocess.run(["curl", "-sSfL", "--retry", "4", "-o", str(part), BASE + url_path], check=True)
        zipfile.ZipFile(part).testzip()
        part.rename(file)
        time.sleep(1)
    return zipfile.ZipFile(file)


def read_csv(zipped, name):
    return csv.DictReader(io.StringIO(zipped.read(name).decode("cp1252", "replace")))


def read_dbf(raw):
    n_rows, header, width = struct.unpack("<IHH", raw[4:12])
    fields, i = [], 32
    while raw[i] != 13:
        fields.append((raw[i:i + 11].split(b"\0")[0].decode(), raw[i + 16]))
        i += 32
    for k in range(n_rows):
        row, at, out = raw[header + k * width:header + (k + 1) * width], 1, {}
        if row[:1] == b"*":
            continue
        for field, size in fields:
            out[field] = row[at:at + size].decode("cp1252", "replace").strip()
            at += size
        yield out


# dBase cuts field names at 10 characters; the 2026 text files use the full names
def read_table(zipped, table):
    names = {n.upper(): n for n in zipped.namelist()}
    if table + ".DBF" in names:
        return list(read_dbf(zipped.read(names[table + ".DBF"])))
    table = {"COMMITT": "COMMITTEE"}.get(table, table)
    return [{k.upper()[:10]: (v or "").strip() for k, v in row.items()} for row in read_csv(zipped, names[table + ".TXT"])]


def to_date(text):
    text = text.split(" ")[0]
    for form in ("%Y%m%d", "%m/%d/%Y", "%m/%d/%y"):
        try:
            return datetime.strptime(text, form).date()
        except ValueError:
            pass
    return None


def bill_key(row):
    return row["BILLTYPE"] + str(int(float(row["BILLNUMBER"])))


# History codes -----------------------------------------------------------
CODES = [
    (r"INT", "Introduced"), (r"1R[AS]G", "first reading on Governor's recommendations"), (r"2R[AS]G", "second reading on Governor's recommendations"),
    (r"1R[AS]", "first reading"), (r"2R[AS]C", "second reading on concurrence"), (r"2R[AS]", "second reading"),
    (r"REP/ACA", "Reported with Assembly committee amendments"), (r"REP/SCA", "Reported with Senate committee amendments"),
    (r"REP/ACS", "Reported as an Assembly committee substitute"), (r"REP/SCS", "Reported as a Senate committee substitute"), (r"REP", "Reported"),
    (r"R/S", "Received in the Senate"), (r"R/A", "Received in the Assembly"), (r"[AS]WR", "without reference"),
    (r"PA", "Passed Assembly"), (r"PS", "Passed Senate"), (r"PBH", "passed both houses"), (r"LSTS", "Lost in the Senate"), (r"LSTA", "Lost in the Assembly"),
    (r"SUB FOR", "Substituted for"), (r"SUB BY", "Substituted by"), (r"COMB/W", "Combined with"), (r"W", "Withdrawn from consideration"),
    (r"SA", "Senate amendment"), (r"AA", "Assembly amendment"), (r"SS", "Senate substitute"), (r"AS", "Assembly substitute"), (r"MOTION", "Motion"),
    (r"CV", "Conditional veto"), (r"AV", "Absolute veto"), (r"PV", "Pocket veto"), (r"APP", "Approved"), (r"FSS", "Filed with Secretary of State"),
    (r"RSND/V", "Rescinded vote"), (r"RSND/ACT OF", "Rescinded action of"), (r"RCON/V", "Reconsidered vote"),
    (r"SEN COPY ON DESK", "Senate copy on desk"), (r"ASM COPY ON DESK", "Assembly copy on desk"), (r"PUBLIC HEARING", "Public hearing"),
    (r"PHBC REVIEWED", "Reviewed by the Pension and Health Benefits Commission"),
]


def expand(action, committees):
    rest, words = action, []
    while rest:
        placed = re.match(r"(REF|TRANS|RCM) (\w+)", rest)
        if placed:
            verb = {"REF": "referred to", "TRANS": "transferred to", "RCM": "recommitted to"}[placed[1]]
            words.append(f"{verb} {committees.get(placed[2], placed[2])} Committee")
            rest = rest[placed.end():].strip()
            continue
        for code, meaning in CODES:
            hit = re.match(code + r"(?=\s|$)", rest)
            if hit:
                words.append(meaning)
                rest = rest[hit.end():].strip()
                break
        else:
            return action
    text = ", ".join(words)
    return text[:1].upper() + text[1:]


# Votes -------------------------------------------------------------------
RESPONSE = {"Y": "Yea", "N": "Nay", "A": "NV", "": "NV", "YES": "Yea", "NO": "Nay", "ABSTAIN": "NV"}
TALLY = re.compile(r"\((\d+)-(\d+)(?:-(\d+))?\)")


def file_kind(action):
    return "passage" if re.match(r"3RDG|CONCUR", action) else "table" if "TABLE" in action or " TAB " in action else "other"


def history_kind(h):
    if re.match(r"PA|PS|LST", h["ACTION"]):
        return "passage"
    return "table" if h["ACTION"] == "MOTION" and "table" in h["COMMENT"].lower() else "other"


def read_floor_votes(session, wanted):
    groups = defaultdict(list)
    for chamber in "AS":
        for year in (session, session + 1) if session < 2026 else (session,):
            zipped = fetch(f"/votes/{chamber}{year}.zip", f"{chamber}{year}.zip")
            for name in zipped.namelist():
                for row in read_csv(zipped, name):
                    bill = re.sub(r"\s", "", row["Bill"])
                    if bill in wanted:
                        key = (bill, chamber, to_date(row["Session_Date"]), row["Action"])
                        groups[key].append((row["Full_Name"].strip(), row["Legislator_Vote"].strip()))
    out = defaultdict(list)
    for (bill, chamber, day, action), rows in groups.items():
        # two votes on the same kind of motion in one day share a list and cannot be told apart
        if len({name for name, _ in rows}) == len(rows):
            out[bill].append({"chamber": chamber, "date": day, "kind": file_kind(action), "rows": rows, "counts": Counter(RESPONSE[v] for _, v in rows)})
    return out


def read_committee_votes(session, wanted):
    groups = defaultdict(list)
    for chamber in "AS":
        zipped = fetch(f"/votes/C{chamber}{session}-{session + 1}.zip", f"C{chamber}{session}.zip")
        for name in zipped.namelist():
            for row in read_csv(zipped, name):
                bill = row["Bill_Type"].strip() + row["Bill_Number"].strip()
                if bill in wanted:
                    key = (bill, row["Committee_House"].strip(), to_date(row["Agenda_Date"]), row["Agenda_Date"], row["Agenda_Sequence"], row["BillAction"].strip())
                    groups[key].append((row["Name"].strip(), row["LegislatorVote"].strip().upper()))
    out = defaultdict(list)
    for (bill, committee, day, _, _, action), rows in groups.items():
        out[bill].append({"committee": committee, "date": day, "action": action, "rows": rows})
    return out


def match_votes(history, floor, committee, committees):
    tallies = [(h, int(hit[1]), int(hit[2]), int(hit[3] or 0)) for h in history for hit in TALLY.finditer(h["COMMENT"])]
    # same-day matches first, then votes the file dates after midnight
    found, used, left_out = {}, set(), 0
    for late in (0, 1, 2):
        for i, (h, yeas, nays, _) in enumerate(tallies):
            for j, v in enumerate(floor):
                same_vote = v["kind"] == history_kind(h) and (v["counts"]["Yea"], v["counts"]["Nay"]) == (yeas, nays)
                if i not in found and j not in used and v["chamber"] == h["HOUSE"] and (v["date"] - h["day"]).days == late and same_vote:
                    found[i] = j
                    used.add(j)
    votes = []
    for i, (h, yeas, nays, other) in enumerate(tallies):
        rows = floor[found[i]]["rows"] if i in found else []
        votes.append({
            "chamber": "H" if h["HOUSE"] == "A" else "S", "date": h["day"], "description": f"{h['text']} {h['COMMENT']}".strip(),
            "yeas": yeas, "nays": nays, "other": sum(RESPONSE[v] == "NV" for _, v in rows) if rows else other,
            "roll_call": [{"name": n, "response": RESPONSE[v]} for n, v in rows],
        })
    left_out = len(floor) - len(used)
    # committee votes have no printed tally, so the history must show that chamber's committee acting that day
    for c in committee:
        reported = any(h["day"] == c["date"] and h["HOUSE"] == c["committee"][0] and re.match(r"REP|COMB", h["ACTION"]) for h in history)
        counts = Counter(RESPONSE[v] for _, v in c["rows"])
        if not reported or len({n for n, _ in c["rows"]}) < len(c["rows"]) or counts["Yea"] <= counts["Nay"]:
            left_out += 1
            continue
        votes.append({
            "chamber": "H" if c["committee"][0] == "A" else "S", "date": c["date"],
            "description": f"Committee vote, {committees.get(c['committee'], c['committee'])}: {c['action']}",
            "yeas": counts["Yea"], "nays": counts["Nay"], "other": counts["NV"],
            "roll_call": [{"name": n, "response": RESPONSE[v]} for n, v in c["rows"]],
        })
    return sorted(votes, key=lambda v: v["date"]), left_out


# One bill ----------------------------------------------------------------
def squash(text):
    return re.sub(r"[^a-z0-9]", "", text.lower())


def check_bill(bill, session, title, sponsors):
    legislature = 209 + (session - 2000) // 2
    digits = re.sub("[A-Z]", "", bill["number"])
    text = bill["text_start"]
    known = squash(text + " " + bill["sponsor"])
    checks = {
        "title": bool(bill["title"]) and squash(bill["title"]) == squash(title),
        "number and legislature": bool(re.search(rf"No\.\s*{digits}\b.*?{legislature}(st|nd|rd|th) LEGISLATURE", text, re.I)),
        "sponsor": any(squash(s["SPONSOR"].split(",")[0]) in known for s in sponsors if s["TYPE"] == "P"),
    }
    # no text held: the title was read by hand on the bill of this number
    return sum(checks.values()) >= 2 or (checks["title"] and not text), checks


def final_status(history):
    for h in history:
        if h["ACTION"] in ("APP", "FSS"):
            return f"Enacted: {h['text']} {h['COMMENT']}".strip()
    if any(re.match(r"(AV|PV)\b", h["ACTION"]) for h in history):
        return "Vetoed"
    return f"{history[-1]['text']} {history[-1]['COMMENT']}".strip()


def write(folder, name, record):
    file = OUT / folder / f"{name}.json"
    part = file.with_suffix(".part")
    part.write_text(json.dumps(record, indent=2, ensure_ascii=False, default=str))
    part.rename(file)


def scrape_bill(bill, session, row, history, sponsors, floor, committee, committees):
    uuid = bill["uuid"]
    votes, left_out = match_votes(history, floor, committee, committees)
    # a passage with neither a tally nor "(Voice)" would be a vote we cannot see
    hidden = any(re.match(r"PA|PS|LST", h["ACTION"]) and not TALLY.search(h["COMMENT"]) and "voice" not in h["COMMENT"].lower() for h in history)
    ids = {"uuid": uuid, "state": "NJ", "session": f"{session}-{session + 1}", "state_bill_id": bill["number"]}
    # the 2000-2001 synopsis field is a pointer into a memo file
    synopsis = row["SYNOPSIS"] if re.search("[a-z]", row["SYNOPSIS"]) else row["ABSTRACT"]
    status = final_status(history)
    side = {"A": "House: ", "S": "Senate: "}
    write("bill_metadata", uuid, {
        **ids, "title": row["ABSTRACT"], "description": synopsis, "status": status,
        "state_url": f"https://www.njleg.state.nj.us/bill-search/{session}/{bill['number']}", "votes_covered": "none" if hidden and not votes else "member",
    })
    write("bill_history", uuid, {**ids, "history": [{"date": h["day"], "action": side.get(h["HOUSE"], "") + f"{h['text']} {h['COMMENT']}".strip()} for h in history]})
    write("sponsors", uuid, {**ids, "sponsors": [{"sponsor_name": s["SPONSOR"], "sponsor_type": "sponsor" if s["TYPE"] == "P" else "cosponsor"} for s in sponsors]})
    names = [f"{uuid}_{vote['date']:%Y%m%d}_{n}" for n, vote in enumerate(votes, 1)]
    for name, vote in zip(names, votes):
        write("votes", name, {**ids, **vote})
    stale = {f.stem for f in (OUT / "votes").glob(f"{uuid}_*.json")} - set(names)
    if stale:
        print("vote files no longer produced:", ", ".join(sorted(stale)))
    log = {"status": status, "sponsors": len(sponsors), "actions": len(history), "votes": len(votes), "member_votes": sum(bool(v["roll_call"]) for v in votes)}
    return log, left_out


def main():
    with open(OUT / "NJ_bills_to_process.csv", encoding="utf-8") as f:
        bills = list(csv.DictReader(f))
    twins = defaultdict(list)
    for bill in bills:
        bill["session"] = int(bill["year"]) // 2 * 2
        # one listing spells SJR63 as SJRR63
        bill["number"] = re.sub(r"^([A-Z]+?)0*(\d+)$", r"\1\2", bill["bill_num"]).replace("SJRR", "SJR")
        twins[bill["session"], bill["number"]].append(bill["uuid"])

    log = []
    for session in SESSIONS:
        ours = [b for b in bills if b["session"] == session]
        if not ours:
            continue
        wanted = {b["number"] for b in ours}
        folder = f"{session}data/DB{session}_TEXT.zip" if session >= 2020 else f"{session}data/dbase.zip"
        database = fetch(f"/leg-databases/{folder}", f"db{session}.zip")
        committees = {c["CODE"]: {"A": "Assembly ", "S": "Senate "}.get(c["HOUSE"], "") + c["DESCRIPTIO"] for c in read_table(database, "COMMITT")}
        main_rows = {bill_key(r): r for r in read_table(database, "MAINBILL")}
        history, sponsors = defaultdict(list), defaultdict(list)
        for row in read_table(database, "BILLHIST"):
            if bill_key(row) in wanted:
                row["day"], row["text"] = to_date(row["DATEACTION"]), expand(row["ACTION"], committees)
                history[bill_key(row)].append(row)
        for row in read_table(database, "BILLSPON"):
            if bill_key(row) in wanted and row["STATUS"] == "A":
                sponsors[bill_key(row)].append(row)
        for rows in (*history.values(), *sponsors.values()):
            rows.sort(key=lambda r: float(r["SEQUENCE"]))
        floor, committee = read_floor_votes(session, wanted), read_committee_votes(session, wanted)

        for bill in ours:
            number = bill["number"]
            entry = dict.fromkeys(["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"], "NA")
            entry.update(uuid=bill["uuid"], found="TRUE" if number in main_rows else "FALSE", note="")
            log.append(entry)
            if number not in main_rows:
                continue
            row = main_rows[number]
            notes = [f"same bill as {u}" for u in twins[session, number] if u != bill["uuid"]]
            confirmed, checks = check_bill(bill, session, row["ABSTRACT"], sponsors[number])
            entry["page_title"] = row["ABSTRACT"]
            if confirmed:
                counts, left_out = scrape_bill(bill, session, row, history[number], sponsors[number], floor[number], committee[number], committees)
                entry.update(counts, same_bill="TRUE")
                if left_out:
                    notes.append(f"{left_out} roll call(s) in the vote files do not match the bill's history, left out")
            else:
                notes.append("not confirmed as our bill: " + ", ".join(f"{k} {v}" for k, v in checks.items()))
            entry["note"] = "; ".join(notes)

    with open(OUT / "NJ_scrape_log.csv", "w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(f, fieldnames=list(log[0]))
        writer.writeheader()
        writer.writerows(log)
    print(len(log), "bills,", sum(e["same_bill"] == "TRUE" for e in log), "confirmed")


if __name__ == "__main__":
    main()
