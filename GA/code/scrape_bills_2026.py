##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build GA bill records (metadata, history, sponsors, votes) for the 2001-2008 bills our tables lack
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Source: the General Assembly's public web service, webservices.legis.ga.gov (no key). It holds bills from 2001 but
# votes only from 2005. Replies are cached in GA/intermediate/service.
# Usage (from the repo root): python3 GA/code/scrape_bills_2026.py

import csv
import json
import os
import re
import time
from collections import Counter
from pathlib import Path

import requests
from lxml import etree

SITE = "http://webservices.legis.ga.gov/GGAServices"
SPACE = "http://www.legis.ga.gov/2009/01/01/services/"
CACHE = Path("GA/intermediate/service")
# BILL_FOLDER=GA/output_missing runs the bill list in that folder and writes there
OUT = Path(os.environ.get("BILL_FOLDER", "GA/output_2026"))
SESSIONS = {2001: [1, 6, 7], 2003: [11, 13], 2005: [14, 15], 2007: [18]}


def ask(service, contract, operation, **values):
    """Cached reply of one service call."""
    file = CACHE / f"{operation}_{'_'.join(str(v) for v in values.values())}.xml"
    if not file.exists():
        file.parent.mkdir(parents=True, exist_ok=True)
        body = "".join(f"<{k}>{v}</{k}>" for k, v in values.items())
        envelope = (f'<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/"><s:Body><{operation} xmlns="{SPACE}">{body}'
                    f"</{operation}></s:Body></s:Envelope>")
        for attempt in range(4):
            time.sleep(1 + 10 * attempt)
            try:
                reply = requests.post(f"{SITE}/{service}/Service.svc", data=envelope, timeout=120,
                                      headers={"Content-Type": "text/xml; charset=utf-8", "SOAPAction": f'"{SPACE}{contract}/{operation}"'})
            except requests.RequestException:
                continue
            if reply.status_code == 200 and f"{operation}Response" in reply.text:
                file.write_bytes(reply.content)
                break
        else:
            raise RuntimeError(f"no answer: {file.stem}")
    tree = etree.fromstring(file.read_bytes(), etree.XMLParser(huge_tree=True))
    for node in tree.iter():
        if isinstance(node.tag, str):
            node.tag = etree.QName(node).localname
    return tree.find(f".//{operation}Result")


def value(node, path):
    return " ".join((node.findtext(path) or "").split())


def bill_ids(year):
    """{bill label: [(session id, legislation id)]} over the regular and special sessions of a term."""
    found = {}
    for session in SESSIONS[year]:
        for row in ask("Legislation", "LegislationSearch", "GetLegislationForSession", SessionId=session).iter("LegislationIndex"):
            found.setdefault(value(row, "Description").replace(" ", ""), []).append((session, value(row, "Id")))
    return found


def members_of(session):
    """{member id: "Last, First"}"""
    return {value(m, "Id"): f"{value(m, 'Name/Last')}, {value(m, 'Name/First')}" for m in ask("Members", "MemberFinder", "GetMembersBySession", SessionId=session)}


def read_votes(legislation_id, session):
    votes, people = [], members_of(session)
    for row in ask("Votes", "VoteFinder", "GetVotesForLegislation", LegislationId=legislation_id).iter("VoteListing"):
        number = value(row, "VoteId")
        vote = ask("Votes", "VoteFinder", "GetVote", VoteId=number)
        yeas, nays = int(value(vote, "Yeas")), int(value(vote, "Nays"))
        members = []
        for m in vote.iter("MemberVote"):
            name, district = re.match(r"(.*?)(?:, (\d+)\w\w)?$", value(m, "Member/Name")).groups()
            answer = value(m, "MemberVoted")
            members.append({"name": people.get(value(m, "Member/Id"), name), "response": {"NotVoting": "NV"}.get(answer, answer)} | ({"district": int(district)} if district else {}))
        count = Counter(m["response"] for m in members)
        full = (count["Yea"], count["Nay"]) == (yeas, nays) and len({(m["name"], m.get("district")) for m in members}) == len(members)
        votes.append({"chamber": value(vote, "Branch")[0], "date": value(vote, "Date")[:10], "description": f"{value(vote, 'Caption')} - {value(vote, 'Description')}",
                      "yeas": yeas, "nays": nays, "other": int(value(vote, "Excused") or 0) + int(value(vote, "NotVoting") or 0), "roll_call": members if full else []})
    return sorted(votes, key=lambda v: v["date"])


def final_status(actions, act):
    said = " | ".join(a for _, a in actions)
    if re.search(r"\bVeto", said, re.I):
        return "Vetoed"
    if act.isdigit():  # the 2001 histories stop before the governor's signature
        return f"Enacted - Act {act}"
    if "Date Signed by Governor" in said:
        return "Enacted - signed by Governor"
    return actions[-1][1]


def words(text):
    return {w[:6] for w in re.findall(r"[a-z]{5,}", (text or "").lower())}


def write(folder, name, content):
    (OUT / folder / f"{name}.json").write_text(json.dumps(content, indent=2, ensure_ascii=False), encoding="utf-8")


def scrape_bill(bill):
    uuid, year = bill["uuid"], int(bill["term"][:4])
    house, resolution, number = re.match(r"([HS])[A-Z]*?(R?)B?0*(\d+)$", bill["bill_num"].replace(" ", "")).groups()
    label = f"{house}{'R' if resolution else 'B'}{number}"
    log = {"uuid": uuid, "found": "FALSE"}
    options = bill_ids(year).get(label, [])
    if not options:
        return log | {"note": f"{label} is not listed"}
    text, surname, fits = bill["title"] + " " + (bill["text_start"] or ""), (bill["sponsor"] or "").split(",")[0].lower(), []
    for session, number in options:
        page = ask("Legislation", "LegislationSearch", "GetLegislationDetail", LegislationId=number)
        caption = value(page, "Caption")
        authors = [(value(a, "MemberDescription"), value(a, "Type")) for a in sorted(page.iter("Sponsorship"), key=lambda a: int(value(a, "Sequence") or 0))]
        alike = len(words(caption) & words(text)) / max(1, len(words(caption)))
        named = [a for a, _ in authors if a.split(",")[0].lower() in (surname, *re.findall(r"[a-z'-]+", text[:600].lower()))]
        fits.append((alike >= 0.5 or bool(named), alike, session, number, page, caption, authors))
    good = [f for f in fits if f[0]]
    if len(good) != 1:
        return log | {"found": "TRUE", "same_bill": "NA", "page_title": fits[0][5], "note": f"{len(good)} of {len(fits)} listed bills fit"}
    _, _, session, number, page, caption, authors = good[0]
    actions = [(value(s, "Date")[:10], value(s, "Description"), value(s, "AmSub")) for s in page.iter("StatusListing")][::-1]
    history = [{"date": d, "action": (f"House: {a[6:]}" if a.startswith("House ") else f"Senate: {a[7:]}" if a.startswith("Senate ") else a) + (f" ({note})" if note else "")} for d, a, note in actions]
    votes = read_votes(number, session) if year >= 2005 else []
    status = final_status([(d, a) for d, a, _ in actions if a != "Effective Date"], value(page, "ActVetoNumber"))
    ids = {"uuid": uuid, "state": "GA", "session": value(page, "Session/Description"), "state_bill_id": re.sub(r"([A-Z]+)", r"\1 ", label)}
    sponsors = [{"sponsor_name": re.sub(r"\s+\d+\w\w$", "", a), "sponsor_type": "cosponsor" if n else "sponsor"} for n, (a, _) in enumerate(authors)]
    write("bill_metadata", uuid, ids | {"title": caption, "description": value(page, "Summary") or caption, "status": status,
                                        "state_url": f"https://www.legis.ga.gov/legislation/{number}", "votes_covered": "member" if year >= 2005 else "none"})
    write("bill_history", uuid, ids | {"history": history})
    write("sponsors", uuid, ids | {"sponsors": sponsors})
    for stale in (OUT / "votes").glob(f"{uuid}_*.json"):
        stale.unlink()
    for n, vote in enumerate(votes, 1):
        write("votes", f"{uuid}_{vote['date'].replace('-', '')}_{n}", ids | vote)
    return log | {"found": "TRUE", "same_bill": "TRUE", "page_title": caption, "status": status, "sponsors": len(sponsors), "actions": len(history),
                  "votes": len(votes), "member_votes": sum(bool(v["roll_call"]) for v in votes), "note": ""}


# Bills to scrape ---------------------------------------------------------
if __name__ == "__main__":
    for folder in ("bill_metadata", "bill_history", "sponsors", "votes"):
        (OUT / folder).mkdir(parents=True, exist_ok=True)
    log = []
    for bill in csv.DictReader(open(OUT / "GA_bills_to_process.csv", encoding="utf-8")):
        try:
            log.append(scrape_bill(bill))
        except RuntimeError as problem:
            log.append({"uuid": bill["uuid"], "found": "NA", "note": str(problem)})
    with open(OUT / "GA_scrape_log.csv", "w", newline="", encoding="utf-8") as out:
        writer = csv.DictWriter(out, ["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"], restval="NA")
        writer.writeheader()
        writer.writerows(log)
    print(sum(r["found"] == "TRUE" for r in log), "of", len(log), "bills found")
