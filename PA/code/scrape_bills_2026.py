##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build PA bill records 1995-2008 from the official bill history XML and the House and Senate Journals
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Sources (see README_2026.md): palegis.us/data bill history XML, one zip a session (PA/intermediate/bill_history), for
# titles, sponsors, actions and tallies; journals of the days with a floor vote on our bills, for members' votes.
# Usage (from the repo root): python3 -I PA/code/scrape_bills_2026.py [first year whose journals are read, default 1995]

import csv
import gzip
import html
import json
import os
import re
import subprocess
import sys
import tempfile
import xml.etree.ElementTree as ET
import zipfile
from bisect import bisect_right
from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime
from difflib import SequenceMatcher
from pathlib import Path

ROOT = Path("PA")
OUT = ROOT / "output_2026"
JOURNALS = ROOT / "intermediate/journals"
READERS = int(os.environ.get("READERS", 2))  # pages read at once
# scans whose lists need a third reading, one column at a time
COLUMN_DAYS = {"1995-04-26", "1997-09-29", "1997-10-29", "1998-02-11", "2000-05-02", "2000-05-03", "2000-05-09"}
SESSIONS = range(1995, 2009, 2)
MARKERS = {"(BY REQUEST)", "PRIME SPONSOR WITHDREW", "SPONSORS WITHDRAWN"}
# the XML gives Rep. Forcier (district 6) her later name; the journals of 1997-98 print Brown
PRINTED_AS = {"BROWN": "FORCIER"}
CHAMBER = {"H": "House: ", "S": "Senate: "}


# Bill history XML ----
def squish(text):
    return re.sub(r"\s+", " ", text or "").strip()


def iso(date):
    return datetime.strptime(date, "%m/%d/%y").strftime("%Y-%m-%d") if date else None


def surname_first(name):
    """S. H. SMITH -> SMITH, S. H."""
    given = re.match(r"((?:[A-Z]\. ?)+)(.+)$", name)
    return f"{given[2].strip()}, {given[1].strip()}".upper() if given else name.upper()


def read_sessions(wanted):
    """Our bills, and each session's members with district and, if they came mid-session, from when (from every bill's sponsor list)."""
    bills, seats = {}, defaultdict(dict)
    for session in SESSIONS:
        archive = zipfile.ZipFile(ROOT / f"intermediate/bill_history/PA_BillHistory_{session}_0.zip")
        with archive.open(archive.namelist()[0]) as stream:
            for _, bill in ET.iterparse(stream):
                if bill.tag != "bill":
                    continue
                sponsors = []
                introduced = min((iso(d.text) for d in bill.iter("date") if squish(d.text)), default="9999")
                for s in bill.iter("sponsor"):
                    name = squish(s.text)
                    if name in MARKERS or not name:
                        continue
                    district = int(s.get("distictNumber"))
                    sponsors.append((name, s.get("body"), district))
                    seats[session, s.get("body")].setdefault(surname_first(name), [district, []])[1].append(introduced)
                key = (session, bill.get("id")[5:])
                if key in wanted:
                    bills[key] = {
                        "title": squish(bill.findtext("shortTitle")), "kind": bill.findtext("subType"), "sponsors": sponsors,
                        "printers": [int(n.text) for n in bill.find("printersNumberHistory")],
                        "actions": [{"chamber": a.get("actionChamber"), "verb": squish(a.findtext("verb")), "date": iso(squish(a.findtext("date"))),
                                     "tally": squish(a.findtext("rollCallVote")), "text": squish(a.findtext("fullAction"))} for a in bill.iter("action")]}
                bill.clear()
    # Who took a seat later in the session, and from about when: cosponsors are added to older bills too, so the first
    # fifth of a member's sponsorships is skipped
    for members in seats.values():
        for name, (district, dates) in list(members.items()):
            dates.sort()
            middle = {n: sorted(d)[len(d) // 2] for n, (o, d, *_) in members.items() if o == district}
            members[name] = (district, dates, min(middle.values()) < middle[name])
        for name, (district, dates, later) in members.items():
            members[name] = (district, dates[len(dates) // 5] if later else "")
    return bills, seats


def bill_key(uuid):
    year, body, kind, number = re.match(r"PA(\d{4})([HS])([BR]?)(\d+)$", uuid).groups()
    year = int(year)
    return year - (year % 2 == 0), f"{body}{kind or 'B'}{int(number):04d}"


def action_text(action):
    text = re.sub(r"\s*\[(House|Senate)\]$", "", action["text"])
    text = re.sub(r", (Jan|Feb|March|April|May|June|July|Aug|Sept|Oct|Nov|Dec)\w*\.? \d+, \d{4}", "", text)
    return CHAMBER.get(action["chamber"], "") + text.rstrip(" ,")


def final_status(bill, body):
    texts = [a["text"] for a in bill["actions"]]
    act = [t for t in texts if re.match(r"Act No\.", t)]
    if act:
        return f"Enacted, {act[-1]}"
    veto = [t for t in texts if re.match(r"Veto No\.", t)]
    if veto:
        return f"Vetoed, {veto[-1]}"
    # A constitutional amendment goes to the voters once two successive sessions have passed it
    if any(re.match(r"Passed Sessions of \d{4} and \d{4}", t) for t in texts):
        return "Enacted, sent to voters"
    adopted = {a["chamber"] for a in bill["actions"] if re.search(r"adopted,", a["text"], re.I)}
    if (bill["kind"] == "R" and body in adopted) or (bill["kind"] == "C" and adopted >= {"H", "S"}):
        return "Enacted, resolution adopted"
    dated = [a for a in bill["actions"] if a["date"] and "Remarks see" not in a["text"]]
    return action_text(dated[-1])


def floor_votes(bill):
    """Every floor tally in the history; the electorate's vote on an amendment is not one."""
    votes = []
    for a in bill["actions"]:
        tally = re.match(r"\((\d+)-(\d+)\)$", a["tally"].replace(" ", ""))
        if tally and a["chamber"] in CHAMBER:
            votes.append({"chamber": a["chamber"], "date": a["date"], "description": a["verb"].rstrip(","), "yeas": int(tally[1]), "nays": int(tally[2]),
                          "other": None, "roll_call": []})
    return votes


# Journals ----
# Each day's journal is kept as pdftotext's word positions (PA/intermediate/journals/<chamber>_<date>.html.gz)
# The older ones are scans whose own text layer loses headings, so those pages are also read again with tesseract (.ocr)
def word_positions(pdf):
    return subprocess.run(["pdftotext", "-bbox", str(pdf), "-"], capture_output=True, check=True).stdout


def read_page_again(pdf, page, folder):
    image = f"{folder}/p{page}"
    subprocess.run(["pdftoppm", "-r", "300", "-gray", "-png", "-singlefile", "-f", str(page), "-l", str(page), str(pdf), image], check=True)
    subprocess.run(["tesseract", f"{image}.png", image, "--dpi", "300", "--psm", "3", "pdf"], check=True, capture_output=True, env=os.environ | {"OMP_THREAD_LIMIT": "1"})
    os.unlink(f"{image}.png")
    return word_positions(f"{image}.pdf")


def page_words(page):
    return [(float(a), float(b), float(c), float(d), html.unescape(w)) for a, b, c, d, w in re.findall(
        r'<word xMin="([\d.-]+)" yMin="([\d.-]+)" xMax="([\d.-]+)" yMax="([\d.-]+)">(.*?)</word>', page)]


def page_gutter(page, words):
    """The gap between the two columns: the x near the middle that cuts the fewest words."""
    width = float(re.match(r'width="([\d.]+)"', page)[1])
    return min((width * (.42 + .002 * i) for i in range(81)), key=lambda x: (sum(w[0] < x < w[2] for w in words), abs(x - width / 2)))


def read_columns(pdf, page, folder, whole):
    """Read each column of a page as its own image; whole is the page's first reading, which shows where the columns part."""
    width, height = (float(n) for n in re.match(r'width="([\d.]+)" height="([\d.]+)"', whole).groups())
    cut, text = page_gutter(whole, page_words(whole)), f'<page width="{width}" height="{height}">\n'
    for left, right in ((0, cut), (cut, width)):
        image = f"{folder}/c{page}_{int(left)}"
        box = [str(round(n * 300 / 72)) for n in (left, 0, right - left, height)]
        subprocess.run(["pdftoppm", "-r", "300", "-gray", "-png", "-singlefile", "-f", str(page), "-l", str(page),
                        *(part for pair in zip(("-x", "-y", "-W", "-H"), box) for part in pair), str(pdf), image], check=True)
        subprocess.run(["tesseract", f"{image}.png", image, "--dpi", "300", "--psm", "4", "pdf"], check=True, capture_output=True, env=os.environ | {"OMP_THREAD_LIMIT": "1"})
        os.unlink(f"{image}.png")
        for a, b, c, d, w in page_words(word_positions(f"{image}.pdf").decode("utf8", "replace")):
            text += f'<word xMin="{a + left:.3f}" yMin="{b:.3f}" xMax="{c + left:.3f}" yMax="{d:.3f}">{html.escape(w)}</word>\n'
    return (text + "</page>\n").encode()


def journal_words(chamber, date, version):
    stem = f"{'house' if chamber == 'H' else 'senate'}_journal_{date.replace('-', '')}"
    cache, pdf = JOURNALS / f"{stem}{version}.html.gz", JOURNALS / f"PA_{stem}.pdf"
    if not cache.exists():
        if not pdf.exists():
            return None
        if version == "":
            text = word_positions(pdf)
        elif version == ".columns":
            first = journal_words(chamber, date, ".ocr").split("<page ")[1:]
            with tempfile.TemporaryDirectory() as folder, ThreadPoolExecutor(READERS) as pool:
                text = b"".join(pool.map(lambda p: read_columns(pdf, p[0], folder, p[1]), enumerate(first, 1)))
        else:
            images = subprocess.run(["pdfimages", "-list", str(pdf)], capture_output=True, text=True, check=True).stdout.count("\n") - 2
            pages = int(re.search(r"Pages:\s+(\d+)", subprocess.run(["pdfinfo", str(pdf)], capture_output=True, text=True, check=True).stdout)[1])
            if images < pages:
                return None
            with tempfile.TemporaryDirectory() as folder, ThreadPoolExecutor(READERS) as pool:
                text = b"".join(pool.map(lambda p: read_page_again(pdf, p, folder), range(1, pages + 1)))
        cache.write_bytes(gzip.compress(text))
    return gzip.decompress(cache.read_bytes()).decode("utf8", "replace")


def journal_lines(chamber, date, version=""):
    """The journal as single lines in reading order (left column, then right), each with its words' positions."""
    source = journal_words(chamber, date, version)
    if source is None:
        return None
    lines = []
    for number, page in enumerate(source.split("<page ")[1:], 1):
        words = page_words(page)
        gutter = page_gutter(page, words)
        for side in (0, 1):
            rows = []
            for w in sorted((w for w in words if ((w[0] + w[2]) / 2 > gutter) == bool(side)), key=lambda w: w[1] + w[3]):
                middle = (w[1] + w[3]) / 2
                if rows and middle - rows[-1][0] < 4:
                    rows[-1][0] = rows[-1][0] * .7 + middle * .3
                    rows[-1][1].append(w)
                else:
                    rows.append([middle, [w]])
            lines += [{"page": number, "side": side, "words": sorted(r[1]), "text": " ".join(w[4] for w in sorted(r[1]))} for r in rows]
    return lines


HEADINGS = {"Yea": r"YEAS?", "Nay": r"(?:NAYS?|NAYSI)", "NV": r"NOTV[A-Za-z]{0,6}?", "Excused": r"EXCUS\w?[DW&7]?"}
RUNNING_HEAD = re.compile(r"LEGISLATIVE|JOURNA|^\W*\d{1,4}\W*$|^(JANUARY|FEBRUARY|MARCH|APRIL|MAY|JUNE|JULY|AUGUST|SEPTEMBER|OCTOBER|NOVEMBER|DECEMBER)\b")
LIST_END = re.compile(r"majority|question|determined|The |two-thirds|having|^(?-i:On) |vote|Mr\.|Ms\.|^SB |^HB |Senate|House|unanimous", re.I)


def heading(text):
    """(response, printed count) for a line such as YEAS-196 or NOT VOTING-O."""
    text = re.sub(r"(\d)\s+\S{1,2}$|^[a-z]{1,2}\s", r"\1", text)  # a speck of the scan around the heading
    plain = re.sub(r"[^A-Za-z0-9&]", "", text)
    for response, pattern in HEADINGS.items():
        match = re.match(pattern + r"([\dOoQIlSWA&]{0,3})$", plain)
        if match:
            count = match[1].translate(str.maketrans("OoQIlS", "000115"))
            return response, int(count) if count.isdigit() else None
    return None


def roll_calls(lines):
    rolls, i = [], 0
    while i < len(lines):
        found = heading(lines[i]["text"])
        if not found or found[0] != "Yea":
            i += 1
            continue
        roll = {"start": i, "place": (lines[i]["page"], lines[i]["side"], lines[i]["words"][0][1]), "printed": {"Yea": found[1]}, "cells": []}
        response, j = "Yea", i + 1
        while j < len(lines):
            line = lines[j]
            found = heading(line["text"])
            if found and found[0] == "Yea":
                break
            if found:
                response = found[0]
                roll["printed"][response] = found[1]
            elif not RUNNING_HEAD.search(line["text"]):
                if LIST_END.search(line["text"]) or len(line["text"]) > 75:
                    break
                # a tilted scan can put two rows in one line, so a cell also keeps to one height
                cell = []
                for w in line["words"]:
                    middle = (w[1] + w[3]) / 2
                    left = next((c for c in reversed(cell) if -2 < w[0] - c["right"] < 5.5 and abs(middle - c["y"]) < 3.5), None)
                    if left:
                        left["right"], left["text"] = w[2], left["text"] + " " + w[4]
                    else:
                        cell.append({"x": w[0], "right": w[2], "y": middle, "text": w[4]})
                roll["cells"] += [{"response": response, "block": (response, line["page"], line["side"]), "x": c["x"], "line": (j, c["y"]), "text": c["text"]}
                                  for c in cell]
            j += 1
        roll["end"] = j
        rolls.append(roll)
        i = j
    return rolls


def name_parts(name):
    surname, _, given = re.sub(r"^(\w{3,})\. ", r"\1, ", name).partition(",")
    return re.sub(r"[^A-Z]", "", surname.upper()), re.sub(r"[^A-Z]", "", given.upper())


def match_names(roll, roster, date):
    """Give every printed name its member (roster: name -> district, seated from). Misread names are settled by likeness, and by the
    alphabetical order of the printed columns. Returns None unless each name fits one member and none is used twice."""
    roster = roster | {old: roster[new] for old, new in PRINTED_AS.items() if new in roster and old not in roster}
    seen = {n: first for n, (_, first) in roster.items()}
    roster = {n: (d, *name_parts(n)) for n, (d, _) in roster.items()}
    cells = []
    for c in roll["cells"]:
        text = re.sub(r"\bSpeaker\b.*", "", c["text"]).strip(" ,.'|_-~*")
        if len(re.sub(r"[^A-Za-z]", "", text)) >= 2:
            text = re.sub(r", ?[I1l|]\.?$", ",", text)  # an initial J or I the scan leaves in doubt
            text = re.sub(r", ?8\b", ", S", text)
            cells.append(c | {"text": re.sub(r"[^\w,.' ~-]", "", text), "name": None})
    used = set()

    def likeness(text, name):
        surname, given = name_parts(text)
        _, r_surname, r_given = roster[name]
        if given and r_given and given[0] != r_given[0]:
            # a misread initial: only the order of the names can settle it
            return SequenceMatcher(None, surname, r_surname).ratio() / 2
        pairs = [(surname, r_surname), (surname + given, r_surname + r_given)]
        # scans read "rn" as "m" and the reverse
        pairs += [(a.replace("RN", "M"), b.replace("RN", "M")) for a, b in pairs]
        return max(SequenceMatcher(None, a, b).ratio() for a, b in pairs)

    def free():
        return [n for n in roster if roster[n][0] not in used]

    def take(cell, name, how):
        cell["name"], cell["how"] = name, how
        used.add(roster[name][0])

    for exact in (True, False):
        for c in cells:
            if c["name"]:
                continue
            surname, given = name_parts(c["text"])
            same = [n for n in free() if roster[n][1] == surname and not (given and roster[n][2] and given[0] != roster[n][2][0])]
            if len({roster[n][0] for n in same}) > 1 and not given:
                # a surname printed bare has one holder that day: the other took a seat later in the session
                same = [n for n in same if seen[n] <= date]
            fits = {roster[n][0] for n in same}
            if len(fits) == 1 and (exact is False or given or not roster[same[0]][2]):
                take(c, same[0], "exact")
    for c in cells:
        if c["name"]:
            continue
        scores = sorted(((likeness(c["text"], n), n) for n in free()), reverse=True)
        other = [s for s, n in scores if roster[n][0] != roster[scores[0][1]][0]] if scores else []
        if scores and scores[0][0] >= .7 and scores[0][0] - (other or [0])[0] >= .12:
            take(c, scores[0][1], "near")
    for c in cells:
        # a clear surname with a misread initial, when one holder is left
        same = [n for n in free() if roster[n][1] == name_parts(c["text"])[0]]
        if not c["name"] and len({roster[n][0] for n in same}) == 1:
            take(c, same[0], "last holder")
    # columns run alphabetically, each on from the one before
    orders = []
    for block in sorted({c["block"] for c in cells}):
        column, last = 0, None
        for c in sorted((c for c in cells if c["block"] == block), key=lambda c: c["x"]):
            column += last is not None and c["x"] - last > 15
            last, c["column"] = c["x"], column
        order = sorted((c for c in cells if c["block"] == block), key=lambda c: (c["column"], c["line"]))
        orders.append(order)
    found = -1
    while found < len(used):  # a name placed can settle its neighbours
        found = len(used)
        for i, c, order in [(i, c, order) for order in orders for i, c in enumerate(order)]:
            if c["name"]:
                continue
            low = next((name_parts(k["name"]) for k in reversed(order[:i]) if k["name"]), ("", ""))
            high = next((name_parts(k["name"]) for k in order[i + 1:] if k["name"]), ("ZZ", ""))
            between = [n for n in free() if low < roster[n][1:] < high and likeness(c["text"], n) >= .25]
            if len({roster[n][0] for n in between}) == 1:
                take(c, between[0], "order")
    roll["unread"] = [c["text"] for c in cells if not c["name"]]
    roll["guessed"] = [(c["text"], c["name"], c["how"]) for c in cells if c["name"] and c["how"] != "exact"]
    roll["members"] = [{"name": c["name"], "response": c["response"], "district": str(roster[c["name"]][0])} for c in cells if c["name"]]
    # bits without a capital are specks, not names; a name lost that way would show in the count
    return not any(re.search(r"[A-Z]", t) for t in roll["unread"])


CALL = re.compile(
    r"\b([HS][BR])\s?(\d+),?\s+P\.?N\.?\s?(\d+)(?!\d|\s*(?:\(Amended\)\s*)?By Rep)"
    r"|(?:CONSIDERATION|DISCUSSION|DEBATE) OF ([HS][BR]) ?(\d+)\s+CONTINUED"
    r"|\b([HS][BR])\s?(\d+) \([Pp].{1,4}N.{1,3}(\d+)\)[^A-Za-z]{0,8}The\s+Senate\s+proceeded")


def question(lines, start):
    """The last question put before a roll call."""
    before = " ".join(x["text"] for x in lines[max(0, start - 40):start] if not RUNNING_HEAD.search(x["text"]))
    asked = re.findall(r"((?:Will|Shall)\s+(?:the|a|said)\s[^?]{5,400}\?)", before, re.I)
    return asked[-1][0].upper() + asked[-1][1:] if asked else ""


def day_rolls(chamber, date, roster):
    """Every roll call of one chamber-day with the bill under consideration: a list of its one to three readings each."""
    readings = []
    for version in (".ocr", "", ".columns")[:3 if chamber == "H" and date in COLUMN_DAYS else 2]:
        lines = journal_lines(chamber, date, version)
        if lines is None:
            continue
        text, starts = "", []
        for line in lines:
            starts.append(len(text))
            text += line["text"] + " "
        calls = [(m.start(), f"{m[1] or m[4] or m[6]}{m[2] or m[5] or m[7]}", m[3] or m[8]) for m in CALL.finditer(text)]
        # a bill called up under a number the scan garbles still ends the one before it
        for m in re.finditer(r"\bThe (?:Senate|House) proceeded to\b|\bM\w{1,3}\. [A-Z][A-Z. ]+ called up\b", text):
            if not any(m.start() - 60 < c < m.start() + 200 for c, _, _ in calls):
                calls.append((m.start(), "unread", None))
        calls.sort()
        rolls = roll_calls(lines)
        for roll in rolls:
            at = starts[roll["start"]]
            roll["bill"], roll["printer"], roll["call"] = next(((b, p, c) for c, b, p in reversed(calls) if c < at), (None, None, None))
            row = bisect_right(starts, roll["call"]) - 1 if roll["call"] is not None else 0
            roll["call_place"] = (lines[row]["page"], lines[row]["side"], lines[row]["words"][0][1]) if roll["call"] is not None else (0, 0, 0)
            roll["question"] = question(lines, roll["start"])
            roll["lead"] = text[max(roll["call"] or 0, at - 200000):at]
            read = match_names(roll, roster, date)
            count = defaultdict(int)
            for member in roll["members"]:
                count[member["response"]] += 1
            roll["tally"] = (roll["printed"].get("Yea"), roll["printed"].get("Nay"))
            roll["count"] = (count["Yea"], count["Nay"])
            roll["other"], roll["total"] = count["NV"] + count["Excused"], sum(count.values())
            roll["good"] = read and roll["count"][0] > 0
        readings.append(rolls)
    if len(readings) < 2:
        return [[r] for r in (readings or [[]])[0]]
    # the same roll call sits at the same spot of the page in both readings
    merged = [[r] for r in readings[0]]
    for r in (r for reading in readings[1:] for r in reading):
        twin = [m for m in merged if m[0]["place"][:2] == r["place"][:2] and abs(m[0]["place"][2] - r["place"][2]) < 15]
        if twin:
            twin[0].append(r)
        else:
            merged.append([r])
    return sorted(merged, key=lambda m: m[0]["place"])


NOT_ON_BILL = re.compile(r"advise and consent|nominat|pass finally|adopt the resolution|concur in", re.I)


MOTIONS = r"(suspen|reconsider|recommit|re-refer|postpone|table|previous question|limit debate|revert|concur|adjourn)"
MOTION_KINDS = {"suspen": "suspend the rules", "reconsider": "reconsider", "recommit": "recommit", "re-refer": "re-refer", "postpone": "postpone",
                "table": "table", "previous question": "previous question", "limit debate": "limit debate", "revert": "revert to a prior printer's number",
                "concur": "concur", "adjourn": "adjourn"}


def is_floor_question(group, chamber, vote):
    """Whether the question put can be the history's vote, so an amendment with the same count is not taken for passage."""
    asked = next((r["question"] for r in group if r["question"]), "")
    if re.search(r"agree to the amendments?\?|ruling of the chair|nominat", asked, re.I):
        return False
    # the Senate concurs by motion, the House does not
    return chamber == "S" or "reconsider" in vote["description"] or not re.search(r"agree to the motion\?", asked)


def best_reading(group, tally=None):
    """The fullest reading whose names fit the printed tally; readings that fit must agree on every member they both place."""
    printed = [tally] if tally else [r["tally"] for r in group if None not in r["tally"]]
    # names under an unread NAYS heading would swell the yeas past their count
    printed = printed or [(r["tally"][0], 0) for r in group]
    fits = [r for r in group if r["count"] in printed]
    # leftover bits of print may be a lost name, unless a second reading gives the same counts
    complete = fits if len(fits) > 1 else [r for r in fits if r["good"]]
    votes = [{m["name"]: m["response"] for m in r["members"]} for r in complete]
    if any(v[n] != w[n] for v in votes for w in votes for n in v.keys() & w.keys()):
        return None
    return max(complete, key=lambda r: (r["good"], len(r["members"])), default=None)


def bills_of(group):
    """The bill called up last before the roll call; the two readings may see its number differently."""
    page, side, y = max(r["call_place"] for r in group)
    return {r["bill"] for r in group if r["call_place"][:2] == (page, side) and abs(r["call_place"][2] - y) < 40}


def describe(group):
    roll = next((r for r in group if r["question"]), group[0])
    amendment = re.findall(r"amendment\s+No\.?\s*(A?\s?\d{3,5})\b", roll["lead"])
    text = squish(roll["question"]).replace("fmally", "finally").replace(" ?", "?").replace("[", "")
    if "amendment" in text and "concur" not in text and amendment:
        number = re.sub(r"^4(?=\d{4}$)", "", amendment[-1].replace(" ", "").lstrip("A"))  # "A0072" scanned as "40072"
        text = f"{text} (amendment A{number})"
    if re.search(r"agree to the motion\?", text):
        moved = re.findall(r"(?:\bmov\w+|\bmotion|MOTION|request)\b.{0,250}?" + MOTIONS, roll["lead"][-8000:], re.I) or re.findall(MOTIONS, roll["lead"][-600:], re.I)
        if moved:
            kind = moved[-1].lower()
            text = f"{text} ({next(v for k, v in MOTION_KINDS.items() if k in kind)})"
    return text or "Roll call"


def add_members(bills, seats, notes, first_year=1995):
    """Fill the votes of each bill from the journals, and add the other roll calls taken on it before its floor vote."""
    days = defaultdict(list)
    for (session, code), bill in bills.items():
        bill["votes"] = floor_votes(bill)
        for v in bill["votes"]:
            days[v["chamber"], v["date"]].append((session, code, v))
    for (chamber, date), floor in sorted(days.items()):
        if int(date[:4]) < first_year:
            continue
        groups = day_rolls(chamber, date, seats[floor[0][0], chamber])
        if not groups:
            notes.append(f"{chamber} {date}: no journal")
        taken = set()
        for session, code, vote in floor:
            number = f"{code[:2]}{int(code[2:])}"
            tally = (vote["yeas"], vote["nays"])
            fits = [i for i, g in enumerate(groups) if i not in taken and number in bills_of(g) and is_floor_question(g, chamber, vote) and any(tally in (r["tally"], r["count"]) for r in g)]
            if not fits:
                notes.append(f"{number} {date} {chamber} {tally}: no roll call found in the journal")
                continue
            taken.add(fits[0])
            group = groups[fits[0]]
            vote["at"] = group[0]["place"]
            printers = [int(r["printer"]) for r in group if r["printer"] and r["bill"] == number]
            if printers and not set(printers) & set(bills[session, code]["printers"]):
                notes.append(f"{number} {date} {chamber} {tally}: printer's number {printers} is not the bill's")
            roll = best_reading(group, tally)
            if roll:
                vote |= {"roll_call": roll["members"], "other": roll["other"]}
            else:
                notes.append(f"{number} {date} {chamber} {tally}: names unread " + str([(r["tally"], r["count"], r["unread"]) for r in group]))
        for session, code in sorted({(s, c) for s, c, _ in floor}):
            number, bill = f"{code[:2]}{int(code[2:])}", bills[session, code]
            last = max((v["at"] for _, c, v in floor if c == code and "at" in v), default=(0, 0, 0))
            for i, g in enumerate(groups):
                if number not in bills_of(g) or i in taken:
                    continue
                # after the bill's last vote, a roll call counts only if the bill is named again just before it
                named = any(re.search(rf"\b{number[:2]} ?{number[2:]}\b", re.split(r"determined in the", r["lead"])[-1]) for r in g)
                if (g[0]["place"] > last and not named) or "(adjourn)" in describe(g) or any(NOT_ON_BILL.search(r["question"]) for r in g):
                    notes.append(f"{number} {date} {chamber} {g[0]['tally']}: left out, {describe(g)[:90]}")
                    continue
                roll = best_reading(g)
                tallies = {r["tally"] for r in g if None not in r["tally"]}
                if not roll and len(tallies) != 1:
                    notes.append(f"{number} {date} {chamber}: tally unread, {describe(g)[:90]}")
                    continue
                yeas, nays = roll["count"] if roll else tallies.pop()
                bill["votes"].append({"chamber": chamber, "date": date, "description": describe(g), "yeas": yeas, "nays": nays, "extra": True, "at": g[0]["place"],
                                      "other": roll["other"] if roll else None, "roll_call": roll["members"] if roll else []})
                if not roll:
                    notes.append(f"{number} {date} {chamber} {(yeas, nays)}: extra, names unread " + str([(r["tally"], r["count"], r["unread"]) for r in g]))
    for bill in bills.values():
        # motions put more than once the same day with the same result
        repeats = defaultdict(int)
        for v in sorted((v for v in bill["votes"] if "extra" in v), key=lambda v: (v["date"], v["at"])):
            key = (v["chamber"], v["date"], v["description"], v["yeas"], v["nays"])
            repeats[key] += 1
            if repeats[key] > 1:
                v["description"] += f", vote {repeats[key]}"
        order = {(v["chamber"], v["date"]): i for i, v in reversed(list(enumerate(bill["votes"])))}
        bill["votes"].sort(key=lambda v: (v["date"], order[v["chamber"], v["date"]], v.get("at", (0, 0, 0))))


# Write ----
def write(folder, name, record):
    path = OUT / folder / f"{name}.json"
    path.parent.mkdir(parents=True, exist_ok=True)
    temp = path.with_suffix(".tmp")
    temp.write_text(json.dumps(record, indent=2, ensure_ascii=False))
    os.replace(temp, path)


def words(text):
    return {w[:5] for w in re.findall(r"[a-z]{4,}", (text or "").lower())}


def main():
    with open(OUT / "PA_bills_to_process.csv") as f:
        listed = {row["uuid"]: row for row in csv.DictReader(f)}
    # Bills the earlier scrape holds as tallies, some of them second UUIDs of a listed bill
    held = {p.name.split("_")[0] for p in (ROOT / "output/votes").glob("PA*.json")}
    uuids = sorted(set(listed) | held)
    keys = {u: bill_key(u) for u in uuids}
    bills, seats = read_sessions(set(keys.values()))

    notes = []
    add_members(bills, seats, notes, int(sys.argv[1]) if len(sys.argv) > 1 else 1995)
    print("\n".join(notes))

    log = []
    for uuid in uuids:
        session, code = keys[uuid]
        row = dict.fromkeys(["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"], "")
        row["uuid"] = uuid
        log.append(row)
        bill = bills.get((session, code))
        if bill is None:
            row["found"] = "FALSE"
            continue
        ours = words(listed.get(uuid, {}).get("title"))
        row |= {"found": "TRUE", "page_title": bill["title"]}
        twins = [u for u in uuids if u != uuid and keys[u] == keys[uuid]]
        row["note"] = f"same bill as {', '.join(twins)}" if twins else ""
        if not ours:
            old = json.loads((ROOT / f"output/bill_metadata/{uuid}.json").read_text())
            ours = words(old["title"])
        overlap = len(ours & words(bill["title"])) / max(1, min(len(ours), len(words(bill["title"]))))
        row["same_bill"] = "TRUE" if overlap >= 0.6 else "FALSE"
        if overlap < 0.6:
            continue

        number = f"{code[:2]}{int(code[2:])}"
        ids = {"uuid": uuid, "state": "PA", "session": str(session), "state_bill_id": number}
        votes = bill["votes"]
        status = final_status(bill, code[0])
        floor = [v for v in votes if "extra" not in v]
        covered = "member" if all(v["roll_call"] for v in floor) else "tally"
        write("bill_metadata", uuid, ids | {"title": bill["title"], "description": None, "status": status,
              "state_url": f"https://www.palegis.us/legislation/bills/{session}/{number.lower()}", "votes_covered": covered})
        write("bill_history", uuid, ids | {"history": [{"date": a["date"], "action": action_text(a)} for a in bill["actions"]]})
        write("sponsors", uuid, ids | {"sponsors": [
            {"sponsor_name": surname_first(n), "sponsor_type": "sponsor" if i == 0 else "cosponsor", "chamber": b, "district": str(d)}
            for i, (n, b, d) in enumerate(bill["sponsors"])]})
        for old in (OUT / "votes").glob(f"{uuid}_*.json"):
            old.unlink()
        for n, v in enumerate(votes, 1):
            write("votes", f"{uuid}_{v['date'].replace('-', '')}_{n}", ids | {k: v[k] for k in ("chamber", "date", "description", "yeas", "nays", "other", "roll_call")})
        row |= {"status": status, "sponsors": len(bill["sponsors"]), "actions": len(bill["actions"]), "votes": len(votes), "member_votes": sum(bool(v["roll_call"]) for v in votes)}

    with open(OUT / "PA_scrape_log.csv", "w", newline="") as f:
        out = csv.DictWriter(f, fieldnames=log[0].keys())
        out.writeheader()
        out.writerows(log)


if __name__ == "__main__":
    main()
