##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build DE bill records (metadata, history, sponsors, votes) from the House and Senate Journals, 2001-2008
## Date: December 2026
## Author: Joe Loffredo
##################################################

# The journals print every recorded vote: the Yes count, and the names of everyone who did not vote Yes. The Yes list
# is the rest of the chamber's roster that day, kept only when it is exactly as long as the printed Yes count.
# Needs pdftotext, pdftoppm and tesseract. Downloads are checked against the repository's MD5 and kept in
# DE/intermediate/journals; the text is kept in DE/intermediate/text, and a rerun needs only the text.
# Usage (from the repo root): python3 DE/code/scrape_bills.py

import csv
import datetime as dt
import difflib
import hashlib
import html
import json
import os
import re
import subprocess
import sys
import tempfile
import time

API = "https://udspace.udel.edu/server/api/core/bitstreams"
ITEM = "https://udspace.udel.edu/items"
PDF, TEXT, OUT = "DE/intermediate/journals", "DE/intermediate/text", "DE/output"
FOLDERS = ["bill_metadata", "bill_history", "sponsors", "votes"]

# volume: repository item, then (file name, bitstream id, MD5) for each part
VOLUMES = json.load(open("DE/code/journal_files.json"))

# Members by assembly, from the roster at the front of each journal; dates are when a seat changed hands
HOUSE_141 = """Williams, Dennis P.|Plant, Hazel D.>2001-01-22|Scott, Arthur L.|DiPinto, Joseph G.|Keeley, Helene M.|Ennis, David H.
Smith, Wayne A.|Brady, David D.|Cathcart, Richard C.|Valihura, Robert J.|Lavelle, Gregory F.|Hudson, Deborah D.|VanSant, John F.
DiLiberto, Richard A.|Reynolds, Bruce C.|Houghton, William I.|Mulrooney, Michael P.|Spence, Terry R.|Gilligan, Robert F.|Roy, Roger P.
Maier, Pamela S.|Miro, Joseph E.|Boulden, Timothy U.|Oberle, William A.|Ulbrich, Stephanie A.|Viola, John J.|Lofink, Vincent A.
Ennis, Bruce C.|Thornburg, Pamela J.|Quillen, George Robert|Wagner, Nancy H.|Stone, Donna D.|Caulk, G. Wallace|Buckworth, Gerald A.
Ewing, J. Benjamin|Carey, V. George|Schroeder, John R.|Price, Shirley A.|Fallon, Tina|Lee, Clifford G.|West, Charles P."""
HOUSE_142 = """Williams, Dennis P.|Plant, Hazel D.|Keeley, Helene M.|DiPinto, Joseph G.|George, Melanie L.|Ennis, David H.|Smith, Wayne A.
Hall-Long, Bethany A.|Cathcart, Richard C.|Valihura, Robert J.|Lavelle, Gregory F.|Hudson, Deborah D.|VanSant, John F.
Schwartzkopf, Peter C.|Reynolds, Bruce C.|Houghton, William I.|Mulrooney, Michael P.|Spence, Terry R.|Gilligan, Robert F.|Roy, Roger P.
Maier, Pamela S.|Miro, Joseph E.|Boulden, Timothy U.|Oberle, William A.|Ulbrich, Stephanie A.|Viola, John J.|Lofink, Vincent A.
Ennis, Bruce C.|Thornburg, Pamela J.|Quillen, George Robert|Wagner, Nancy H.|Stone, Donna D.|Caulk, G. Wallace|Buckworth, Gerald A.
Ewing, J. Benjamin|Carey, V. George|Booth, Joseph W.|Hocker, Gerald W.|Fallon, Tina|Lee, Clifford G.|Atkins, John C."""
HOUSE_143 = """Williams, Dennis P.|Plant, Hazel D.|Keeley, Helene M.|DiPinto, Joseph G.|Marshall, Melanie George|McWilliams, Diana M.
Smith, Wayne A.|Hall-Long, Bethany A.|Cathcart, Richard C.|Valihura, Robert J.|Lavelle, Gregory F.|Hudson, Deborah D.|VanSant, John F.
Schwartzkopf, Peter C.|Longhurst, Valerie J.|Johnson, James J.|Mulrooney, Michael P.|Spence, Terry R.|Gilligan, Robert F.|Roy, Roger P.
Maier, Pamela S.|Miro, Joseph E.|Schooley, Teresa L.|Oberle, William A.|Ulbrich, Stephanie A.|Viola, John J.|Lofink, Vincent A.
Ennis, Bruce C.|Thornburg, Pamela J.|Outten, William R.|Wagner, Nancy H.|Stone, Donna D.|Caulk, G. Wallace|Buckworth, Gerald A.
Ewing, J. Benjamin|Carey, V. George|Booth, Joseph W.|Hocker, Gerald W.|Fallon, Tina|Lee, Clifford G.|Atkins, John C."""
HOUSE_144 = """Williams, Dennis P.|Plant, Hazel D.|Keeley, Helene M.|Brady, Gerald L.|Marshall, Melanie George|McWilliams, Diana M.
Smith, Wayne A.<2007-03-12|Short, Bryon H.>2007-04-14|Hall-Long, Bethany A.|Cathcart, Richard C.|Valihura, Robert J.|Lavelle, Gregory F.
Hudson, Deborah D.|Mitchell, John L.|Schwartzkopf, Peter C.|Longhurst, Valerie J.|Johnson, James J.|Mulrooney, Michael P.
Spence, Terry R.|Gilligan, Robert F.|Manolakos, Nick T.|Maier, Pamela S.|Miro, Joseph E.|Schooley, Teresa L.|Oberle, William A.
Kowalko, John A.|Viola, John J.|Lofink, Vincent A.|Ennis, Bruce C.<2007-11-03|Carson, William J.>2007-12-08|Thornburg, Pamela J.
Outten, William R.|Wagner, Nancy H.|Stone, Donna D.|Walls, Robert E.|Blakey, Donald A.|Ewing, J. Benjamin|Carey, V. George
Booth, Joseph W.|Hocker, Gerald W.|Short, Daniel B.|Lee, Clifford G.|Atkins, John C.<2007-03-27|Hastings, Gregory A.>2007-05-05"""
SENATE = """McDowell, Harris B.|Henry, Margaret Rose|Marshall, Robert I.|{d4}|Cloutier, Catherine L.|Sorenson, Liane M.|Blevins, Patricia M.
Sokola, David P.|{d9}|Amick, Steven H.|DeLuca, Anthony J.|Connor, Dorinda A.|McBride, David B.|{d14}|Cook, Nancy W.
Bonini, Colin R. J.|Still, John C.|Simpson, F. Gary|Adams, Thurman G.|Bunting, George H.|Venables, Robert L."""
VAUGHN = "Vaughn, James T."
ROSTER_TEXT = {
    "H2001": HOUSE_141, "H2003": HOUSE_142, "H2005": HOUSE_143, "H2007": HOUSE_144,
    "S2001": SENATE.format(d4="Winslow, Dallas", d9="Sharp, Thomas B.", d14=VAUGHN),
    "S2003": SENATE.format(d4="Copeland, Charles L.", d9="Peterson, Karen E.", d14=VAUGHN),
    "S2005": SENATE.format(d4="Copeland, Charles L.", d9="Peterson, Karen E.", d14=VAUGHN),
    "S2007": SENATE.format(d4="Copeland, Charles L.", d9="Peterson, Karen E.", d14=VAUGHN + "<2007-09-28|Ennis, Bruce C.>2007-11-03"),
}
MONTHS = "January|February|March|April|May|June|July|August|September|October|November|December"


# Journals ------------------------------------------------------------------
def journal_text(volume):
    """Pages of a volume, downloaded, checked and converted once."""
    pages = []
    for name, bitstream, md5 in VOLUMES[volume]["files"]:
        pdf = f"{PDF}/{volume}_{name.replace(' ', '_')}"
        txt = f"{TEXT}/{os.path.basename(pdf)[:-4]}.txt"
        if os.path.exists(txt):
            pages.append(open(txt).read())
            continue
        good = lambda: os.path.exists(pdf) and hashlib.md5(open(pdf, "rb").read()).hexdigest() == md5
        for _ in range(3):
            if good():
                break
            time.sleep(1)
            subprocess.run(["curl", "-sSL", "-m", "900", "-A", "Mozilla/5.0", "-o", pdf, f"{API}/{bitstream}/content"])
        if not good():
            sys.exit(f"{pdf} does not match its checksum")
        body = subprocess.run(["pdftotext", "-layout", pdf, "-"], capture_output=True, text=True, errors="replace").stdout
        if len(body.strip()) < 1000:
            body = ocr(pdf)
        with open(txt, "w") as f:
            f.write(body)
        pages.append(open(txt).read())
    return "\n".join(pages)


def ocr(pdf):
    with tempfile.TemporaryDirectory() as d:
        subprocess.run(["pdftoppm", "-r", "300", "-gray", "-png", pdf, f"{d}/p"], check=True)
        return "\f".join(
            subprocess.run(["tesseract", f"{d}/{p}", "-", "--psm", "4"], capture_output=True, text=True).stdout
            for p in sorted(os.listdir(d)))


def find_dates(text, start):
    """Positions where the journal states the day it is recording."""
    day = rf"({MONTHS})\.? +([0-9IlO]{{1,2}})[,.]? +(2 ?[0O] ?[0O] ?[0-9])"
    marks = []
    for pattern in [
        rf"(?:to order|reconvened|convened)[^.]{{0,20}}(?:\.m\.?)?[^.]{{0,30}}\bon\W+{day}",
        rf"LEGISLATIVE DAY[^\n]*(?:\n[^\n]*){{0,4}}?\n\W*{day}",
    ]:
        for m in re.finditer(pattern, text, re.I):
            d = re.sub("[Il]", "1", m[2]).replace("O", "0")
            try:
                date = dt.datetime.strptime(f"{m[1]} {d} {re.sub('[ O]', lambda x: '0' if x[0] == 'O' else '', m[3])}", "%B %d %Y").date()
            except ValueError:
                continue
            if start <= date.year <= start + 1:
                marks.append((m.start(), date))
    marks.sort()
    # a misread date would break the order
    keep = []
    for pos, date in marks:
        if (not keep or date >= keep[-1][1]) and not any(later < date for _, later in marks[marks.index((pos, date)) + 1:][:3]):
            keep.append((pos, date))
    return keep


def date_at(marks, pos):
    found = [d for p, d in marks if p <= pos]
    return found[-1] if found else None


# Members -------------------------------------------------------------------
def roster(volume, date=None):
    members = []
    for entry in re.split(r"[|\n]", ROSTER_TEXT[volume]):
        name, sign, when = re.match(r"([^<>]+)([<>]?)(.*)", entry).groups()
        when = dt.date.fromisoformat(when) if when else None
        if date is None or not sign or (sign == ">" and date >= when) or (sign == "<" and date < when):
            members.append(name.strip().upper())
    return members


def letters(x):
    return re.sub("[^a-z]", "", x.lower())


def match_member(token, members):
    """One member for a printed name, or None."""
    token = re.sub(r"^(Mr\.? )?(Acting )?(Speaker|President)( Pro Tem\w*)?|Representatives?(-Elect)?|Senators?(-Elect)?", "", token.strip()).strip(" .,-")
    m = re.match(r"^((?:[A-Z]\.? ?){1,2})[ .]+([A-Z]\S.*)$", token)
    initials, last = (letters(m[1]), m[2]) if m else ("", token)
    last = letters(last)
    if len(last) < 3:
        return None
    surname = lambda x: letters(x.split(",")[0])
    hits = [x for x in members if surname(x) == last]
    if not hits:
        close = difflib.get_close_matches(last, {surname(x) for x in members}, n=2, cutoff=.8)
        if len(close) == 1:
            hits = [x for x in members if surname(x) == close[0]]
    if not hits and last == "george":
        hits = [x for x in members if x.startswith("MARSHALL, MELANIE")]
    if len(hits) > 1 and initials:
        hits = [x for x in hits if letters(x.split(",")[1])[0] == initials[0]]
    return hits[0] if len(hits) == 1 else None


def number(x):
    x = re.sub(r"[IlJ!|i]", "1", x.replace(" ", "")).replace("O", "0").replace("S", "5")
    return int(x) if x.isdigit() else None


def parse_roll(block, volume, date):
    """Counts and members from the lines after 'was taken and revealed'."""
    members = roster(volume, date)
    flat = re.sub(r"\s+", " ", re.sub(r"\n\s*\d{1,3}\s*(?=\n|$)|\f", "\n", block))
    parts = re.split(r"\b(YES|NO|NOT VOTING(?: ?\([^)]*\))?|ABSENT|VACAN\w+|CONFLICT\w*)\s*[:;]", flat)
    counts, listed, problem = {}, {}, None
    for label, body in zip(parts[1::2], parts[2::2]):
        body = body.strip()
        kind = "NV" if label.startswith(("NOT", "CONFLICT")) else label
        if kind.startswith("VACAN"):
            continue
        only_count = re.match(r"([0-9IlOS!|]{1,2})(?=\W|$)", body)
        if only_count:
            counts[kind] = counts.get(kind, 0) + (number(only_count[1]) or 0)
            listed.setdefault(kind, None)
            continue
        m = re.match(r"(.*?)\s*[-–—·.]+\s*([0-9IlOSJ!|]{1,2})\W*$", body)
        if not m:
            problem = f"cannot read {kind}"
            continue
        names = [n for n in re.split(r",|;|&|\band\b|(?<=[a-z]{2})\. ?|(?<=[a-z]{3}) (?=[A-Z][a-z]{3})", re.sub(r"\((s|S)\)", "", m[1]))]
        names = [n for n in names if letters(re.sub(r"Representatives?|Senators?|Mr\.?|Acting|Speaker|President|Pro Tem\w*", "", n))]
        found = [match_member(n, members) for n in names]
        n = number(m[2])
        if None in found or len(set(found)) != len(found) or n != len(found):
            problem = f"{kind}: printed {m[2]}, read {names}"
        counts[kind] = counts.get(kind, 0) + (n or 0)
        listed[kind] = (listed.get(kind) or []) + found
    if counts.get("YES") is None:
        return None
    # one side is printed as a count only: its members are the ones not named
    rest = [k for k, v in listed.items() if v is None and counts[k] > 0]
    named = [x for v in listed.values() if v for x in v]
    left = [x for x in members if x not in named]
    if problem is None and (len(rest) > 1 or len(named) != len(set(named)) or len(left) != sum(counts[k] for k in rest)):
        problem = f"counts {counts} but {len(left)} members are left"
    roll = []
    if problem is None:
        code = {"YES": "Yea", "NO": "Nay", "NV": "NV", "ABSENT": "Absent"}
        sides = {k: v or [] for k, v in listed.items()}
        if rest:
            sides[rest[0]] = left
        roll = sorted(({"name": x, "response": code[k]} for k, v in sides.items() for x in v), key=lambda x: x["name"])
    return {"yeas": counts["YES"], "nays": counts.get("NO", 0), "other": counts.get("NV", 0) + counts.get("ABSENT", 0), "roll": roll, "problem": problem}


# Bills ---------------------------------------------------------------------
def bill_pattern(bill):
    digits = " ?".join({"1": "[1lI]", "0": "[0O]", "5": "[5S]"}.get(c, c) for c in str(bill["number"]))
    return re.compile(rf"(?<![A-Za-z])(?:{bill['chamber']}S ?[1-3lI] ?(?:/|to|for) ?)?{bill['chamber']}B ?{digits}(?![0-9])")


def read_bill(row):
    text = re.sub(r"\s+", " ", re.sub(r"<[^>]+>", " ", html.unescape(open(row["text_file"], errors="replace").read())))
    bill = {"uuid": row["uuid"], "term": row["term"][:4], "chamber": row["bill_num"][0], "number": int(re.sub(r"\D", "", row["bill_num"]))}
    head = re.search(r"SPONSOR: ?(.*?)(?:HOUSE OF REPRESENTATIVES|DELAWARE STATE SENATE)", text)
    bill["sponsor_line"] = head[1] if head else ""
    title = re.search(r"(?:HOUSE|SENATE) BILL NO\. ?\d+ (.*?)\s*(?:BE IT ENACTED|WHEREAS)", text)
    bill["title"] = title[1].strip() if title else row["title"]
    bill["pattern"] = bill_pattern(bill)
    return bill


def parse_sponsors(line, term):
    """Names after Rep./Reps. are matched to the House roster and after Sen./Sens. to the Senate's."""
    found, missed, chamber = [], [], None
    for piece in re.split(r"\b(Reps?|Sens?)\b\.?", line):
        if re.fullmatch(r"Reps?|Sens?", piece):
            chamber = "H" if piece.startswith("R") else "S"
            continue
        for token in re.split(r",|;|&", piece):
            if not letters(token):
                continue
            hit = match_member(token, roster(chamber + term))
            hits = [hit] if hit else [match_member(t, roster(chamber + term)) for t in token.split()]
            if None in hits:
                missed.append(token.strip())
            found += [(h, chamber) for h in hits if h and (h, chamber) not in found]
    return found, missed


def sentence(text, pos):
    """The journal paragraph around a position, with page breaks removed."""
    a = max(text.rfind("\n        ", 0, pos), text.rfind("\n    ", 0, pos), pos - 700)
    b = re.compile(r"\n {4,}(?=\S)|\n\s*\n").search(text, pos + 1)
    return re.sub(r"\s+", " ", text[a:b.start() if b else pos + 500]).strip()


def squash(x):
    return re.sub(r"\s+", " ", x).strip()


def events_for(bill, journals):
    """Everything the two journals record on a bill, in the order of the dates."""
    events, votes, seen_titles, final = [], [], [], None
    for chamber in "HS":
        j = journals[chamber + bill["term"]]
        text, marks, body_end = j["text"], j["marks"], j["body_end"]
        name = "House" if chamber == "H" else "Senate"
        # the index at the back gives the last action
        for m in bill["pattern"].finditer(text, body_end):
            entry = re.match(r"[^()]{0,600}?\(((?:[^()]|\([^()]*\)){4,140})\)\W*(?:p|P)", text[m.end():m.end() + 900]) or re.match(
                r"[^()]{0,600}?[Pp]ages? [\d, \n-]+\(((?:[^()]|\([^()]*\)){4,140})\)", text[m.end():m.end() + 900])
            if entry and chamber == "H" or entry and final is None:
                final = (squash(entry[1]).rstrip("."), squash(m[0]))
                seen_titles.append(squash(text[m.end():m.end() + entry.start(1) - 1]))
            elif entry and re.match(r"Passed House", squash(entry[1])):
                final = (squash(entry[1]).rstrip("."), squash(m[0]))
        for m in re.finditer(r"[Rr]oll\s+call(?:\s+vote)?\s+(?:on|was\s+taken\s+on)\s+(.{1,160}?)\s+(?:was\s+taken\s+)?(?:and\s+)?(?:was\s+)?revealed\W", text[:body_end], re.S):
            subject = squash(m[1])
            subject = re.sub(r" was taken( and)?$", "", subject)
            stop = re.compile(r"Therefore|declared|was defeated|was adopted|\n\s*(?:The roll|Roll call|A roll|Representative |Mr\. |[HS][BSARJC][A-Z]* ?\d)|marked present").search(text, m.end())
            block = text[m.end():stop.start() if stop else m.end() + 900]
            after = text[m.end() + len(block):m.end() + len(block) + 1500]
            result = re.split(r"\.\s*\n", after)[0]
            if re.search(r"consent", subject, re.I):
                # the sentence after the roll call names the bills it covered
                ours = bill["pattern"].search(result)
                if not ours:
                    continue
                subject = f"{subject} (including {squash(ours[0])})"
            elif not re.search(r"\b[HS][A-Z]{1,2}R? ?[\dlIOS]", subject):
                # the heading is unreadable: use the bill declared passed or defeated right after it
                ours = bill["pattern"].match(after.strip())
                if not ours or not re.search(r"declared|[Dd]efeated", result):
                    continue
                subject = squash(after.strip()[:re.search(r"\s+was\s", after.strip()).start()])
            elif not bill["pattern"].search(subject):
                continue
            subject = re.sub(r"\b([HS][AS]) [lI]\b", r"\1 1", subject).replace("Agenda .", "Agenda ")
            date = date_at(marks, m.start())
            roll = parse_roll(block, chamber + bill["term"], date)
            lost = re.search(r"not\s+having\s+received|[Dd]efeated|DEFEATED|failed", result)
            won = re.search(r"having\s+received|declared|passed|adopted", result)
            outcome = "defeated" if lost else "passed" if won else ""
            votes.append({"chamber": chamber, "date": date, "subject": subject, "roll": roll, "pos": m.start(), "raw": squash(block), "after": squash(after)[:220], "outcome": outcome})
            if roll:
                events.append((date, m.start(), f"{name}: Roll call on {subject}: {outcome} ({roll['yeas']}-{roll['nays']})"))
        for m in bill["pattern"].finditer(text[:body_end]):
            date, para = date_at(marks, m.start()), sentence(text, m.start())
            near = squash(text[max(0, m.start() - 250):m.end() + 250])
            tail = squash(text[m.end():m.end() + 420])
            label = re.sub(r"S [lI](?=\W)", "S 1", squash(m[0]))
            if chamber == "H" and re.match(r"(?: w/[^-–—]{0,40})? ?[-–—] ?[A-Z][A-Z .'’-]+[&;–—-]", tail) and re.search(r"[-–—] ?A[nN] [Aa][Cc][Tt]|Amend", tail):
                committee = re.search(r"[-–—] ?([A-Z][A-Zl,&' ]{5,70}?) ?[-–—] ?(?:An|Amend)", re.split(r" [HS]B \d", tail)[0])
                if committee and not re.search("REPRESENTATIVE|SENATOR", committee[1]):
                    events.append((date, m.start(), f"House: {label} introduced; assigned to {committee[1].replace('l', 'I').replace('TRA TION', 'TRATION').strip().title()} Committee"))
                    seen_titles.append(tail)
            if chamber == "S" and re.search(r"Sponsors?:", tail):
                tail = re.split(r" [HS][BJC]R? \d", tail)[0]
                tail_end = re.search(r"Sponsors?: ?(.{5,330}?); ?([A-Z][A-Za-z &.,]{4,45}?)(?: Comm\w*)?\.", tail)
                events.append((date, m.start(), f"Senate: {label} introduced" + (f"; assigned to {tail_end[2].strip()}" if tail_end and not re.search(r"Sen|Rep|\b[A-Z]\.", tail_end[2]) else "")))
                seen_titles.append(tail)
            report = re.match(r"(?: [wa][/a]?b? ?[HS]A[^-–—]{0,25})? ?[-–—] ?((?:[\dSIl]+ ?(?:M|F|U|Merits?|Favorable|Unfavorable|On Its Merits?)[,; ]*(?:and )?)+)", tail)
            if report:
                events.append((date, m.start(), f"{name}: {label} reported from committee ({re.sub('(?<![A-Za-z])[Il](?=[ MFU]|$)', '1', re.sub('S(?=[MFU])', '5', report[1])).strip(' ,;')})"))
            if re.search(r"requested that [^.]{0,60}" + bill["pattern"].pattern + r"[^.]{0,60}be\s+stricken", para) and not re.search(r"[HS]A \d+ to " + bill["pattern"].pattern, para):
                events.append((date, m.start(), f"{name}: {label} stricken"))
            if re.search(re.escape(label) + r"[^.;]{0,40}was (?:laid|placed) on the (?:Speaker.s )?[Tt]able", near):
                events.append((date, m.start(), f"{name}: {label} laid on the table"))
    # a bill is introduced once in a chamber (each substitute counts as new); later listings are agendas and amendments
    kept, seen = [], set()
    first = {}
    for e in sorted(events, key=lambda e: (e[0] or dt.date.min, e[1])):
        m = re.match(r"(House|Senate): (.*?) introduced", e[2])
        if m:
            key = (m[1], re.sub(r"[^A-Z0-9]", "", re.sub(r" (?:for|to) |/", "", m[2].replace("l", "1")).replace("SBS", "SB5")))
            acted = any(k.startswith(m[1]) and "introduced" not in k for _, _, k in kept)
            if key in seen or "Placed With" in e[2].title() or (acted and "S" not in m[2].split("B")[0][1:]):
                continue
            seen.add(key)
        if e[2] not in [k[2] for k in kept if k[0] == e[0]]:
            kept.append(e)
    events = kept
    if final:
        final = (final[0], re.sub(r"S [lI](?=\W)", "S 1", final[1]))
        final = (re.sub(r"\s*by\s*the\s*Governor\s*", " by the Governor ", final[0]).strip(), final[1])
        signed = re.search(r"Signed\s*by the Governor (\d+)/(\d+)/(\d+)", final[0])
        if signed:
            mm, dd, yy = map(int, signed.groups())
            events.append((dt.date(yy % 100 + 2000, mm, dd), 10 ** 9, f"Signed by the Governor ({final[1]})"))
    return events, votes, seen_titles, final


def overlap(a, b):
    words = lambda x: {w[:6] for w in re.findall(r"[a-z]{4,}", x.lower())}
    a, b = words(a), words(b)
    return len(a & b) / min(len(a), len(b)) if a and b else 0


WRITTEN = set()


def write(folder, name, x):
    WRITTEN.add(f"{name}.json")
    with open(f"{OUT}/{folder}/{name}.json.tmp", "w") as f:
        json.dump(x, f, indent=2, ensure_ascii=False)
    os.replace(f"{OUT}/{folder}/{name}.json.tmp", f"{OUT}/{folder}/{name}.json")


def load_journals():
    journals = {}
    for volume in VOLUMES:
        text = journal_text(volume)
        last_roll = [m.end() for m in re.finditer(r"[Rr]oll\s+call", text)][-1]
        journals[volume] = {"text": text, "marks": find_dates(text, int(volume[1:])), "body_end": last_roll + 3000}
    return journals


if __name__ == "__main__":
    for d in [PDF, TEXT] + [f"{OUT}/{f}" for f in FOLDERS]:
        os.makedirs(d, exist_ok=True)
    journals = load_journals()
    rows = list(csv.DictReader(open(f"{OUT}/DE_bills_to_process.csv")))
    bills = [read_bill(r) for r in rows]
    log = []
    for row, bill in zip(rows, bills):
        events, votes, titles, final = events_for(bill, journals)
        twins = [b["uuid"] for b in bills if b is not bill and (b["term"], b["chamber"], b["number"]) == (bill["term"], bill["chamber"], bill["number"])]
        notes = [f"same bill as {', '.join(twins)}"] if twins else []
        entry = {"uuid": bill["uuid"], "found": bool(events or final), "same_bill": "", "page_title": titles[0][:200] if titles else "", "status": "", "sponsors": "", "actions": "", "votes": "", "member_votes": ""}
        log.append(entry)
        if not entry["found"]:
            entry["note"] = "; ".join(notes + ["not in the journals"])
            continue
        if max([overlap(bill["title"], t) for t in titles] or [0]) < .6:
            entry["note"] = "; ".join(notes + ["journal title does not confirm the bill"])
            continue
        entry["same_bill"] = True
        assembly = 141 + (int(bill["term"]) - 2001) // 2
        ids = {"uuid": bill["uuid"], "state": "DE", "session": f"{assembly}{'st' if assembly == 141 else 'nd' if assembly == 142 else 'rd' if assembly == 143 else 'th'} General Assembly ({bill['term']}-{int(bill['term']) + 1})",
               "state_bill_id": f"{bill['chamber']}B{bill['number']}"}
        events = sorted((e for e in events if e[0]), key=lambda e: (e[0], e[1]))
        end = final[0] if final else events[-1][2]
        enacted = bool(re.search(r"Signed\s*by|Second Leg|Became Law|without (?:the )?signature", end, re.I))
        status = f"Enacted ({end})" if enacted else f"Vetoed ({end})" if re.search("veto", end, re.I) else end
        if final and re.match(r"[HS]S", final[1]):
            notes.append(f"final action is on the substitute, {final[1]}")
        sponsors, missed = parse_sponsors(bill["sponsor_line"], bill["term"])
        if missed:
            notes.append(f"sponsor not read: {missed}")
        votes = sorted((v for v in votes if v["roll"] and v["date"]), key=lambda v: (v["date"], v["pos"]))
        # every passage in the journal needs its roll call
        for chamber, name in [("H", "House"), ("S", "Senate")]:
            j = journals[chamber + bill["term"]]
            n = 0
            for m in bill["pattern"].finditer(j["text"][:j["body_end"]]):
                n += bool(re.match(r"[^.;:]{0,50}?\s+was\s+(?:DEFEATED|[Dd]efeated|declared\s+(?:passed|[Dd]efeated|DEFEATED))", j["text"][m.end():m.end() + 120])) and not re.search(r"[HS]A \S+ to\s*$", j["text"][m.start() - 12:m.start()])
            have = sum(v["chamber"] == chamber and not re.match(r"[HS]A \S+ to", v["subject"]) for v in votes)
            if n > have:
                notes.append(f"{name} journal declares {n} results, {have} roll calls read")
        for n, v in enumerate(votes, 1):
            if v["roll"]["problem"]:
                notes.append(f"vote {n} tally only: {v['roll']['problem'][:160]}")
            write("votes", f"{bill['uuid']}_{v['date']:%Y%m%d}_{n}", {**ids, "chamber": v["chamber"], "date": str(v["date"]), "description": f"{v['subject']}: {v['outcome']}".rstrip(": "),
                  "yeas": v["roll"]["yeas"], "nays": v["roll"]["nays"], "other": v["roll"]["other"], "roll_call": v["roll"]["roll"]})
        write("bill_metadata", bill["uuid"], {**ids, "title": bill["title"], "description": bill["title"], "status": status,
              "state_url": f"{ITEM}/{VOLUMES[bill['chamber'] + bill['term']]['item']}", "votes_covered": "member"})
        write("bill_history", bill["uuid"], {**ids, "history": [{"date": str(e[0]), "action": e[2]} for e in events]})
        write("sponsors", bill["uuid"], {**ids, "sponsors": [{"sponsor_name": x, "sponsor_type": "cosponsor" if k else "sponsor", "chamber": c} for k, (x, c) in enumerate(sponsors)]})
        entry.update(status=status, sponsors=len(sponsors), actions=len(events), votes=len(votes), member_votes=sum(bool(v["roll"]["roll"]) for v in votes), note="; ".join(notes))
    # vote files an earlier run numbered differently are set aside
    for name in set(os.listdir(f"{OUT}/votes")) - WRITTEN:
        os.makedirs("DE/intermediate/stale_votes", exist_ok=True)
        os.replace(f"{OUT}/votes/{name}", f"DE/intermediate/stale_votes/{name}")
    with open(f"{OUT}/DE_scrape_log.csv", "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=["uuid", "found", "same_bill", "page_title", "status", "sponsors", "actions", "votes", "member_votes", "note"])
        w.writeheader()
        w.writerows({k: str(v).upper() if isinstance(v, bool) else v for k, v in e.items()} for e in log)
    print(sum(e["found"] for e in log), "of", len(log), "bills found;", sum(e["votes"] or 0 for e in log), "votes")
