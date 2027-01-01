"""Extract bill text without the paid Claude transcription (the <st>_parse.py scripts).

Writes <file stem>_html.txt next to each source file in text/state-scrapers/<st>_bill_text_files.csv,
with insertions as <u class="amendmentInsertedText"> and deletions as <strike class="amendmentDeletedText">:
- PDFs with a text layer: pdfplumber; struck/underlined text found from the rule drawn
  through or under each character, bold italics (NV), bold (MO) and italics (KS) from the font name.
- PDFs whose text layer is unreadable (custom font encodings, e.g. MO 2001-2003): tesseract OCR,
  no markup.
- NV 1999 Word HTML: blue text is inserted, red is deleted, green margin numbers are dropped.
- MI Word HTML (saved as .txt): bold is inserted, <s> is deleted, bold margin numbers are dropped.

Usage (from the repo root): .venv/bin/python text/state-scrapers/pdf_free_parse.py <st> [uuids.csv] [--force]
Existing _html.txt files are skipped unless --force (used to replace Claude transcriptions that
repeated or dropped pages, scan fix Dec 2026).
"""

import csv
import html
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

import pdfplumber

INS = '<u class="amendmentInsertedText">'
DEL = '<strike class="amendmentDeletedText">'

# rules: struck/underlined rules mark deletions/insertions; bold_italic: insertions in bold italics;
# italic: insertions in italics (KS); line_numbers: strip margin line numbers (dotted "1.12" too with
# page_line_numbers, MN; right-margin numbers with trailing_line_numbers, OH); brackets: [text] is
# deleted matter; bold: insertions in bold (MO); unmark: regex of marked headings that are not insertions (NC, MO)
STATES = {
    "mt": dict(rules=True),
    "co": dict(rules=True),
    # IA scans can open with the study bill; the numbered file starts at "(SUCCESSOR TO SSB 3037)"
    "ia": dict(rules=True, line_numbers=True, start=r"SUCCESSOR\s+TO"),
    "mo": dict(rules=True, bold=True, line_numbers=True, brackets=True, unmark=r"AN ACT"),
    "ar": dict(rules=True, line_numbers=True),
    "ct": dict(rules=True, line_numbers=True, brackets=True),
    "md": dict(rules=True, line_numbers=True),
    "me": dict(rules=True, line_numbers=True),
    "id": dict(rules=True, line_numbers=True),
    "ri": dict(rules=True, line_numbers=True),
    "sd": dict(rules=True),
    "ak": dict(rules=True, line_numbers=True, brackets=True),
    "nc": dict(rules=True, line_numbers=True, unmark=r"GENERAL ASSEMBLY OF NORTH CAROLINA[^<\n]*"),
    "oh": dict(rules=True, trailing_line_numbers=True),
    "nv": dict(rules=False, bold_italic=True, line_numbers=True, brackets=True),
    "vt": dict(rules=True, line_numbers=True),
    "ga": dict(rules=True, line_numbers=True),
    "ks": dict(rules=True, italic=True, line_numbers=True),
    "ky": dict(rules=True, line_numbers=True),
    "mn": dict(rules=True, line_numbers=True, page_line_numbers=True),
    "ms": dict(rules=True, line_numbers=True),
    "nd": dict(rules=True, line_numbers=True),
    "ne": dict(rules=True, line_numbers=True),
    "al": dict(rules=True, line_numbers=True),
    "la": dict(rules=True, line_numbers=True),
    # OR: new matter bold, deleted matter [italic]; section labels are bold too
    "or": dict(bold=True, line_numbers=True, brackets=True,
               unmark=r"SECTION\s+\d+[a-z]?\.|Sec\.\s+\d+[a-z]?\.|(?:Enrolled|[A-Z]-Engrossed|Introduced)?\s*(?:Senate|House)\s+Bill\s+\d+|Be\s+It\s+Enacted\s+by\s+the\s+People\s+of\s+the\s+State\s+of\s+Oregon:"),
    # MI Word HTML (.txt): bold is new language, <s> is deleted; bold margin numbers dropped
    "mi": dict(word_html="mi", unmark=r"(?:HB|SB)-\d+,\s+As [^<\n]*|(?:(?:SENATE|HOUSE)\s+SUBSTITUTE\s+FOR\s*|(?:HOUSE|SENATE)\s+(?:BILL|JOINT\s+RESOLUTION)\s+NO\.\s+\d+\s*)+|THE\s+PEOPLE\s+OF\s+THE\s+STATE\s+OF\s+MICHIGAN\s+ENACT:"),
}


def write_atomic(path, text):
    tmp = Path(str(path) + ".part")
    tmp.write_text(text, encoding="utf-8")
    os.replace(tmp, path)


def readable(text):
    """Share of word tokens that look like English words; garbled layers score near 0.
    Number-only tokens are left out so census-block tables don't read as garbled."""
    words = [w for w in re.findall(r"\S+", text) if re.search(r"[A-Za-z]", w)]
    if len(words) < 30:
        return 0.0
    good = sum(bool(re.fullmatch(r"[\(\[]?[A-Za-z][a-z]*[A-Za-z'\.,;:\)\]]*", w)) and bool(re.search(r"[aeiouyAEIOUY]", w)) for w in words)
    return good / len(words)


def char_flags(page, opts):
    """Per-character 'ins' / 'del' / None."""
    rules = []
    if opts.get("rules"):
        for r in page.rects + page.lines + page.curves:
            if abs(r["bottom"] - r["top"]) <= 2.0 and (r["x1"] - r["x0"]) > 1.5:
                rules.append((r["x0"], r["x1"], (r["top"] + r["bottom"]) / 2))
    flags = []
    for c in page.chars:
        flag = None
        if opts.get("bold_italic"):
            f = c.get("fontname", "")
            if "Bold" in f and ("Italic" in f or "Oblique" in f):
                flag = "ins"
        if opts.get("italic") and ("Italic" in c.get("fontname", "") or "Oblique" in c.get("fontname", "")):
            flag = "ins"
        # MO sets its deletion brackets in bold too
        if opts.get("bold") and "Bold" in c.get("fontname", "") and c["text"] not in "[]":
            flag = "ins"
        if rules and c["text"].strip():
            h = c["bottom"] - c["top"]
            cx = (c["x0"] + c["x1"]) / 2
            for x0, x1, y in rules:
                if x0 - 0.5 <= cx <= x1 + 0.5:
                    rel = (y - c["top"]) / h if h else 0
                    if 0.3 <= rel <= 0.8:
                        flag = "del"
                        break
                    if 0.85 <= rel <= 1.35:
                        flag = "ins"
                        break
        flags.append(flag)
    return flags


def page_text(page, opts):
    # WordPerfect box-drawing glyphs are margin rules, not text (CO session laws)
    page = page.filter(lambda o: o.get("object_type") != "char" or "BoxDrawing" not in o.get("fontname", ""))
    chars = page.chars
    flags = char_flags(page, opts)
    items = sorted(zip(chars, flags), key=lambda cf: (round(cf[0]["top"] / 3), cf[0]["x0"]))
    lines, cur, last_top = [], [], None
    for c, f in items:
        if last_top is not None and abs(c["top"] - last_top) > 3:
            lines.append(cur)
            cur = []
        cur.append((c, f))
        last_top = c["top"]
    if cur:
        lines.append(cur)

    out = []
    for line in lines:
        line.sort(key=lambda cf: cf[0]["x0"])
        pieces, prev = [], None
        for c, f in line:
            if prev is not None and c["x0"] - prev["x1"] > 0.15 * (c["size"] or 10):
                # a space inside a marked run belongs to that run
                pieces.append((" ", f if f == prev_flag else None))
            pieces.append((c["text"], f))
            prev, prev_flag = c, f
        out.append(pieces)
    return out


def render(lines, opts):
    text_lines = []
    for pieces in lines:
        s, state = "", None
        for t, f in pieces:
            if f != state:
                if state == "ins":
                    s += "</u>"
                elif state == "del":
                    s += "</strike>"
                if f == "ins":
                    s += INS
                elif f == "del":
                    s += DEL
                state = f
            s += t
        s += "</u>" if state == "ins" else "</strike>" if state == "del" else ""
        text_lines.append(s)
    text = "\n".join(text_lines)
    return clean(text, opts)


def clean(text, opts):
    if opts.get("page_line_numbers"):
        text = re.sub(r"(?m)^\s*\d{1,3}\.\d{1,2}(?=\s)", "", text)
    if opts.get("line_numbers"):
        text = re.sub(r"(?m)^\s*\d{1,2}(?=\s)", "", text)
    if opts.get("trailing_line_numbers"):
        text = re.sub(r"(?m)[ \t]+\d{1,3}[ \t]*(?=(?:</u>|</strike>)?$)", "", text)
    if opts.get("italic"):
        # KS sets the session line and enacting clause in italics too; they are not inserted matter
        text = re.sub(re.escape(INS) + r"(\s*(?:Session of \d{4}|Be it enacted by the Legislature of the State of Kansas:)\s*)</u>", r"\1", text)
    if opts.get("brackets"):
        # deleted matter often runs over several lines
        text = re.sub(r"\[(?!TRULY AGREED|omitted material)([^\[\]<>]{1,4000})\]", DEL + r"[\1]</strike>", text)
    # merge tags split across lines and drop empty ones
    text = re.sub(r"</u>(\s*)" + re.escape(INS), r"\1", text)
    text = re.sub(r"</strike>(\s*)" + re.escape(DEL), r"\1", text)
    text = re.sub(re.escape(INS) + r"\s*</u>", " ", text)
    text = re.sub(re.escape(DEL) + r"\s*</strike>", " ", text)
    if opts.get("unmark"):
        # after the merges; a header can also open a run that carries on below it,
        # and stacked headers (MI) come off one per pass
        for _ in range(3):
            text = re.sub(re.escape(INS) + r"\s*(" + opts["unmark"] + r")\s*</u>", r"\1", text)
            text = re.sub(re.escape(INS) + r"\s*(" + opts["unmark"] + r")[ \t]*\n", lambda m: m.group(1) + "\n" + INS, text)
    text = re.sub(r"[ \t]+", " ", text)
    text = re.sub(r"\n\s*\n+", "\n\n", text)
    return text.strip() + "\n"


def ocr(pdf_path):
    with tempfile.TemporaryDirectory() as d:
        subprocess.run(["pdftoppm", "-r", "300", "-png", str(pdf_path), f"{d}/p"], check=True)
        pages = []
        for png in sorted(Path(d).glob("p*.png")):
            r = subprocess.run(["tesseract", str(png), "-", "--psm", "6"], capture_output=True, text=True, check=True)
            pages.append(r.stdout)
    return "\n".join(pages)


def parse_pdf(path, opts):
    with pdfplumber.open(path) as pdf:
        pages = pdf.pages
        if opts.get("start"):
            hits = [i for i, p in enumerate(pages) if re.search(opts["start"], p.extract_text() or "")]
            pages = pages[hits[-1]:] if hits else pages
        lines = [l for p in pages for l in page_text(p, opts)]
    text = render(lines, opts)
    plain = re.sub(r"<[^>]+>", "", text)
    if readable(plain) < 0.5:
        return clean(ocr(path), opts), "ocr"
    return text, "pdfplumber"


def parse_nv_word_html(path):
    """NV 1999 Word 97 HTML: colour carries the markup (tags are not well nested)."""
    raw = Path(path).read_bytes().decode("cp1252", errors="replace")
    raw = re.sub(r"(?is)<head.*?</head>", "", raw)
    out, color = [], None
    for tok in re.split(r"(<[^>]+>)", raw):
        if tok.startswith("<"):
            m = re.match(r'(?i)<font[^>]*color="?#?([0-9a-f]{6})', tok)
            if m:
                color = m.group(1).lower()
            elif re.match(r"(?i)</font", tok):
                color = None
            elif re.match(r"(?i)(</p|<br|</li|</tr)\b", tok):
                out.append(("\n", None))
            continue
        t = html.unescape(tok)
        if color == "008000":
            continue
        flag = "ins" if color == "0000ff" else "del" if color == "ff0000" else None
        out.append((re.sub(r"\s+", " ", t), flag))
    text = render([[(t, f) for t, f in out]], {})
    return text, "html"


def parse_mi_word_html(path):
    """MI Word HTML saved as .txt: <b> marks new language (and the margin line numbers), <s> deletions."""
    raw = Path(path).read_text(encoding="utf-8", errors="replace")
    raw = re.sub(r"(?is)<head.*?</head>", "", raw)
    out, bold, struck, line_start = [], 0, 0, True
    for tok in re.split(r"(<[^>]+>)", raw):
        if tok.startswith("<"):
            name = re.match(r"<(/?)([a-zA-Z0-9]+)", tok)
            if not name:
                continue
            closing, tag = name.group(1) == "/", name.group(2).lower()
            if tag == "b":
                bold = max(bold + (-1 if closing else 1), 0)
            elif tag in ("s", "strike"):
                struck = max(struck + (-1 if closing else 1), 0)
            elif tag in ("p", "br", "div"):
                if closing or tag == "br":
                    out.append(("\n", None))
                line_start = True
            continue
        t = re.sub(r"\s+", " ", html.unescape(tok))
        # each line opens with its margin number, bold, sometimes in the same run as the text
        if line_start and t.strip():
            t = re.sub(r"^\s*\d{1,3}(\s+|$)", " ", t)
            line_start = False
        if not t.strip():
            out.append((t, None))
            continue
        out.append((t, "del" if struck else "ins" if bold else None))
    text = render([[(t, f) for t, f in out]], STATES["mi"])
    return text, "html"


def main():
    force = "--force" in sys.argv
    args = [a for a in sys.argv[1:] if a != "--force"]
    st = args[0].lower()
    opts = STATES[st]
    # a uuids.csv with its own file_path column (e.g. GA, which has no file list here) is used as is
    keep = list(csv.DictReader(open(args[1]))) if len(args) > 1 else None
    if keep and "file_path" in keep[0]:
        files = keep
    else:
        files = list(csv.DictReader(open(f"text/state-scrapers/{st}_bill_text_files.csv")))
        if keep:
            files = [r for r in files if r["UUID"] in {k["UUID"] for k in keep}]
    for r in files:
        src = Path(r["file_path"])
        dest = src.with_name(src.stem + "_html.txt")
        # MN lists the .rtf; mn_parse.py saved its LibreOffice PDF beside it
        if src.suffix.lower() == ".rtf":
            src = src.with_suffix(".pdf")
        if (dest.exists() and not force) or not src.exists():
            continue
        try:
            if opts.get("word_html") == "mi":
                text, how = parse_mi_word_html(src)
            elif src.suffix.lower() == ".html":
                text, how = parse_nv_word_html(src)
            else:
                text, how = parse_pdf(src, opts)
        except Exception as e:  # keep going; the file is retried next run
            print(f"{r['UUID']}: failed {e}")
            continue
        write_atomic(dest, text)
        print(f"{r['UUID']}: {how} {len(text.split())} words")


if __name__ == "__main__":
    main()
