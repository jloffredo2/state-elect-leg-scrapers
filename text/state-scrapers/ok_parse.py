"""Convert OK bill PDFs (ok_download.R) to text with amendment markup, then write the side manifest.

OK PDFs have a text layer, so no transcription API is needed. Insertions are underlined and deletions
struck through; both are drawn as thin filled rectangles, so each character is tagged by the rule
that crosses it: below the baseline = underline, above it = strikethrough.
Run from the repo root with the repo .venv (PyMuPDF).
"""

import os
import re
import sys

import fitz
import pandas as pd

TEXT_DIR = "/Users/josephloffredo/MIT Dropbox/Joseph Loffredo/election_bill_text"
FILES_CSV = "text/state-scrapers/ok_bill_text_files.csv"
MANIFEST = f"{TEXT_DIR}/bill_text_master_file_unr_ok.csv"

INS_OPEN, INS_CLOSE = '<u class="amendmentInsertedText">', "</u>"
DEL_OPEN, DEL_CLOSE = '<strike class="amendmentDeletedText">', "</strike>"


def rules(page):
    out = []
    for d in page.get_drawings():
        for item in d["items"]:
            if item[0] == "re":
                r = item[1]
            elif item[0] == "l":
                r = fitz.Rect(item[1], item[2]).normalize()
            else:
                continue
            if r.height <= 1.5 and r.width >= 2:
                out.append(r)
    return out


def char_mark(bbox, baseline, size, page_rules):
    cx = (bbox[0] + bbox[2]) / 2
    for r in page_rules:
        if r.x0 - 0.5 <= cx <= r.x1 + 0.5:
            dy = (r.y0 + r.y1) / 2 - baseline
            if 0 <= dy <= 0.4 * size:
                return "u"
            if -0.6 * size <= dy < -0.1 * size:
                return "s"
    return ""


def page_text(page):
    page_rules = rules(page)
    # Collect characters per visual line (same baseline), left to right
    lines = {}
    spans = [s for b in page.get_text("rawdict")["blocks"] for l in b.get("lines", []) for s in l["spans"]]
    span_text = ["".join(ch["c"] for ch in s["chars"]).strip() for s in spans]
    # Margin line numbers: 1-2 digit spans left of where the body text starts
    body_x0 = min((s["bbox"][0] for s, t in zip(spans, span_text) if len(t) > 20), default=0)
    for span, text in zip(spans, span_text):
        if re.fullmatch(r"\d{1,2}", text) and span["bbox"][2] < body_x0 - 3:
            continue
        base = round(span["origin"][1])
        for ch in span["chars"]:
            mark = char_mark(ch["bbox"], span["origin"][1], span["size"], page_rules)
            lines.setdefault(base, []).append((ch["bbox"][0], ch["bbox"][2], ch["c"], mark))
    out = []
    for base in sorted(lines):
        chars = sorted(lines[base])
        pieces, prev_x1 = [], None
        for x0, x1, c, mark in chars:
            if prev_x1 is not None and x0 - prev_x1 > 2 and c != " ":
                pieces.append((" ", pieces[-1][1] if pieces else ""))
            pieces.append((c, mark))
            prev_x1 = x1
        text, state = "", ""
        for c, mark in pieces:
            # Spaces keep the surrounding mark so runs are not split by word gaps
            if c == " " and state:
                mark = state
            if mark != state:
                text += {"u": INS_CLOSE, "s": DEL_CLOSE}.get(state, "")
                text += {"u": INS_OPEN, "s": DEL_OPEN}.get(mark, "")
                state = mark
            text += c
        text += {"u": INS_CLOSE, "s": DEL_CLOSE}.get(state, "")
        text = re.sub(r"[ \t]+", " ", text).strip()
        if text:
            out.append(text)
    return "\n".join(out)


def tidy(text):
    # Join a marked run that only breaks at a line end, and move edge spaces outside tags
    for close, opn in ((INS_CLOSE, INS_OPEN), (DEL_CLOSE, DEL_OPEN)):
        text = re.sub(re.escape(close) + r"(\s*)" + re.escape(opn), r"\1", text)
        text = re.sub(re.escape(opn) + r"(\s+)", r"\1" + opn, text)
        text = re.sub(r"(\s+)" + re.escape(close), close + r"\1", text)
        text = text.replace(opn + close, "")
    # Version stamps ("AS INTRODUCED") are underlined headings, not inserted law
    stamp = r"(AS [A-Z ]+|[A-Z ]*ENGROSSED[A-Z ]*|[A-Z ]*ENROLLED[A-Z ]*)"
    text = re.sub(r"(?m)^" + re.escape(INS_OPEN) + stamp + re.escape(INS_CLOSE) + r"[ \t]*$", r"\1", text)
    return text


def convert(pdf_path):
    with fitz.open(pdf_path) as doc:
        text = tidy("\n\n".join(page_text(p) for p in doc))
    txt_path = re.sub(r"\.pdf$", "_html.txt", pdf_path, flags=re.I)
    tmp = txt_path + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        f.write(text)
    os.replace(tmp, txt_path)
    return txt_path


def main():
    if len(sys.argv) > 1:
        for p in sys.argv[1:]:
            print(convert(p))
        return
    files = pd.read_csv(FILES_CSV)
    files = files[files["file_path"].notna() & files["file_path"].map(lambda p: isinstance(p, str) and os.path.exists(p))]
    rows = []
    for r in files.itertuples():
        txt_path = re.sub(r"\.pdf$", "_html.txt", r.file_path, flags=re.I)
        if not os.path.exists(txt_path):
            convert(r.file_path)
        rows.append({"UUID": r.UUID, "file_path": txt_path, "version_number": 1, "STATE": "OK",
                     "YEAR": int(r.UUID[2:6]), "markup_note": ""})
    tmp = MANIFEST + ".tmp"
    pd.DataFrame(rows).to_csv(tmp, index=False)
    os.replace(tmp, MANIFEST)
    print(f"{len(rows)} bills -> {MANIFEST}")


if __name__ == "__main__":
    main()
