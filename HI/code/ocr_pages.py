##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Read House Journal pages that have no text layer (run on the cluster)
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Usage: python3 ocr_pages.py <folder> <cores>. Reads <folder>/pdf/*.pdf and writes <folder>/ocr/<volume>/p0001.txt
# (left column, then right) for every page without text. Finished pages are skipped, so the job can be resubmitted.

import glob, os, re, subprocess, sys
from concurrent.futures import ThreadPoolExecutor

ROOT, CORES = sys.argv[1], int(sys.argv[2])
ENV = {**os.environ, "OMP_THREAD_LIMIT": "1"}
SCALE = 250 / 72


def run(*command, data=None):
    return subprocess.run(command, input=data, capture_output=True, check=True, env=ENV).stdout


def read_page(job):
    pdf, page, width, height, out = job
    text = b""
    for x in (0, width // 2):
        image = run("pdftoppm", "-r", "250", "-gray", "-f", str(page), "-l", str(page), "-x", str(int(x * SCALE)), "-y", "0",
                    "-W", str(int(width / 2 * SCALE)), "-H", str(int(height * SCALE)), pdf)
        text += run("tesseract", "-", "-", "--psm", "4", data=image) + b"\n"
    with open(out + ".tmp", "wb") as f:
        f.write(text)
    os.replace(out + ".tmp", out)


jobs = []
for pdf in sorted(glob.glob(f"{ROOT}/pdf/*.pdf")):
    folder = f"{ROOT}/ocr/{os.path.basename(pdf)[:-4]}"
    os.makedirs(folder, exist_ok=True)
    info = run("pdfinfo", pdf).decode("utf-8", "replace")
    width, height = (int(float(x)) for x in re.search(r"Page size:\s+([\d.]+) x ([\d.]+)", info).groups())
    pages = run("pdftotext", pdf, "-").decode("utf-8", "replace").split("\f")
    for i in range(1, int(re.search(r"Pages:\s+(\d+)", info)[1]) + 1):
        out = f"{folder}/p{i:04d}.txt"
        if len(pages[i - 1].strip()) < 50 and not os.path.exists(out):
            jobs.append((pdf, i, width, height, out))
print(len(jobs), "pages to read", flush=True)
with ThreadPoolExecutor(CORES) as pool:
    list(pool.map(read_page, jobs))
print("done", flush=True)
