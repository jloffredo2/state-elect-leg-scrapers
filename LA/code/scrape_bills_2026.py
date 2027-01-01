##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape LA special-session bills that LA/output holds as the regular-session bill of the same number
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Same sources and rules as scrape_bills.py, pointed at the special session; reads and writes LA/output_2026.
# Usage (from the repo root): python3 LA/code/scrape_bills_2026.py

import scrape_bills as base

# uuid: (session code, session name). Session, number, author (SLES) and subject were confirmed by hand on legis.la.gov
SPECIAL = {"LA2002H83": ("021ES", "2002 First Extraordinary Session")}
regular_fetch, regular_write = base.fetch, base.write_json


def fetch_special(url, name):
    code = "021ES"
    url = url.replace("SessionInfo.aspx?sid=02RS", f"SessionInfo_{code}.aspx").replace("s=02RS", f"s={code}")
    url = url.replace("senate.la.gov/2002/1ES/Journals", "senate.la.gov/sessioninfo/Journals/20021ES")
    folder, file = name.split("/")
    return regular_fetch(url, f"{folder}/{code}_{file}")


def write_special(folder, name, record):
    code, session = SPECIAL[record["uuid"]]
    record["session"] = session
    if "state_url" in record:
        record["state_url"] = record["state_url"].replace("s=02RS", f"s={code}")
    regular_write(folder, name, record)


base.OUT = base.Path("LA/output_2026")
base.fetch, base.write_json = fetch_special, write_special
base.words = lambda text: {"confirmed"}  # our text is the other bill, so it cannot be compared
base.main()
