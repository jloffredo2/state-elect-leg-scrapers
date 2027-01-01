##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Build OR bill records left out of OR/output because the stored text was another bill
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Same source and rules as scrape_bills.py (OData API, 2007-2010 only); reads and writes OR/output_2026.
# Usage (from the repo root): python3 OR/code/scrape_bills_2026.py

import scrape_bills

scrape_bills.OUT = "OR/output_2026"
scrape_bills.committee_names = scrape_bills.load_committees()
scrape_bills.main()
