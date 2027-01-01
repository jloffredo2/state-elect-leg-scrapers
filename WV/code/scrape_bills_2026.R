##################################################
## Project: State Election Legislation Scrapers
## Script purpose: Scrape WV special-session bills left out of WV/output
## Date: December 2026
## Author: Joe Loffredo
##################################################

# Same sources and rules as scrape_bills.R, run with the settings below; reads and writes WV/output_2026.
# Usage (from the repo root): Rscript --no-init-file WV/code/scrape_bills_2026.R

rm(list = ls())
gc()

settings <- list(
  OUTPUT_PATH = "WV/output_2026",
  # Bills of a special session: the regular-session page of the same number is another bill
  SPECIAL = c(WV2005S4003 = "4X", WV2010H201 = "2X", WV2010S2001 = "2X", WV2010S2011 = "2X")
)

# Nothing carries over from a special session, so an action printed twice on one day is kept twice
distinct <- function(.data, ...) if (...length() == 0) .data else dplyr::distinct(.data, ...)

for (step in as.list(parse("WV/code/scrape_bills.R"))) {
  target <- if (is.call(step) && identical(step[[1]], as.name("<-"))) deparse(step[[2]])[1] else ""
  if (target %in% names(settings)) {
    assign(target, settings[[target]])
  } else if (!identical(step, quote(rm(list = ls())))) {
    eval(step)
  }
}
