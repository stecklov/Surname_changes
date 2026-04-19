## build_oasdi.R
## One-off data-acquisition script: reconstruct data/oasdi_zip05_combined_new.csv
## from the SSA public release "OASDI Beneficiaries by State and ZIP Code".
##
## Source: https://www.ssa.gov/policy/docs/statcomps/oasdi_zip/2005/
## (Per-state HTML tables.  Any nearby year works — pass YEAR below.)
##
## Note: www.ssa.gov is fronted by Akamai and rejects scripted requests
## (HTTP 403) even with browser-like headers.  We fetch from the
## Wayback Machine (web.archive.org) instead, which has archived copies
## of the full 2005 release and is scriptable.
##
## This script is NOT called by run_all.R.  Run it once to populate
## data/oasdi_zip05_combined_new.csv, then the regression pipeline can
## use it.  Downstream only reads columns `zip` and `zip_ben`, where
##   zip_ben = retired_benefits / retired_number
## i.e. the average monthly retirement benefit (in thousands of USD)
## among retired-worker beneficiaries in that ZIP.
##
## Usage:
##   cd replication/
##   Rscript R/build_oasdi.R
##
## If the SSA site rate-limits or 403s, increase SLEEP or run via a
## browser once manually and drop the per-state HTML files into
## data/oasdi_raw_2005/ before re-running.

library(data.table)
library(rvest)
library(xml2)

YEAR       <- 2005
SSA_BASE   <- sprintf("https://www.ssa.gov/policy/docs/statcomps/oasdi_zip/%d", YEAR)
WAYBACK    <- "https://web.archive.org/web/2020"  # any recent snapshot year works
RAW_DIR    <- sprintf("data/oasdi_raw_%d", YEAR)
OUT_FILE   <- "data/oasdi_zip05_combined_new.csv"
SLEEP      <- 2.0  # seconds between Wayback requests — be polite

dir.create(RAW_DIR, showWarnings = FALSE, recursive = TRUE)

STATES <- c(
    al="Alabama", ak="Alaska", az="Arizona", ar="Arkansas", ca="California",
    co="Colorado", ct="Connecticut", de="Delaware", dc="District of Columbia",
    fl="Florida", ga="Georgia", hi="Hawaii", id="Idaho", il="Illinois",
    `in`="Indiana", ia="Iowa", ks="Kansas", ky="Kentucky", la="Louisiana",
    me="Maine", md="Maryland", ma="Massachusetts", mi="Michigan",
    mn="Minnesota", ms="Mississippi", mo="Missouri", mt="Montana",
    ne="Nebraska", nv="Nevada", nh="New Hampshire", nj="New Jersey",
    nm="New Mexico", ny="New York", nc="North Carolina", nd="North Dakota",
    oh="Ohio", ok="Oklahoma", or="Oregon", pa="Pennsylvania",
    ri="Rhode Island", sc="South Carolina", sd="South Dakota",
    tn="Tennessee", tx="Texas", ut="Utah", vt="Vermont", va="Virginia",
    wa="Washington", wv="West Virginia", wi="Wisconsin", wy="Wyoming",
    ## U.S. territories — SSA releases list them separately.
    as="American Samoa", gu="Guam", mp="Northern Mariana Islands",
    pr="Puerto Rico", vi="Virgin Islands"
)

## ---- Step 1: download per-state HTML pages (idempotent) ----
fetch_state <- function(abbr) {
    dest <- file.path(RAW_DIR, sprintf("%s.html", abbr))
    if (file.exists(dest) && file.info(dest)$size > 1000) return(dest)

    ssa_url <- sprintf("%s/%s.html", SSA_BASE, abbr)
    url     <- sprintf("%s/%s", WAYBACK, ssa_url)
    for (attempt in 1:5) {
        cat(sprintf("  fetching %s via Wayback (attempt %d)\n", abbr, attempt))
        res <- tryCatch(
            download.file(url, dest, quiet = TRUE, mode = "wb"),
            error = function(e) { cat("    ERROR:", conditionMessage(e), "\n"); NA }
        )
        ok <- !is.na(res) && file.exists(dest) && file.info(dest)$size > 10000
        if (ok) { Sys.sleep(SLEEP); return(dest) }
        if (file.exists(dest)) file.remove(dest)
        ## Wayback rate-limits aggressively; exponential backoff.
        Sys.sleep(SLEEP * 2^attempt)
    }
    stop("Wayback fetch failed for ", abbr, " after 5 tries. ",
         "Open ", ssa_url, " in a browser, save the HTML to ", dest,
         ", and rerun.")
}

cat("Step 1: downloading per-state HTML pages...\n")
for (abbr in names(STATES)) fetch_state(abbr)

## ---- Step 2: parse each state's table ----
## The SSA page has a single table per state with 11 columns:
##   (1) "Field office and ZIP Code"  — combined stub column
##   (2-7) Number of beneficiaries:
##         Total, Retired workers, Disabled workers,
##         Widow(er)s, Spouses, Children
##   (8-10) Benefits: Total, Retired workers, Widow(er)s
##   (11)  Benefits to aged 65+
## Row types:
##   - "All areas" / "Total, <State>" — state totals (skip)
##   - A field-office label (non-numeric) — subtotal (skip)
##   - A 5-digit ZIP — the record we keep
## Dollar values are in thousands of USD.
parse_state <- function(abbr) {
    page <- read_html(file.path(RAW_DIR, sprintf("%s.html", abbr)))
    tbl  <- html_table(page, fill = TRUE)[[1]]
    tbl  <- as.data.table(tbl)
    setnames(tbl, 1:11, c("stub",
                          "total_number", "retired_number", "disabled_number",
                          "widow_number", "spouse_number", "children_number",
                          "total_benefits", "retired_benefits",
                          "widow_benefits", "age65_benefits"))
    tbl[, state := STATES[[abbr]]]
    tbl
}

cat("\nStep 2: parsing HTML tables...\n")
raw <- rbindlist(lapply(names(STATES), parse_state),
                 fill = TRUE, use.names = TRUE)
cat(sprintf("  parsed %d raw rows across %d states\n",
            nrow(raw), length(STATES)))

num_cols <- c("total_number", "retired_number", "disabled_number",
              "widow_number", "spouse_number", "children_number",
              "total_benefits", "retired_benefits",
              "widow_benefits", "age65_benefits")
for (col in num_cols)
    set(raw, j = col,
        value = suppressWarnings(as.integer(gsub("[,\\s]", "", raw[[col]]))))

raw[, stub := trimws(as.character(stub))]
raw[, is_zip := grepl("^[0-9]{5}$", stub)]

## ---- Step 4: compute zip_ben and write final CSV ----
## zip_ben = retired_benefits / retired_number  (avg monthly retired-worker
## benefit in $000s).  This matches the column used downstream in
## 14_prepare_bunmd_regression.R.
final <- raw[is_zip == TRUE, .(
    .id = state, place = "", zip = stub, place_of_total = "",
    total_number, retired_number, disabled_number,
    widow_number, spouse_number, children_number,
    total_benefits, retired_benefits, widow_benefits, age65_benefits,
    zip_ben = retired_benefits / retired_number
)]

cat(sprintf("  retained %d ZIP-level rows across %d states\n",
            nrow(final), final[, uniqueN(.id)]))

fwrite(final, OUT_FILE)
cat(sprintf("\nWrote %s (%d rows)\n", OUT_FILE, nrow(final)))
cat("Downstream (14_prepare_bunmd_regression.R) reads columns: zip, zip_ben.\n")
