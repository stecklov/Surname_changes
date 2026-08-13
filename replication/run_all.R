## run_all.R
## Single entrypoint for the name-changes replication package.
##
## Run from the replication/ directory:
##
##   cd replication/
##   Rscript run_all.R
##
## Or source interactively after setwd("replication/").
##
## Expects the following user-supplied files under data/ (see README.md):
##   data/bunmd_v2.csv                      (CenSoc BUNMD v2)
##   data/oasdi_zip05_combined_new.csv      (SSA OASDI benefits by ZIP)
##
## Two IPUMS extracts are fetched on demand via the IPUMS API (requires
## IPUMS_API_KEY in the environment):
##
##   IPUMS International GB 1851 2% (uk1851c), by R/00_build_english_corpus.R --
##     the England-1851 reference corpus for the surname classifier.
##     Requires an approved IPUMS International project.
##   IPUMS USA 1930 5% (us1930b), by R/10b_age_at_immigration.R.
##
## If you already hold either extract, place its .xml + .dat.gz under data/
## and the corresponding API fetch is skipped.

## ------------------------------------------------------------
## Working-directory sanity check
## ------------------------------------------------------------
if (!file.exists("R/01_bunmd_data_prep.R") || !dir.exists("data")) {
    stop("run_all.R must be executed with the replication/ directory ",
         "as the working directory. Got: ", getwd())
}

## ------------------------------------------------------------
## Check that user-supplied inputs are in place
## ------------------------------------------------------------
required_raw <- c("data/bunmd_v2.csv",
                  "data/oasdi_zip05_combined_new.csv")
missing <- required_raw[!file.exists(required_raw)]
if (length(missing) > 0) {
    stop("Missing required input files:\n  ",
         paste(missing, collapse = "\n  "),
         "\nSee README.md for data-acquisition instructions.")
}

## ------------------------------------------------------------
## Helper: source a script with a visible header
## ------------------------------------------------------------
run <- function(script) {
    cat("\n", strrep("=", 72), "\n", sep = "")
    cat("== ", script, "\n", sep = "")
    cat(strrep("=", 72), "\n\n", sep = "")
    source(file.path("R", script), echo = FALSE)
}

## ============================================================
## Stage 0 — Reference corpus
## ============================================================
## Reads:  IPUMS International uk1851c extract (fetched if absent)
## Writes: data/english_reference.csv
run("00_build_english_corpus.R")

## ============================================================
## Stage A — BUNMD classification
## ============================================================
## Reads: data/bunmd_v2.csv, data/english_reference.csv
## Writes: data/bunmd_foreign.csv, data/many_countries_classified.csv,
##         data/ngram_profile_db.rds, data/eni_vectors.rds
run("01_bunmd_data_prep.R")
run("02_process_many_names.R")

## ============================================================
## Stage B — Main-text figures
## ============================================================
## Writes: figures/many_countries_bar.pdf
##         figures/usa_map_of_english_changing.pdf
run("03_figure.R")
run("usa_map_of_english_changing.R")

## ============================================================
## Stage C — SI tables & hand-coded-table console output
## ============================================================
## Writes: tables/tab_ross.tex
##         tables/tab_robustness_multiplier.tex
##         tables/tab_robustness_threshold.tex
## Console output supplies numbers for the hand-coded SI tables:
##         tab:bounds        (10_mother_lname.R)
##         tab:djn_by_origin (07b_djn_aggregate_changes_for_paper.R)
## Also writes data/age_at_immigration.csv and prints the 33.6% figure
## cited inline in Supplementary S2.1 Method 1 (10b_age_at_immigration.R).
run("10c_ross_ratio.R")
run("10_mother_lname.R")
run("10b_age_at_immigration.R")
run("07b_djn_aggregate_changes_for_paper.R")
run("17_robustness.R")
run("19_ngram_validation.R")

## ============================================================
## Stage D — BUNMD regression & Figure 3
## ============================================================
## Reads: data/bunmd_v2.csv, data/oasdi_zip05_combined_new.csv,
##        data/many_countries_classified.csv
## Writes: data/bunmd_regression_ready.csv
##         tables/tab_bunmd_regression.tex
##         data/bunmd_by_origin_summary.csv  (for hand-coded tab:bunmd_by_origin)
##         figures/fig_bunmd_regression_v2.pdf
run("14_prepare_bunmd_regression.R")
run("14b_bunmd_regressions.R")
run("14c_bunmd_by_origin.R")
run("14d_bunmd_regression_figure.R")

## ============================================================
## Stage E — BUNMD funnel / ZIP-missing robustness (reads bunmd_v2 directly)
## ============================================================
## Writes: tables/tab_bunmd_counts.tex
##         tables/tab_zip_missing_changers.tex
run("15_bunmd_funnel_counts.R")
run("15c_zip_missing_changers.R")

cat("\n", strrep("=", 72), "\n", sep = "")
cat("== run_all.R finished. Generated figures and tables are under\n")
cat("== figures/ and tables/. Rebuild the PDFs from text/ with pdflatex.\n")
cat(strrep("=", 72), "\n", sep = "")
