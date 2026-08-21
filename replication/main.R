## main.R
## PURPOSE: run the whole pipeline in order, logging each script.
## USAGE:   cd replication && Rscript main.R
## OUT:     logs/<script>.log per script, logs/session_info.log
##
## Scripts are independent given their inputs, so any one can be re-run on its
## own. 00 must have been run once to populate data/raw/.
##
## Set SKIP_SI to TRUE to produce only the main-paper exhibits.

SKIP_SI <- FALSE

stopifnot(file.exists("code/functions.R"))   # must run from replication/

dir.create("logs", showWarnings = FALSE)
dir.create("data/derived", recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables",  recursive = TRUE, showWarnings = FALSE)

SCRIPTS <- c("00_obtain_data.R",
             "01_prepare_data.R",
             "02_classify_names.R",
             "03_main_analysis.R",
             "04_si_sample_selection.R",
             "05_si_classifier_validation.R",
             "06_si_unobserved_change.R",
             "07_si_regression_detail.R")
if (SKIP_SI) SCRIPTS <- SCRIPTS[1:4]

## Each script runs in a separate R process, so one script cannot leave objects
## behind that another silently depends on.
run_script <- function(script) {
    log <- file.path("logs", sub("\\.R$", ".log", script))
    cat(sprintf("%-32s ", script))
    started <- Sys.time()
    status <- system2("Rscript", file.path("code", script),
                      stdout = log, stderr = log)
    elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    if (status != 0) {
        cat(sprintf("FAILED after %.0fs\n", elapsed))
        stop("see ", log)
    }
    cat(sprintf("ok %5.0fs  -> %s\n", elapsed, log))
}

cat("\n")
for (script in SCRIPTS) run_script(script)

writeLines(capture.output(sessionInfo()), "logs/session_info.log")
cat("\nDone. Figures in output/figures/, tables in output/tables/.\n")
