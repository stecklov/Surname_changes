## main.R -- run the whole pipeline.
##
##   cd replication
##   Rscript main.R
##
## Four stages, in dependency order. Each writes its outputs to
## data/derived/, output/figures/ and output/tables/; nothing writes to
## data/raw/, so the package can be rebuilt from scratch by deleting
## data/derived/ and output/ and running this again.
##
## Expects data/raw/bunmd_v2.csv and data/raw/oasdi_zip05_combined_new.csv,
## plus IPUMS_API_KEY in the environment if the two IPUMS extracts are not
## already under data/raw/. See README.md.
##
## About 3 minutes end to end, dominated by the single pass over the 7 GB
## BUNMD in stage 1. To re-run one stage, source it directly -- they
## communicate only through files.

for (f in c("code/01_build.R",       # raw inputs  -> analysis samples
            "code/02_classify.R",    # samples     -> surname classification
            "code/03_analysis.R",    # Figures 1-3, Tables S10-S11
            "code/04_robustness.R")) # SI robustness and selection checks
{
    cat("\n", strrep("=", 72), "\n== ", f, "\n", strrep("=", 72), "\n\n", sep = "")
    source(f, echo = FALSE)
}

cat("\nDone. Figures and tables are under output/.\n")
