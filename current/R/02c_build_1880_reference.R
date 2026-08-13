## 02c_build_1880_reference.R
## PNAS revision (Reviewer 1, comment 3): build an alternative reference
## surname distribution from the US-native-born 1880 census, to replace the
## 1851 English census reference used in the main classifier.
##
## Mirrors the 1851 reference design (one record per household ~ "household
## head"), restricted to white US-born persons, then trimmed to the exact
## size of the england_1851 reference (82,095) so the two are swappable.
##
## Input:  data/usa_00225.xml + .dat.gz  (IPUMS USA 1880 1% sample)
##         data/english_reference.csv            (existing reference; england_1851 rows replaced)
## Output: data/english_reference_1880.csv    (same schema; england_1851 rows = 1880 US-born)

library(data.table)
library(ipumsr)

set.seed(20260619)  # reproducible trim

## ---- same name cleaning as R/02_process_many_names.R ----
clean_last_names <- function(w) {
    w[w == "" | w == "UNK" | w == "UNKNOWN"] <- NA
    w <- gsub(" (JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("(JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("[-'/*%]", "", w)
    w <- gsub("\\?+", "", w)
    w <- gsub(" ", "", w)
    w[!is.na(w) & nchar(w) < 3] <- NA
    w
}

## ---- load 1880 1% ----
cat("Reading 1880 1% extract...\n")
ddi <- read_ipums_ddi("data/usa_00225.xml")
d   <- as.data.table(read_ipums_micro(ddi, verbose = FALSE))
cat(sprintf("  total rows: %d\n", nrow(d)))

## ---- white, US-born ----
## BPL < 150 = born in a US state/territory; RACE == 1 = white.
d <- d[RACE == 1 & as.integer(BPL) < 150 & !is.na(NAMELAST) & NAMELAST != ""]
cat(sprintf("  white US-born with a surname: %d\n", nrow(d)))

## ---- one record per household (oldest person ~ head proxy) ----
## Mirrors the 1851 "household heads" reference. No RELATE in this extract,
## so use the oldest white US-born person in each household.
d <- d[order(SERIAL, -AGE)][, .SD[1], by = SERIAL]
cat(sprintf("  one-per-household: %d\n", nrow(d)))

## ---- clean names, drop invalid ----
d[, lname := clean_last_names(NAMELAST)]
d <- d[!is.na(lname) & nchar(lname) > 2]
cat(sprintf("  after name cleaning: %d\n", nrow(d)))

## ---- trim to exact 1851 reference size ----
TARGET <- 82095L
if (nrow(d) < TARGET) stop(sprintf("Only %d names available, need %d", nrow(d), TARGET))
ref_1880 <- d[sample(.N, TARGET)]
cat(sprintf("  trimmed to: %d (matches england_1851)\n", nrow(ref_1880)))

## ---- assemble the parallel reference file ----
## Keep every non-english_1851 origin from the original file unchanged; replace
## the england_1851 rows with the 1880 US-born surnames, keeping the SAME tag so
## all downstream classifier code (which keys on "england_1851") works unchanged.
at <- fread("data/english_reference.csv")
at_other <- at[origin != "england_1851"]
new_eng  <- data.table(origin = "england_1851", lname = ref_1880$lname)
out <- rbind(at_other, new_eng)

fwrite(out, "data/english_reference_1880.csv")
cat(sprintf("\nWrote data/english_reference_1880.csv: %d rows (%d tagged england_1851 = 1880 US-born)\n",
            nrow(out), nrow(new_eng)))

## quick sanity: most common 1880 reference surnames
cat("\nTop 15 surnames in 1880 reference:\n")
print(ref_1880[, .N, by = lname][order(-N)][1:15])
