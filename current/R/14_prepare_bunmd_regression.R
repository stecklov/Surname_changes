## 14_prepare_bunmd_regression.R
## Build a BUNMD regression-ready file that parallels the 1930 census
## regressions (script 13).
##
## Pipeline:
##   (1) Load raw BUNMD, apply basic filters to men 1936-1970 → denominator
##       sample (used to compute zip3 shares). NO race-based drops here.
##   (2) Compute zip3-level shares: own-origin (per person),
##       foreign-born share, Black share. Percentile ranks as well.
##   (3) Filter to 1st-gen immigrants from 11 selected origins
##       (drop Ireland; apply race-based drops from script 1).
##   (4) Merge change_type from many_countries_classified.csv on ssn.
##       Build english_changer outcome. Drop pre_changer.
##   (5) Merge zip_ben (OASDI retirement benefits by zip5, 2005).
##   (6) Add cohort bin, census division FE. Save.
##
## Input:
##   BUNMD v2 (see R/config.R)
##   data/many_countries_classified.csv  (needs ssn — rerun 1 + 2 first)
##   OASDI by ZIP (see R/config.R)
## Output:
##   data/bunmd_regression_ready.csv

library(data.table)

## Input locations (BUNMD_CSV, OASDI_CSV) -- see R/config.R
source("R/config.R")

OUTFILE <- "data/bunmd_regression_ready.csv"

## ============================================================
## (1) Load raw BUNMD + basic cleaning → denominator
## ============================================================

myvars <- c("ssn",
            "zip_residence", "lname", "fname", "byear",
            "socstate", "socstate_string",
            "sex", "bpl", "bpl_string",
            "father_lname", "father_fname", "mother_lname",
            "race_first",
            "age_first_application", "death_age", "ccweight")

cat("Loading BUNMD v2...\n")
bunmd <- fread(BUNMD_CSV, select = myvars)
cat(sprintf("Raw rows: %d\n", nrow(bunmd)))

## Men only, 1936-1970 first application, required fields non-missing
bunmd <- bunmd[sex == 1]
bunmd[, year_first_application := byear + age_first_application]
bunmd <- bunmd[year_first_application %in% 1936:1970]
bunmd <- bunmd[!is.na(bpl) & !is.na(race_first) &
               !is.na(socstate) & !is.na(age_first_application) &
               !is.na(zip_residence) & zip_residence != "" &
               nchar(lname) > 1 & nchar(father_lname) > 1 &
               nchar(mother_lname) > 1]
cat(sprintf("After basic cleaning (men, 1936-70, non-missing): %d\n", nrow(bunmd)))

## zip3 / zip5 (numeric)
bunmd[, zip5 := suppressWarnings(as.numeric(substr(zip_residence, 1, 5)))]
bunmd[, zip3 := suppressWarnings(as.numeric(substr(zip_residence, 1, 3)))]
bunmd <- bunmd[!is.na(zip3)]
cat(sprintf("After valid zip3: %d\n", nrow(bunmd)))

## ============================================================
## Origin (11 selected; Ireland dropped; mirrors script 1)
## ============================================================

bunmd[bpl_string == "Iran",                 origin := "Iran"]
bunmd[bpl_string == "Egypt/United Arab Rep.", origin := "Egypt"]
bunmd[bpl_string == "Italy",                origin := "Italy"]
bunmd[bpl_string == "Greece",               origin := "Greece"]
bunmd[grepl("Germany", bpl_string),          origin := "Germany"]
bunmd[bpl_string == "Poland",               origin := "Poland"]
bunmd[bpl_string == "Austria-Hungary",       origin := "Hungary"]
bunmd[bpl_string == "Austria",              origin := "Austria"]
bunmd[grepl("Russia", bpl_string),           origin := "Russia"]
bunmd[bpl_string == "Japan",                origin := "Japan"]
bunmd[bpl_string == "China",                origin := "China"]

## Matches Figure 1 (excludes Ireland and Netherlands)
selected_origins <- c("Italy", "Greece", "Germany", "Poland", "Hungary",
                       "Austria", "Russia", "Japan", "China",
                       "Egypt", "Iran")

## ============================================================
## (2) Zip3-level shares on the full denominator
## ============================================================

cat("\nComputing zip3 shares on denominator (N=", nrow(bunmd), ")\n", sep = "")

zip3_N <- bunmd[, .(n_zip3 = .N), by = zip3]

## own-origin count per (zip3, origin) — wide to merge per person
own_counts <- bunmd[!is.na(origin),
                    .(n_own = .N), by = .(zip3, origin)]

## foreign-born share (bpl >= 15000 per IPUMS BPLD coding in BUNMD)
n_foreign <- bunmd[bpl >= 15000, .(n_foreign = .N), by = zip3]

## Black share (race_first == 2)
n_black <- bunmd[race_first == 2, .(n_black = .N), by = zip3]

zip3_shares <- merge(zip3_N, n_foreign, by = "zip3", all.x = TRUE)
zip3_shares <- merge(zip3_shares, n_black, by = "zip3", all.x = TRUE)
zip3_shares[is.na(n_foreign), n_foreign := 0L]
zip3_shares[is.na(n_black),   n_black   := 0L]
zip3_shares[, foreign_share := n_foreign / n_zip3]
zip3_shares[, black_share   := n_black   / n_zip3]

## ============================================================
## (3) Regression sample: 11 origins + race drops
## ============================================================

reg <- bunmd[origin %in% selected_origins]
cat(sprintf("\n1st-gen from 11 origins (pre race drops): %d\n", nrow(reg)))

## Drop Blacks from all origins; drop Whites from Japan/China
## (race_first coding: 1=white, 2=black, 3=asian, others rare)
reg <- reg[race_first != 2]
reg <- reg[!(origin %in% c("Japan", "China") & race_first == 1)]
cat(sprintf("After race drops: %d\n", nrow(reg)))

## ============================================================
## (4) Merge change_type on ssn from many_countries_classified.csv
## ============================================================

cat("\nLoading classification from many_countries_classified.csv...\n")
cls <- fread("data/many_countries_classified.csv",
             select = c("ssn", "change_type", "origin_tilde"))

if (!"ssn" %in% names(cls)) {
    stop("many_countries_classified.csv has no ssn column. ",
         "Rerun scripts 1 and 2 after adding ssn to myvars in 01_bunmd_data_prep.R.")
}

## Dedupe any ssn repeats (shouldn't happen but be safe)
cls <- unique(cls, by = "ssn")

reg <- merge(reg, cls, by = "ssn", all.x = TRUE)
n_unmatched <- sum(is.na(reg$change_type))
cat(sprintf("Unmatched to classification: %d (%.1f%%)\n",
            n_unmatched, 100 * n_unmatched / nrow(reg)))
reg <- reg[!is.na(change_type)]

## Drop pre_changer (ambiguous: father-son names match but English-looking)
reg <- reg[change_type != "pre_changer"]
cat(sprintf("After dropping pre_changer: %d\n", nrow(reg)))

## Outcome
reg[, english_changer := as.integer(change_type == "english_changer")]

cat("\n=== English-changer rate by origin ===\n")
print(reg[, .(N = .N,
               pct_english = round(100 * mean(english_changer), 1)),
          by = origin][order(pct_english)])

## ============================================================
## (5) Merge zip3 shares onto each person
## ============================================================

## own_share: the share of the person's own origin in their zip3
reg <- merge(reg, own_counts, by = c("zip3", "origin"), all.x = TRUE)
reg <- merge(reg, zip3_shares[, .(zip3, n_zip3, foreign_share, black_share)],
             by = "zip3", all.x = TRUE)
reg[is.na(n_own), n_own := 0L]
reg[, own_share := n_own / n_zip3]

## Percentile ranks
## own_share: within-origin (so Italian's own_share is ranked against
##   other Italians, matching the 1930 spec)
reg[, own_share_pctl := rank(own_share, ties.method = "average") / .N,
    by = origin]
## foreign / black shares: pooled percentiles
reg[, foreign_share_pctl := rank(foreign_share, ties.method = "average") / .N]
reg[, black_share_pctl   := rank(black_share,   ties.method = "average") / .N]

## ============================================================
## (6) Merge zip_ben (OASDI 2005 retirement benefits by zip5)
## ============================================================

cat("\nLoading zip_ben...\n")
oasdi <- fread(OASDI_CSV,
               select = c("zip", "zip_ben"))
oasdi <- oasdi[!is.na(zip)]
setnames(oasdi, "zip", "zip5")

## Guard: zip_ben is a per-retiree average, so any ZIP with zero retired
## beneficiaries divides by zero. Those must arrive as NA, which drops them
## from the percentile rank below. Some assemblies of the SSA file instead
## carry Inf, and because is.na(Inf) is FALSE those ZIPs are silently kept
## and rank as the HIGHEST benefit in the country -- inflating .N and
## shifting every percentile. That is a two-observation difference in the
## estimation sample and it is invisible in the output, so fail loudly.
bad_ben <- oasdi[!is.na(zip_ben) & !is.finite(zip_ben)]
if (nrow(bad_ben) > 0) {
    stop(sprintf(paste0("%d ZIP(s) in %s have a non-finite zip_ben ",
                        "(e.g. %s). These are divide-by-zero results for ZIPs ",
                        "with no retired beneficiaries and must be NA, not Inf. ",
                        "Rebuild the OASDI file so empty denominators yield NA."),
                 nrow(bad_ben), OASDI_CSV,
                 paste(utils::head(bad_ben$zip5, 5), collapse = ", ")))
}

reg <- merge(reg, oasdi, by = "zip5", all.x = TRUE)
cat(sprintf("Unmatched zip_ben: %d (%.1f%%)\n",
            sum(is.na(reg$zip_ben)),
            100 * mean(is.na(reg$zip_ben))))
reg[zip_ben > 0, log_zip_ben := log(zip_ben)]

## Pooled percentile rank on zip_ben — puts zip_ben on the same 0-1
## scale as own_share_pctl for direct comparability.
reg[!is.na(zip_ben),
    zip_ben_pctl := rank(zip_ben, ties.method = "average") / .N]

## ============================================================
## Cohort bin + census division (9 divisions, mirrors map)
## ============================================================

reg[, app_bin5 := cut(year_first_application,
                       breaks = seq(1935, 1970, by = 5),
                       labels = c("1936-40", "1941-45", "1946-50",
                                  "1951-55", "1956-60", "1961-65", "1966-70"),
                       right = TRUE, include.lowest = TRUE)]

division_lookup <- data.table(
    state = c(
        "Connecticut", "Maine", "Massachusetts", "New Hampshire",
        "Rhode Island", "Vermont",
        "New Jersey", "New York", "Pennsylvania",
        "Illinois", "Indiana", "Michigan", "Ohio", "Wisconsin",
        "Iowa", "Kansas", "Minnesota", "Missouri", "Nebraska",
        "North Dakota", "South Dakota",
        "Delaware", "District of Columbia", "Florida", "Georgia",
        "Maryland", "North Carolina", "South Carolina", "Virginia",
        "West Virginia",
        "Alabama", "Kentucky", "Mississippi", "Tennessee",
        "Arkansas", "Louisiana", "Oklahoma", "Texas",
        "Arizona", "Colorado", "Idaho", "Montana", "Nevada",
        "New Mexico", "Utah", "Wyoming",
        "Alaska", "California", "Hawaii", "Oregon", "Washington"),
    census_division = c(
        rep("New England", 6), rep("Mid-Atlantic", 3),
        rep("East North Central", 5), rep("West North Central", 7),
        rep("South Atlantic", 9), rep("East South Central", 4),
        rep("West South Central", 4), rep("Mountain", 8),
        rep("Pacific", 5)))

reg <- merge(reg, division_lookup,
             by.x = "socstate_string", by.y = "state", all.x = TRUE)

cat("\n=== Census division coverage ===\n")
print(reg[, .N, by = census_division][order(-N)])

## ============================================================
## Father-name length + Scrabble score (proxies for transaction cost c
## in the framework): a longer / more-letter-rare name has a higher
## daily retention cost, lowering the net cost of change.
## Scrabble letter points (standard English set):
##   1: A E I O U L N S T R
##   2: D G
##   3: B C M P
##   4: F H V W Y
##   5: K
##   8: J X
##  10: Q Z
## ============================================================

reg[, father_lname_len := nchar(father_lname)]

scrabble_points <- c(
    A=1, B=3, C=3, D=2, E=1, F=4, G=2, H=4, I=1, J=8,
    K=5, L=1, M=3, N=1, O=1, P=3, Q=10, R=1, S=1, T=1,
    U=1, V=4, W=4, X=8, Y=4, Z=10)

scrabble_score <- function(s) {
    s_upper <- toupper(s)
    chars <- strsplit(s_upper, "")[[1]]
    pts <- scrabble_points[chars]
    sum(pts, na.rm = TRUE)
}

reg[, father_lname_scrabble := vapply(father_lname, scrabble_score, numeric(1))]

## ============================================================
## Distinctive Jewish Name (DJN) indicator on father's surname
## (36 names, per Chiswick 2009 / Sheskin 1998; matches script 7)
## ============================================================

djn_names <- c("BERMAN", "CAPLAN", "COHEN", "EPSTEIN", "FELDMAN",
               "FREEDMAN", "FRIEDMAN", "GOLDBERG", "GOLDMAN", "GOLDSTEIN",
               "GOODMAN", "GREENBERG", "GROSS", "GROSSMAN", "JACOBS",
               "JAFFE", "KAHN", "KAPLAN", "KATZ", "KOHN",
               "LEVIN", "LEVINE", "LEVINSON", "LEVY", "LIEBERMAN",
               "ROSEN", "ROSENBERG", "ROSENTHAL", "RUBIN", "SCHWARTZ",
               "SHAPIRO", "SIEGEL", "SILVERMAN", "STERN", "WEINSTEIN",
               "WEISS")
reg[, is_djn := as.integer(toupper(father_lname) %in% djn_names)]
cat(sprintf("\nDJN share overall: %.3f (%d of %d)\n",
            mean(reg$is_djn), sum(reg$is_djn), nrow(reg)))
cat("DJN share by cohort:\n")
print(reg[, .(n = .N, pct_djn = round(100 * mean(is_djn), 2)), by = app_bin5][order(app_bin5)])

## ============================================================
## Save
## ============================================================

keep_cols <- c("ssn", "origin", "english_changer", "change_type",
               "zip3", "zip5", "socstate", "socstate_string",
               "census_division",
               "own_share", "own_share_pctl",
               "foreign_share", "foreign_share_pctl",
               "black_share",   "black_share_pctl",
               "n_own", "n_zip3",
               "zip_ben", "log_zip_ben", "zip_ben_pctl",
               "age_first_application", "year_first_application",
               "app_bin5", "byear", "race_first",
               "father_lname_len", "father_lname_scrabble",
               "is_djn")

fwrite(reg[, ..keep_cols], OUTFILE)
cat(sprintf("\nSaved %s (%d rows, %d cols)\n",
            OUTFILE, nrow(reg), length(keep_cols)))
