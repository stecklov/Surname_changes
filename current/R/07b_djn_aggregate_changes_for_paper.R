## 07b_djn_aggregate_changes_for_paper.R
##
## Surname outcomes for immigrants whose father bore a Distinctive Jewish
## Name, the subsample behind the paper's claim about Jewish name changing.
##
## Input:   data/many_countries_classified.csv
## Output:  data/djn_xyz_summary.csv, plus console figures for the DJN
##          passage in the main text and SI Table S13
##
## Reports X, Y, Z for that passage:
##   X = % of DJN-father applicants who retain their father's name
##   Y = % who change to another ethnically recognizable (non-English) name
##   Z = % who change to an English-sounding name
##
## DJN list (36 names) is from Chiswick (2009) / Sheskin (1998), same list
## used in 07_distinctive_jewish_names.R.
##
## For the DJN subsample we do NOT apply the "pre_hidden" covert-changer
## heuristic that is used for the full-population figure. Inspection of the
## 18 pre_hidden cases among DJN-holders shows they are all matching
## father-son pairs (GOODMAN->GOODMAN, LEVY->LEVY, etc.) where the name
## merely happens to overlap with the English name distribution. They
## represent retention, not covert change, and are treated as retainers here.

library(data.table)

dt <- fread("data/many_countries_classified.csv")
dt <- dt[!origin %in% c("Ireland", "Netherlands") & change_type != "unclassified_change"]

djn_names <- c("BERMAN", "CAPLAN", "COHEN", "EPSTEIN", "FELDMAN",
               "FREEDMAN", "FRIEDMAN", "GOLDBERG", "GOLDMAN", "GOLDSTEIN",
               "GOODMAN", "GREENBERG", "GROSS", "GROSSMAN", "JACOBS",
               "JAFFE", "KAHN", "KAPLAN", "KATZ", "KOHN",
               "LEVIN", "LEVINE", "LEVINSON", "LEVY", "LIEBERMAN",
               "ROSEN", "ROSENBERG", "ROSENTHAL", "RUBIN", "SCHWARTZ",
               "SHAPIRO", "SIEGEL", "SILVERMAN", "STERN", "WEINSTEIN",
               "WEISS")

djn <- dt[father_lname %in% djn_names]

## Collapse to three categories: retain / ethnic change / English change.
## pre_hidden is folded into retain (see header comment).
djn[, category := fcase(
    change_type %in% c("no_change", "pre_hidden"), "retain",
    change_type == "ethnicity_retaining",          "ethnic_change",
    change_type == "ethnicity_hiding",             "english_change"
)]

n_total <- nrow(djn)

shares <- djn[, .(n = .N), by = category]
shares[, pct := 100 * n / n_total]
setorder(shares, -n)
cat("--- DJN-father applicants ---\n")
cat(sprintf("N = %d\n", n_total))
print(shares)

get_pct <- function(cat) {
    s <- shares[category == cat, pct]
    if (length(s) == 0) 0 else s
}

X <- get_pct("retain")
Y <- get_pct("ethnic_change")
Z <- get_pct("english_change")

cat("\n--- Values for main.tex passage ---\n")
cat(sprintf("X (retain)         = %.1f%%\n", X))
cat(sprintf("Y (ethnic change)  = %.1f%%\n", Y))
cat(sprintf("Z (English change) = %.1f%%\n", Z))
cat(sprintf("Sum X+Y+Z          = %.1f%%\n", X + Y + Z))

## Breakdown by origin.
by_origin <- djn[, .(
    N          = .N,
    pct_retain = round(100 * mean(category == "retain"), 1),
    pct_ethnic = round(100 * mean(category == "ethnic_change"), 1),
    pct_english = round(100 * mean(category == "english_change"), 1)
), by = origin][order(-N)]
cat("\n--- DJN holders by origin ---\n")
print(by_origin)

## Destination names among changers (sanity check on classification).
cat("\n--- Top destination names: ethnic changes ---\n")
print(djn[category == "ethnic_change", .N, by = lname][order(-N)][1:15])
cat("\n--- Top destination names: English changes ---\n")
print(djn[category == "english_change", .N, by = lname][order(-N)][1:15])

## Save summary for reproducibility / SI.
out <- data.table(
    statistic = c("N_djn_fathers", "pct_retain_X",
                  "pct_ethnic_change_Y", "pct_english_change_Z"),
    value = c(n_total, X, Y, Z)
)
fwrite(out, "data/djn_xyz_summary.csv")
cat("\nWrote data/djn_xyz_summary.csv\n")
