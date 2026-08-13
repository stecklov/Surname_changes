## 10c_ross_ratio.R
##
## Estimates how many changers the data cannot see. A family that changed its
## name before the father's record was created shows no father-son mismatch,
## so the observed rate understates the true one. The ROSS ratio uses families
## bearing clearly-English destination surnames to gauge that shortfall.
##
## Input:   data/many_countries_classified.csv
## Output:  tables/tab_ross.tex (SI Table S8), data/ross_ratios.csv
##
## Method: for each origin, count BUNMD applicants whose reported
## surname matches a curated list of clearly-English destination
## surnames. Among those:
##   N_obs   = father != son mismatch (observed changer)
##   N_unobs = father == son match    (unobserved-changer candidate)
## The raw ratio is N_unobs / N_obs. The maternal-adjusted ratio
## drops candidates whose mother is also English-classified
## (removes likely non-ethnic families).
##
## Name lists are hand-curated, 9 to 62 surnames per origin, chosen to be
## unambiguously ethnic so that a father-son pair sharing one is very
## unlikely to be a coincidence.

library(data.table)

dt <- fread("data/many_countries_classified.csv")

euro_origins <- c("Austria", "Germany", "Greece", "Hungary",
                  "Italy",   "Poland",  "Russia")

cls <- dt[origin %in% euro_origins & !is.na(change_type)]

names_list <- list(
    "Austria"  = c("BAKER", "CHESTER", "CURTIS", "DAVIS", "DODGE",
                   "FIELD", "FOX", "GORDON", "GOULD", "GRANT",
                   "HARRIS", "KAYNE", "KENT", "KINGSLEY", "LEEDS",
                   "MORGAN", "NORTON", "PARKER", "PERRY", "ROGERS",
                   "SCOTT", "SHERIDAN", "STEVENS", "STONE"),
    "Germany"  = c("BAKER", "BLACK", "BROOKS", "COLLINS", "COOK",
                   "CURTIS", "DALTON", "FIELD", "FORESTER", "FOX",
                   "GORDON", "GRANT", "GRAY", "GREEN", "HALL",
                   "HARRIS", "HARVEY", "HASTINGS", "HENDERSON", "HILL",
                   "HILTON", "HOWARD", "HUNTER", "JACKSON", "KAY",
                   "KENT", "LANE", "LAWRENCE", "LEE", "LEEDS", "LEWIS",
                   "LIPTON", "LORD", "LYNTON", "MARSHALL", "MASON",
                   "MORRIS", "NELSON", "PARKER", "PERRY", "PHILLIPS",
                   "REED", "REYNOLDS", "ROBINS", "SANDERS", "SCOTT",
                   "SHELDON", "SHELTON", "SMITH", "STANFORD",
                   "STEVENS", "STEWART", "STUART", "TAYLOR",
                   "THOMPSON", "TURNER", "WALTON", "WARTON", "WHITE",
                   "WILLIAMS", "WINSTON", "YOUNG"),
    "Greece"   = c("ALEX", "ALEXANDER", "ANDREWS", "ANTHONY", "DIAMOND",
                   "HARRIS", "JAMES", "MARTIN", "MICHAELS", "MITCHELL",
                   "NICHOLS", "PALMER", "PHILLIPS", "STEVENS", "THOMAS",
                   "ZACHARY"),
    "Hungary"  = c("BELL", "BENNETT", "BLACK", "BROWN", "COOPER", "DAVIS",
                   "FIELD", "FONTAINE", "FOSTER", "GORDON", "GREY",
                   "HALL", "HARRIS", "HUNTER", "KENT", "LAWRENCE",
                   "MARSHALL", "NELSON", "PARKER", "PETERS", "ROBERTS",
                   "ROGERS", "SAUNDERS", "SCOTT", "SHAW", "SMITH",
                   "STERLING", "STEVENS", "TAYLOR"),
    "Italy"    = c("ALLEN", "ANTHONY", "BENNETT", "CAMP", "CARR",
                   "GANNETT", "MARS", "NOLAN", "ROSS"),
    "Poland"   = c("ADAMS", "CARTER", "BROWN", "DAVIS", "FIELD", "GALE",
                   "GOULD", "GORDON", "PARKER", "SHELDON", "SMITH",
                   "STUART", "TAYLOR", "THOMAS"),
    "Russia"   = c("ADAMS", "ALLEN", "BAKER", "COLTON", "DAVIS", "LIPTON",
                   "PARKER", "STEVENS", "NELSON", "SCOTT", "TAYLOR")
)

rows <- lapply(euro_origins, function(org) {
    ns <- names_list[[org]]
    sub <- cls[origin == org & lname %in% ns]
    n_obs       <- nrow(sub[mismatch == TRUE])
    n_unobs_raw <- nrow(sub[mismatch == FALSE])
    n_unobs_adj <- nrow(sub[mismatch == FALSE & mother_english == 0])
    data.table(
        origin      = org,
        n_obs       = n_obs,
        n_unobs_raw = n_unobs_raw,
        ratio_raw   = if (n_obs > 0) n_unobs_raw / n_obs else NA_real_,
        n_unobs_adj = n_unobs_adj,
        ratio_adj   = if (n_obs > 0) n_unobs_adj / n_obs else NA_real_
    )
})
ross <- rbindlist(rows)
setorder(ross, origin)

cat("\n=== ROSS ratios by origin ===\n")
print(ross)

med_raw <- median(ross$ratio_raw, na.rm = TRUE)
mean_raw <- mean(ross$ratio_raw, na.rm = TRUE)
med_adj <- median(ross$ratio_adj, na.rm = TRUE)
mean_adj <- mean(ross$ratio_adj, na.rm = TRUE)

cat(sprintf("\nMedian ratio: raw = %.2f, adjusted = %.2f\n", med_raw, med_adj))
cat(sprintf("Mean   ratio: raw = %.2f, adjusted = %.2f\n", mean_raw, mean_adj))

fwrite(ross, "data/ross_ratios.csv")
cat("\nWrote data/ross_ratios.csv\n")

## ============================================================
## Build tables/tab_ross.tex
## ============================================================

fmt_n     <- function(x) formatC(x, format = "d", big.mark = ",")
fmt_ratio <- function(x) sprintf("%.2f", x)

body <- vapply(seq_len(nrow(ross)), function(i) {
    with(ross[i], sprintf(
        "%-8s & %3s & %3s & %s & %3s & %s \\\\",
        origin,
        fmt_n(n_obs),
        fmt_n(n_unobs_raw),
        fmt_ratio(ratio_raw),
        fmt_n(n_unobs_adj),
        fmt_ratio(ratio_adj)))
}, character(1))

tex <- c(
    "\\begin{table}[H]",
    "\\centering",
    "\\caption{ROSS ratios by origin.}",
    "\\label{tab:ross}",
    "\\begin{tabular}{lrrrrr}",
    "\\toprule",
    "Origin & $N^{\\text{obs}}_i$ & $N^{\\text{unobs}}_i$ (raw) & $\\text{RATIO}_i$ (raw) & $N^{\\text{unobs}}_i$ (adj.) & $\\text{RATIO}_i$ (adj.) \\\\",
    "\\midrule",
    body,
    "\\midrule",
    sprintf("Median & & & %s & & %s \\\\", fmt_ratio(med_raw), fmt_ratio(med_adj)),
    sprintf("Mean   & & & %s & & %s \\\\", fmt_ratio(mean_raw), fmt_ratio(mean_adj)),
    "\\bottomrule",
    "\\end{tabular}",
    "\\end{table}"
)

writeLines(tex, "tables/tab_ross.tex")
cat("Wrote tables/tab_ross.tex\n")
