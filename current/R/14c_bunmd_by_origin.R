## 14c_bunmd_by_origin.R
## Fit the BUNMD regression separately within each of the 11 origins.
## Covariates of interest: age_decade, own_share_pctl, zip_ben_pctl.
## FEs absorb cohort (app_bin5) and geography (census_division).
## Output: one row per origin × coef-block.

library(data.table)
library(fixest)

INFILE <- "data/bunmd_regression_ready.csv"
dt <- fread(INFILE)
cat(sprintf("Loaded %s: %d rows\n", INFILE, nrow(dt)))

origins <- c("Italy", "Greece", "Germany", "Poland", "Hungary",
             "Austria", "Russia", "Japan", "China",
             "Egypt", "Iran")

dt[, age_decade := age_first_application / 10]

fml <- english_changer ~
    age_decade +
    own_share_pctl +
    zip_ben_pctl |
    app_bin5 + census_division

fits <- list()
for (o in origins) {
    d <- dt[origin == o]
    f <- feols(fml, cluster = ~zip3, data = d)
    fits[[o]] <- f
}

## ============================================================
## Collect into a tidy row-per-origin table
## ============================================================

rows <- lapply(origins, function(o) {
    f <- fits[[o]]
    ct <- coeftable(f)
    coefs <- ct[, "Estimate"]
    ses   <- ct[, "Std. Error"]
    ps    <- ct[, "Pr(>|t|)"]
    stars <- ifelse(ps < 0.001, "***",
             ifelse(ps < 0.01,  "**",
             ifelse(ps < 0.05,  "*",
             ifelse(ps < 0.1,   ".", ""))))
    fmt <- sprintf("%.3f%s", coefs, stars)
    semt <- sprintf("(%.3f)", ses)
    data.table(
        origin        = o,
        N             = f$nobs,
        mean_y        = mean(dt[origin == o, english_changer], na.rm = TRUE),
        age           = fmt[1],
        age_se        = semt[1],
        own_share     = fmt[2],
        own_share_se  = semt[2],
        zip_ben       = fmt[3],
        zip_ben_se    = semt[3])
})
tab <- rbindlist(rows)

cat("\n=== Per-origin regressions (FE: app_bin5 + census_division) ===\n")
cat(sprintf("%-8s %7s %7s  %-14s %-10s  %-14s %-10s  %-14s %-10s\n",
            "Origin", "N", "Mean(y)",
            "Age/decade", "SE",
            "Own-share %ile", "SE",
            "Zip ben %ile", "SE"))
for (i in seq_len(nrow(tab))) {
    with(tab[i],
         cat(sprintf("%-8s %7d %7.3f  %-14s %-10s  %-14s %-10s  %-14s %-10s\n",
                     origin, N, mean_y,
                     age, age_se,
                     own_share, own_share_se,
                     zip_ben, zip_ben_se)))
}

## ============================================================
## Also etable the lot, just so we have the raw dump
## ============================================================

cat("\n=== etable (wide) ===\n")
etable(fits, digits = "r3", digits.stats = "r3",
       fitstat = c("n", "r2"))

fwrite(tab, "data/bunmd_by_origin_summary.csv")
cat("\nWrote data/bunmd_by_origin_summary.csv\n")
