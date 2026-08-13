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

## ============================================================
## Emit tables/tab_bunmd_by_origin.tex
## ============================================================
## This table used to be typeset by hand from the console output above,
## because etable() lays models out as columns and this table wants them as
## rows -- eleven columns wide is unusable on a page. The cost of doing it by
## hand was that the .tex silently went stale: the published version was typed
## in April and never re-typed after the June pipeline corrections.
##
## Layout follows current/CLAUDE.md: one D{.}{.}{-1} cell per number, pairs
## separated by @{\hspace{0.4em}}, stars in math mode inside the dcolumn
## (0.012^{**}, not $0.012^{**}$), SEs inline, three decimals, [H] float.

star_tex <- function(s) {
    ## coeftable stars -> LaTeX superscripts; "." (p<0.10) becomes \dagger.
    ## Exact match, not sequential sub(): substituting "***" then "**" would
    ## re-match inside the text just inserted and nest the superscripts.
    switch(s,
           "***" = "^{***}",
           "**"  = "^{**}",
           "*"   = "^{*}",
           "."   = "^{\\dagger}",
           "")
}
## split "0.012**" into number and stars, then re-render
coef_tex <- function(x) {
    num <- sub("[*.]+$", "", x)
    sta <- substring(x, nchar(num) + 1L)
    paste0(num, if (nzchar(sta)) star_tex(sta) else "")
}
big <- function(n) formatC(n, format = "d", big.mark = "{,}")

body <- vapply(seq_len(nrow(tab)), function(i) {
    r <- tab[i]
    sprintf("%-8s & %8s & %.3f & %-16s & %-8s & %-16s & %-8s & %-16s & %-8s \\\\",
            r$origin, big(r$N), r$mean_y,
            coef_tex(r$age),       r$age_se,
            coef_tex(r$own_share), r$own_share_se,
            coef_tex(r$zip_ben),   r$zip_ben_se)
}, character(1))

tex <- c(
"\\begin{table}[H]",
"\\caption{\\label{tab:bunmd_by_origin} English-changer regression, estimated separately within each origin.}",
"\\bigskip",
"\\centering",
"\\small",
paste0("\\begin{tabular}{l r D{.}{.}{-1} D{.}{.}{-1} @{\\hspace{0.4em}} ",
       "D{.}{.}{-1} D{.}{.}{-1} @{\\hspace{0.4em}} D{.}{.}{-1} D{.}{.}{-1} ",
       "@{\\hspace{0.4em}} D{.}{.}{-1}}"),
"\\toprule",
paste0("         &         & \\multicolumn{1}{c}{Mean}  & \\multicolumn{2}{c}{Age}",
       "        & \\multicolumn{2}{c}{Own-origin share} & \\multicolumn{2}{c}{Zip benefit} \\\\"),
paste0("Origin   & \\multicolumn{1}{c}{$N$} & \\multicolumn{1}{c}{outcome} & ",
       "\\multicolumn{2}{c}{(per decade)} & \\multicolumn{2}{c}{(\\%-ile)} & ",
       "\\multicolumn{2}{c}{(\\%-ile)} \\\\"),
"\\midrule",
body,
"\\bottomrule",
"\\end{tabular}",
"",
"\\par \\raggedright",
"\\footnotesize",
paste0("Separate linear probability models within each origin. Outcome: ",
       "indicator for English-changer (father-son surname mismatch where son's ",
       "surname classified as English; pre-hidden dropped)."),
"Each regression controls for 5-year application cohort and census division via fixed effects.",
"Standard errors in parentheses, clustered by zip-3.",
paste0("Own-origin share is the within-origin percentile rank of co-ethnic ",
       "concentration in the applicant's zip-3; zip benefit is the pooled ",
       "percentile rank of 2005 OASDI retirement benefit by zip-5."),
"Significance: $^{\\dagger}\\!p<0.10$, $^{*}\\!p<0.05$, $^{**}\\!p<0.01$, $^{***}\\!p<0.001$.",
"\\end{table}")

writeLines(tex, "tables/tab_bunmd_by_origin.tex")
cat("Wrote tables/tab_bunmd_by_origin.tex\n")
