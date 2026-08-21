## 07_si_regression_detail.R -- SI: does the model hold up in full and within
## origins?
##
## Reads   data/derived/classified_sample.csv
## Writes  output/tables/tab_si_by_origin.tex
##
## Fourth of four SI scripts (see 04 for the set). 03_main_analysis.R already
## writes the full coefficient table, so what is left here is the within-origin
## fits: the pooled model constrains every origin to one slope on each
## covariate, and this file shows whether that constraint is doing any damage.
##
## Reads the data itself rather than depending on 03 having run. Each SI script
## is standalone, so any one of them can be re-run alone.

library(data.table)
library(fixest)

source("code/functions.R")   ## ORIGINS

dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

d <- fread("data/derived/classified_sample.csv")
d[, english_changer := as.integer(change_type == "english_changer")]

## Same two derived covariates as the main regression, built the same way. The
## ZIP-benefit rank is taken over the whole sample here, matching 03.
d[!is.na(zip_ben),
  zip_ben_percentile := rank(zip_ben, ties.method = "average") / .N]
d[, age_decade := age_first_application / 10]


## ============================================================
## 1. The same regression, fit separately within each origin
## ============================================================
## Origin dummies drop out (there is one origin per fit), so what is left is the
## three continuous covariates. Cohort and division are absorbed as fixed effects
## rather than reported: with as few as 1,280 applicants in an origin, spending
## degrees of freedom on printing them is not worth it.
##
## Iran and Japan have the smallest samples, so wide intervals there are expected
## and are not evidence against the pooled result.

fit_one_origin <- function(this_origin) {
    feols(english_changer ~ age_decade + own_share_percentile + zip_ben_percentile |
              app_bin5 + census_division,
          cluster = ~zip3, data = d[origin == this_origin])
}

fits <- lapply(ORIGINS, fit_one_origin)
names(fits) <- ORIGINS

## Pull one row per origin out of each fit. coeftable() gives estimate, SE and
## p-value per term; we want all three terms on one line, so the table reads one
## origin per row rather than one covariate per column.
stars_for <- function(p)
    fcase(p < 0.001, "***", p < 0.01, "**", p < 0.05, "*", default = "")

one_row <- function(this_origin) {
    ct <- coeftable(fits[[this_origin]])
    est <- sprintf("%.3f%s", ct[, "Estimate"], stars_for(ct[, "Pr(>|t|)"]))
    se  <- sprintf("(%.3f)", ct[, "Std. Error"])
    data.table(origin  = this_origin,
               N       = fits[[this_origin]]$nobs,
               mean_y  = mean(d[origin == this_origin, english_changer]),
               age     = est[1], age_se     = se[1],
               own     = est[2], own_se     = se[2],
               zip_ben = est[3], zip_ben_se = se[3])
}

by_origin <- rbindlist(lapply(ORIGINS, one_row))
by_origin <- by_origin[order(-N)]

cat("\n=== Within-origin regressions (FE: cohort + census division) ===\n")
print(by_origin)


## ============================================================
## 2. The table
## ============================================================
## Estimate above, clustered SE below, so three covariates fit across the page
## without the columns getting too narrow to read.

row_pair <- function(r) c(
    sprintf("%-12s & %s & %.3f & %s & %s & %s \\\\",
            r$origin, formatC(r$N, format = "d", big.mark = "{,}"),
            r$mean_y, r$age, r$own, r$zip_ben),
    sprintf("%-12s &   &       & %s & %s & %s \\\\",
            "", r$age_se, r$own_se, r$zip_ben_se))

tex <- c(
"\\begin{table}[H]",
"\\centering",
"\\small",
paste("\\caption{The main specification fit separately within each country of",
      "birth. Cohort and census-division fixed effects absorbed. Clustered",
      "standard errors by 3-digit ZIP in parentheses.}"),
"\\label{tab:si_by_origin}",
"\\begin{tabular}{l r r r r r}",
"\\toprule",
"Origin & $N$ & Mean $y$ & Age (decades) & Co-ethnic \\%-ile & Zip benefit \\%-ile \\\\",
"\\midrule",
unlist(lapply(seq_len(nrow(by_origin)), function(i) row_pair(by_origin[i]))),
"\\bottomrule",
"\\end{tabular}",
"\\begin{minipage}{\\linewidth}\\footnotesize",
"\\textit{Notes:} $^{*}p<0.05$, $^{**}p<0.01$, $^{***}p<0.001$.",
"Origin dummies are absent by construction -- each column is one origin.",
"\\end{minipage}",
"\\end{table}")

writeLines(tex, "output/tables/tab_si_by_origin.tex")
cat("Wrote output/tables/tab_si_by_origin.tex\n")


## ============================================================
## 3. Does the pooled constraint hurt?
## ============================================================
## The question the table is meant to answer, stated as a count rather than left
## to the reader: how many origins agree with the pooled sign on each covariate.

pooled <- feols(english_changer ~ i(origin, ref = "Italy") + i(app_bin5, ref = "1936-40") +
                    age_decade + father_lname_scrabble +
                    own_share_percentile + zip_ben_percentile | census_division,
                cluster = ~zip3, data = d)

for (term in c("age_decade", "own_share_percentile", "zip_ben_percentile")) {
    pooled_sign <- sign(coef(pooled)[term])
    origin_signs <- vapply(fits, function(f) sign(coef(f)[term]), numeric(1))
    cat(sprintf("%-22s pooled %+d, agreeing origins %d of %d\n",
                term, pooled_sign, sum(origin_signs == pooled_sign), length(fits)))
}
