## 14b_bunmd_regressions.R
##
## The paper's main regression: a linear probability model of English-changing
## on origin, arrival cohort, co-ethnic concentration and local benefit level,
## with census-division fixed effects and standard errors clustered by zip3.
## The three covariates map onto the framework's cost, belonging and payoff
## terms; Figure 3 plots the same estimates.
##
## Input:   data/bunmd_regression_ready.csv (from 14_prepare_bunmd_regression.R)
## Output:  tables/tab_bunmd_regression.tex (SI Table S10)

library(data.table)
library(fixest)

INFILE <- "data/bunmd_regression_ready.csv"
if (!file.exists(INFILE)) stop("Run 14_prepare_bunmd_regression.R first.")

dt <- fread(INFILE)
cat(sprintf("Loaded %s: %d rows\n", INFILE, nrow(dt)))

## Order factor levels so Italy is reference and cohort bin is chronological
dt[, origin := factor(origin,
     levels = c("Italy", "Greece", "Germany", "Poland", "Hungary",
                 "Austria", "Russia", "Japan", "China",
                 "Egypt", "Iran"))]
dt[, app_bin5 := factor(app_bin5,
     levels = c("1936-40", "1941-45", "1946-50", "1951-55",
                 "1956-60", "1961-65", "1966-70"))]

## Rescale age to decades so coefficient reads as "per decade older"
dt[, age_decade := age_first_application / 10]

mean_y <- mean(dt$english_changer, na.rm = TRUE)
cat(sprintf("Mean of outcome: %.4f\n", mean_y))

## ============================================================
## Single model. Each covariate maps to one term in the identity-choice
## framework (see Framework section of main.tex):
##   Zip benefit (%-ile)     ~ w' - w       (material gain from passing)
##   Japan / China dummies   ~ low p        (visible minorities)
##   Co-ethnic share (%-ile) ~ B            (identity value of belonging)
##   Father's name length    ~ c            (net transaction cost)
## ============================================================

m <- feols(english_changer ~
             i(origin, ref = "Italy") +
             i(app_bin5, ref = "1936-40") +
             age_decade +
             father_lname_scrabble +
             own_share_pctl +
             zip_ben_pctl |
             census_division,
           cluster = ~zip3,
           data = dt)

## Custom fitstat for mean of outcome (fixest 0.12 has no extralines)
fitstat_register("ymean",
                 function(x) mean(x$fitted.values + resid(x), na.rm = TRUE),
                 "Mean of outcome")

cat("\n=== Single model with framework-mapped covariates ===\n")
etable(m, fitstat = c("ymean", "r2", "n"),
       digits = "r3", digits.stats = "r3")

cat(sprintf("\nFather's-name-length summary: mean = %.2f, sd = %.2f\n",
            mean(dt$father_lname_len), sd(dt$father_lname_len)))

## ============================================================
## LaTeX table
## ============================================================

setFixest_dict(c(
    english_changer        = "English changer",
    "origin::Greece"       = "Greece",
    "origin::Germany"      = "Germany",
    "origin::Poland"       = "Poland",
    "origin::Hungary"      = "Hungary",
    "origin::Austria"      = "Austria",
    "origin::Russia"       = "Russia",
    "origin::Japan"        = "Japan",
    "origin::China"        = "China",
    "origin::Egypt"        = "Egypt",
    "origin::Iran"         = "Iran",
    "app_bin5::1941-45"    = "Application 1941-45",
    "app_bin5::1946-50"    = "Application 1946-50",
    "app_bin5::1951-55"    = "Application 1951-55",
    "app_bin5::1956-60"    = "Application 1956-60",
    "app_bin5::1961-65"    = "Application 1961-65",
    "app_bin5::1966-70"    = "Application 1966-70",
    age_decade             = "Age at SS-5 (decades)",
    father_lname_len       = "Father's name length (letters)",
    father_lname_scrabble  = "Father's name Scrabble score",
    own_share_pctl         = "Co-ethnic share (\\%-ile)",
    zip_ben_pctl           = "Zip benefit (\\%-ile)",
    census_division        = "Census division"))

dir.create("tables", showWarnings = FALSE)

etable(m,
       cluster = ~zip3,
       fitstat = c("ymean", "r2", "n"),
       digits = "r3", digits.stats = "r3",
       se.below = FALSE,
       style.tex = style.tex("aer"),
       tex = TRUE,
       file = "tables/tab_bunmd_regression.tex",
       replace = TRUE,
       ## The notes give only what the SI text does not already state around
       ## the table: reference categories and how the two percentile-rank
       ## covariates are constructed.
       title = "Effects on probability of English surname changes in BUNMD: All Covariates",
       label = "tab:bunmd_regression",
       notes = c("Reference origin: Italy. Reference cohort: 1936--40.",
                 "Zip benefit: 2005 OASDI retirement benefit, pooled percentile rank (0--1).",
                 "Co-ethnic share (\\%-ile): within-origin percentile rank (0--1) of own-origin zip3 concentration.",
                 "Standard errors clustered by zip3."))

## ============================================================
## Post-process .tex: dcolumn alignment, reference rows, [H] placement
## ============================================================

tex_path <- "tables/tab_bunmd_regression.tex"
tex <- readLines(tex_path)

## Split each data cell "0.033$^{***}$ (0.002)" into "0.033$^{***}$ & (0.002)"
## so coef and SE can be separately decimal-aligned via dcolumn.
tex <- gsub("(& -?\\d[.\\d]*\\$?\\^?\\{?\\*?\\*?\\*?\\}?\\$?) \\((\\d[.\\d]*)\\)",
            "\\1 & (\\2)", tex, perl = TRUE)

## Insert Italy (ref.) row immediately before the Greece row
greece_idx <- grep("^\\s*Greece\\s*&", tex)[1]
if (!is.na(greece_idx)) {
    italy_row <- "      Italy (ref.)                  & \\multicolumn{2}{c}{---} \\\\"
    tex <- c(tex[1:(greece_idx - 1)], italy_row, tex[greece_idx:length(tex)])
}

## Insert 1936-40 (ref.) row before first Application row
appyr_idx <- grep("Application 1941-45", tex)[1]
if (!is.na(appyr_idx)) {
    ref_row <- "      Application 1936-40 (ref.) & \\multicolumn{2}{c}{---} \\\\"
    tex <- c(tex[1:(appyr_idx - 1)], ref_row, tex[appyr_idx:length(tex)])
}

## Two decimal-aligned columns: coef (signed, stars on right) and SE in parens.
tex <- sub("\\\\begin\\{tabular\\}\\{lc\\}",
           "\\\\begin{tabular}{l D{.}{.}{-1} @{\\\\hspace{0.4em}} D{.}{.}{-1}}",
           tex)

## Header / fitstat / FE rows: wrap single value across both d columns
tex <- sub("& English changer\\\\\\\\",
           "& \\\\multicolumn{2}{c}{English changer}\\\\\\\\", tex)
tex <- sub("& \\(1\\)\\\\\\\\",
           "& \\\\multicolumn{2}{c}{(1)}\\\\\\\\", tex)
tex <- sub("& \\$\\\\checkmark\\$",
           "& \\\\multicolumn{2}{c}{$\\\\checkmark$}", tex)
## Match whatever N the model actually reports, rather than a fixed number:
## a hardcoded count silently stops matching as soon as the sample changes,
## leaving the observations cell unwrapped.
tex <- sub("(Observations[^&]*)& ([0-9,]+)",
           "\\1& \\\\multicolumn{2}{c}{\\2}", tex)
tex <- sub("(Mean of outcome[^&]*)& (0\\.\\d+)",
           "\\1& \\\\multicolumn{2}{c}{\\2}", tex)
tex <- sub("(R\\$\\^2\\$[^&]*)& (0\\.\\d+)",
           "\\1& \\\\multicolumn{2}{c}{\\2}", tex)

## dcolumn cells are in math mode — strip $...$ around significance stars
tex <- gsub("\\$\\^\\{(\\*+)\\}\\$", "^{\\1}", tex)

## Force table to stay where it is so notes are not truncated
tex <- sub("\\\\begin\\{table\\}\\[htbp\\]",
           "\\\\begin{table}[H]", tex)

writeLines(tex, tex_path)

cat("\nLaTeX table written to tables/tab_bunmd_regression.tex\n")
