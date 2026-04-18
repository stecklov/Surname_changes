## 13_josh_regressions.R
## Main regression table for the paper
## Requires: data/census_1930_regression_ready.csv (from 12_prepare_1930_census.R)

library(data.table)
library(fixest)

INFILE <- "data/census_1930_regression_ready.csv"
if (!file.exists(INFILE)) stop("Run 12_prepare_1930_census.R first.")

dt <- fread(INFILE)
cat(sprintf("Loaded %s: %d rows\n\n", INFILE, nrow(dt)))

## Drop Black household heads (RACE == 2) to focus on immigrant/ethnic comparison
dt <- dt[RACE != 2]
cat(sprintf("After dropping RACE==2: %d rows\n\n", nrow(dt)))

## Register dependent variable mean as a fit statistic
fitstat_register("meandv",
                 function(x) mean(x$fitted.values + x$residuals),
                 "Mean dep. var.")

## ============================================================
## Models — all origins, state + origin FE
## ============================================================

## M1: Origin + state FE only
m1 <- feols(americanized ~ 1 | STATEFIP + work_origin,
            data = dt)

## M2: + generation, urban, SES
m2 <- feols(americanized ~ gen + urban + log(OCCSCORE) | STATEFIP + work_origin,
            data = dt)

## M3: + co-ethnic share
m3 <- feols(americanized ~ gen + urban + log(OCCSCORE) +
                own_share_pctl | STATEFIP + work_origin,
            data = dt)

## M4: + county racial/ethnic composition
m4 <- feols(americanized ~ gen + urban + log(OCCSCORE) +
                own_share_pctl + county_share_black + fb_share |
                STATEFIP + work_origin,
            data = dt)

## M5: + public-facing occupation
m5 <- feols(americanized ~ gen + urban + log(OCCSCORE) +
                own_share_pctl + county_share_black + fb_share +
                public_facing | STATEFIP + work_origin,
            data = dt)

## M6: + speaks English
m6 <- feols(americanized ~ gen + urban + log(OCCSCORE) +
                own_share_pctl + county_share_black + fb_share +
                public_facing + speaks_eng | STATEFIP + work_origin,
            data = dt)

## ============================================================
## Console output
## ============================================================

cat("=== Main regression table ===\n")
etable(m1, m2, m3, m4, m5, m6,
       cluster = ~STATEFIP,
       fitstat = c("meandv", "r2", "n"))

## ============================================================
## LaTeX table
## ============================================================

setFixest_dict(c(
    americanized       = "English-sounding name",
    gengen1.5          = "Gen 1.5",
    gengen2            = "Gen 2",
    urban              = "Urban",
    "log(OCCSCORE)"    = "Log occ. score",
    own_share_pctl     = "Co-ethnic share (pctl)",
    county_share_black = "County \\% Black",
    fb_share           = "County \\% foreign-born",
    public_facing      = "Public-facing occ.",
    speaks_eng         = "Speaks English",
    STATEFIP           = "State",
    work_origin        = "Origin"
))

dir.create("tables", showWarnings = FALSE)

etable(m1, m2, m3, m4, m5, m6,
       cluster = ~STATEFIP,
       fitstat = c("meandv", "r2", "n"),
       style.tex = style.tex("aer"),
       tex = TRUE,
       file = "tables/tab_main.tex",
       replace = TRUE,
       title = "Determinants of English-Sounding Surnames in the 1930 Census",
       label = "tab:main",
       notes = c("Linear probability models. Outcome: indicator for English-sounding surname.",
                  "Sample: male household heads from 11 immigrant origins (excluding Black).",
                  "Standard errors clustered by state."))

cat("\nLaTeX table written to tables/tab_main.tex\n")
