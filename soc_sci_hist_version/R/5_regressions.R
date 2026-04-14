## 5_regressions.R
## 1930 census regressions: predictors of Americanized last names
##
## Linear probability models:
##   Y = name classified as English (americanized)
##   X = origin, generation, urban, occupational income,
##       years in US, county co-ethnic share
##
## Input:  1930 census from Dropbox
## Output: console regression tables for manuscript

sink("R/5_regressions.logfile", split = TRUE)
on.exit(sink())

library(data.table)

## ============================================================
## Load 1930 census
## ============================================================
cat("Reading 1930 census...\n")
census <- fread("~/Dropbox/last_name_changes/census_1930_namelast_and_covars_immig_gen12_with_origin_hat_redone_with_counties.csv")
cat(sprintf("Loaded: %d rows\n", nrow(census)))

## ============================================================
## Restrict to 7 origins (drop Netherlands)
## ============================================================

our_origins <- c("Italy", "Germany", "Russia", "Poland",
                 "Greece", "Austria", "Hungary")

## origin variable uses father's origin for Gen 2
## f_origin for father's birthplace-based origin
## origin for own birthplace-based origin

## Gen 1 + 1.5: use own origin
## Gen 2: use father's origin
census[, gen := NA_character_]
census[NATIVITY == 5 & YRSUSA1 > 0, `:=`(
    age_immig = AGE - YRSUSA1
)]
census[NATIVITY == 5 & age_immig > 16, gen := "gen1"]
census[NATIVITY == 5 & age_immig <= 16, gen := "gen1.5"]
census[NATIVITY == 4 & !is.na(FBPL) & FBPL >= 15000, gen := "gen2"]

## Assign working origin
census[gen %in% c("gen1", "gen1.5"), work_origin := origin]
census[gen == "gen2", work_origin := f_origin]

## Keep only our origins
dt <- census[work_origin %in% our_origins & !is.na(gen)]
cat(sprintf("After origin + generation filter: %d rows\n", nrow(dt)))

## ============================================================
## Outcome: americanized name
## ============================================================
## origin_hat from the census file classifies NAMELAST
## as either the origin or "england_1851"
dt[, americanized := as.integer(origin_hat == "england_1851")]

cat("\nAmericanization rates by origin:\n")
print(dt[, .(N = .N,
             pct_amer = round(100 * mean(americanized), 1)),
         by = work_origin][order(pct_amer)])

cat("\nAmericanization rates by generation:\n")
print(dt[, .(N = .N,
             pct_amer = round(100 * mean(americanized), 1)),
         by = gen][order(gen)])

## ============================================================
## Covariates
## ============================================================

## Origin factor (reference = Italy, lowest americanization)
dt[, origin_fac := relevel(factor(work_origin), ref = "Italy")]

## Generation factor
dt[, gen_fac := relevel(factor(gen), ref = "gen1")]

## Urban
dt[, urban := as.integer(URBAN == 1)]

## Log occupational income (OCCSCORE)
dt[OCCSCORE > 0, log_occscore := log(OCCSCORE)]

## County co-ethnic share
dt[, n_county := .N, by = STCOUNTY]
dt[, n_own_county := .N, by = .(STCOUNTY, work_origin)]
dt[, own_share := n_own_county / n_county]

## Other immigrant share (all immigrants minus own group)
dt[, n_all_immig_county := sum(gen %in% c("gen1", "gen1.5")),
   by = STCOUNTY]
dt[, n_own_immig_county := sum(gen %in% c("gen1", "gen1.5")),
   by = .(STCOUNTY, work_origin)]
dt[, other_immig_share := (n_all_immig_county - n_own_immig_county) / n_county]

## State fixed effects
dt[, state_fac := factor(STATEFIP)]

## ============================================================
## Models
## ============================================================
cat("\n=== REGRESSION MODELS ===\n")
cat("Linear probability models, Y = americanized name\n\n")

## Model 1: origin only
cat("--- Model 1: Origin dummies ---\n")
m1 <- lm(americanized ~ origin_fac, data = dt)

## Model 2: + generation + urban + SES
cat("--- Model 2: + generation, urban, SES ---\n")
m2 <- lm(americanized ~ origin_fac + gen_fac + urban + log_occscore,
          data = dt)

## Model 3: + state FE
cat("--- Model 3: + state FE ---\n")
m3 <- lm(americanized ~ origin_fac + gen_fac + urban + log_occscore +
          state_fac, data = dt)

## Model 4: + own county share
cat("--- Model 4: + county co-ethnic share ---\n")
m4 <- lm(americanized ~ origin_fac + gen_fac + urban + log_occscore +
          state_fac + own_share, data = dt)

## Model 5: + other immigrant share
cat("--- Model 5: + own + other immigrant share ---\n")
m5 <- lm(americanized ~ origin_fac + gen_fac + urban + log_occscore +
          state_fac + own_share + other_immig_share, data = dt)

## Model 6: foreign-born only, years in US
cat("--- Model 6: Foreign-born only, years in US ---\n")
dt_fb <- dt[gen %in% c("gen1", "gen1.5")]
dt_fb[, yrs_in_us := YRSUSA1]
dt_fb[, yrs_cat := cut(yrs_in_us, breaks = c(0, 4, 9, 19, Inf),
                        labels = c("0-4", "5-9", "10-19", "20+"),
                        right = TRUE)]
dt_fb[, yrs_cat := relevel(factor(yrs_cat), ref = "0-4")]
m6 <- lm(americanized ~ origin_fac + yrs_cat + urban + log_occscore +
          state_fac + own_share, data = dt_fb)

## ============================================================
## Report results
## ============================================================

library(memisc)

cat("\n=== Models 1-5: All generations ===\n")
print(mtable("(1)" = m1, "(2)" = m2, "(3)" = m3, "(4)" = m4, "(5)" = m5))

cat("\n=== Model 6: Foreign-born only, years in US ===\n")
print(mtable("(6)" = m6))

## ============================================================
## Cluster-robust SEs (county level)
## ============================================================
cat("\n\n=== Cluster-robust SEs (county) for Model 4 ===\n")

tryCatch({
    library(sandwich)
    library(lmtest)
    m4_cl <- coeftest(m4, vcov = vcovCL(m4, cluster = dt$STCOUNTY))
    cat(sprintf("%-35s %10s %8s %8s\n", "Variable", "Coef", "Robust SE", "p"))
    cat(strrep("-", 65), "\n")
    for (v in c("own_share", "gen_facgen1.5", "gen_facgen2",
                "urban", "log_occscore")) {
        r <- which(rownames(m4_cl) == v)
        if (length(r) == 1) {
            cat(sprintf("%-35s %10.5f %8.5f %8.4f\n",
                        v, m4_cl[r,1], m4_cl[r,2], m4_cl[r,4]))
        }
    }
}, error = function(e) {
    cat("sandwich/lmtest not available. Install for cluster-robust SEs.\n")
    cat("install.packages(c('sandwich', 'lmtest'))\n")
})
