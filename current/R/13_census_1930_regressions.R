## 13_census_1930_regressions.R
## Regressions on 1930 census classified names.
## Requires: data/census_1930_regression_ready.csv (from 12_prepare_1930_census.R)
##
## Section 1: Levels — americanization rates by origin (compare with SS-5)
## Section 2: Geography — co-ethnic share, urban, state FE
## Section 3: Occupation — occscore, public-facing, Fermaglich hypotheses

library(data.table)
library(fixest)

INFILE <- "data/census_1930_regression_ready.csv"
if (!file.exists(INFILE)) stop("Run 12_prepare_1930_census.R first.")

dt <- fread(INFILE)
cat(sprintf("Loaded %s: %d rows\n\n", INFILE, nrow(dt)))

euro_origins <- c("Italy", "Greece", "Germany", "Poland",
                  "Hungary", "Austria", "Russia")


## josh and guy's spec
## we want occupation, density, state fixed effects, generation, urban (within county)

jg_model <- feols(americanized ~ i(work_origin, ref = "Italy") + own_share_pctl +
                      gen + urban + log(OCCSCORE) | STATEFIP,
                  
            data = dt[RACE != 2])



## ============================================================
## Section 1: Levels
## Americanization rates by origin, generation, and origin x gen
## (for comparison with SS-5 Figure 1 rates)
## ============================================================
cat("========================================\n")
cat("SECTION 1: LEVELS\n")
cat("========================================\n\n")

cat("=== Americanization rates by origin ===\n")
print(dt[, .(N = .N,
             pct_amer = round(100 * mean(americanized), 1)),
         by = work_origin][order(pct_amer)])

cat("\n=== By generation ===\n")
print(dt[, .(N = .N,
             pct_amer = round(100 * mean(americanized), 1)),
         by = gen][order(gen)])

cat("\n=== Origin x generation ===\n")
print(dcast(dt, work_origin ~ gen, value.var = "americanized",
            fun.aggregate = function(x) round(100 * mean(x), 1)))

## Gen 1 only — closest to SS-5 comparison
cat("\n=== Gen 1 only (for SS-5 comparison) ===\n")
print(dt[gen == "gen1", .(N = .N,
             pct_amer = round(100 * mean(americanized), 1)),
         by = work_origin][order(pct_amer)])

## ============================================================
## Section 2: Geography
## Co-ethnic concentration, urban/rural, state FE
## ============================================================
cat("\n\n========================================\n")
cat("SECTION 2: GEOGRAPHY\n")
cat("========================================\n\n")

dt_euro <- dt[work_origin %in% euro_origins]

## Model G1: Origin dummies only
g1 <- feols(americanized ~ i(work_origin, ref = "Italy"),
            data = dt_euro)

## Model G2: + generation, urban, SES
g2 <- feols(americanized ~ i(work_origin, ref = "Italy") +
                i(gen, ref = "gen1") + urban + log_occscore,
            data = dt_euro)

## Model G3: + state FE (absorbed)
g3 <- feols(americanized ~ i(work_origin, ref = "Italy") +
                i(gen, ref = "gen1") + urban + log_occscore |
                STATEFIP,
            data = dt_euro)

## Model G4: + county co-ethnic share (within-group percentile)
g4 <- feols(americanized ~ i(work_origin, ref = "Italy") +
                i(gen, ref = "gen1") + urban + log_occscore +
                own_share_pctl | STATEFIP,
            data = dt_euro)

## Model G5: + speaks English
g5 <- feols(americanized ~ i(work_origin, ref = "Italy") +
                i(gen, ref = "gen1") + urban + log_occscore +
                own_share_pctl + speaks_eng | STATEFIP,
            data = dt_euro)

cat("=== Geography models: European origins ===\n")
etable(g1, g2, g3, g4, g5,
       cluster = ~county_id,
       headers = c("G1", "G2", "G3", "G4", "G5"),
       fitstat = c("r2", "n"))

## Foreign-born only: years in US
dt_fb <- dt_euro[gen %in% c("gen1", "gen1.5") & !is.na(yrs_cat)]
g6 <- feols(americanized ~ i(work_origin, ref = "Italy") +
                i(yrs_cat, ref = "0-4") + urban + log_occscore +
                own_share_pctl + speaks_eng | STATEFIP,
            data = dt_fb)

cat("\n=== G6: Foreign-born, years in US ===\n")
etable(g6, cluster = ~county_id,
       headers = "G6", fitstat = c("r2", "n"))

## All origins: visible minority test
dt_all <- dt[work_origin %in% c(euro_origins, "China", "Japan")]
g7 <- feols(americanized ~ i(work_origin, ref = "Italy") +
                i(gen, ref = "gen1") + urban + log_occscore +
                own_share_pctl + visible_minority | STATEFIP,
            data = dt_all)

cat("\n=== G7: All origins, visible minority ===\n")
etable(g7, cluster = ~county_id,
       headers = "G7", fitstat = c("r2", "n"))

## ============================================================
## Section 3: Occupation
## General SES (occscore) and public-facing hypothesis
## ============================================================
cat("\n\n========================================\n")
cat("SECTION 3: OCCUPATION\n")
cat("========================================\n\n")

## Descriptive: americanization by occupation group
cat("=== Americanization by occupation group (European origins) ===\n")
print(dt_euro[!is.na(occ_group),
              .(N = .N,
                pct_amer = round(100 * mean(americanized), 1)),
              by = occ_group][order(-pct_amer)])

cat("\n=== Americanization by occupation group x origin ===\n")
print(dcast(dt_euro[!is.na(occ_group)],
            occ_group ~ work_origin,
            value.var = "americanized",
            fun.aggregate = function(x) round(100 * mean(x), 1)))

## Model O1: Baseline (same as G4)
o1 <- feols(americanized ~ i(work_origin, ref = "Italy") +
                i(gen, ref = "gen1") + urban + log_occscore +
                own_share_pctl | STATEFIP,
            data = dt_euro)

## Model O2: Replace log_occscore with occupation group dummies
o2 <- feols(americanized ~ i(work_origin, ref = "Italy") +
                i(gen, ref = "gen1") + urban +
                i(occ_group, ref = "laborer") +
                own_share_pctl | STATEFIP,
            data = dt_euro)

## Model O3: Public-facing indicator
o3 <- feols(americanized ~ i(work_origin, ref = "Italy") +
                i(gen, ref = "gen1") + urban + log_occscore +
                public_facing + own_share_pctl | STATEFIP,
            data = dt_euro)

## Model O4: Public-facing + occscore (both)
o4 <- feols(americanized ~ i(work_origin, ref = "Italy") +
                i(gen, ref = "gen1") + urban + log_occscore +
                public_facing + own_share_pctl + speaks_eng | STATEFIP,
            data = dt_euro)

cat("=== Occupation models ===\n")
etable(o1, o2, o3, o4,
       cluster = ~county_id,
       headers = c("O1:base", "O2:occ_grp", "O3:pub_face", "O4:full"),
       fitstat = c("r2", "n"))

## Model O5: Occupation group dummies — all origins including Asian
## (does public-facing matter more for visible minorities?)
o5 <- feols(americanized ~ i(work_origin, ref = "Italy") +
                i(gen, ref = "gen1") + urban + log_occscore +
                public_facing + own_share_pctl + visible_minority +
                public_facing:visible_minority | STATEFIP,
            data = dt_all)

cat("\n=== O5: Public-facing x visible minority interaction ===\n")
etable(o5, cluster = ~county_id,
       headers = "O5", fitstat = c("r2", "n"))

## ============================================================
## LaTeX tables
## ============================================================

## Nice variable labels for all tables
setFixest_dict(c(
    americanized           = "English-sounding name",
    "work_origin::Austria" = "Austria",
    "work_origin::Germany" = "Germany",
    "work_origin::Greece"  = "Greece",
    "work_origin::Hungary" = "Hungary",
    "work_origin::Poland"  = "Poland",
    "work_origin::Russia"  = "Russia",
    "work_origin::China"   = "China",
    "work_origin::Japan"   = "Japan",
    "gen::gen1.5"          = "Gen 1.5",
    "gen::gen2"            = "Gen 2",
    urban                  = "Urban",
    log_occscore           = "Log occ. score",
    own_share_pctl         = "Co-ethnic share (pctl)",
    speaks_eng             = "Speaks English",
    visible_minority       = "Visible minority",
    public_facing          = "Public-facing occ.",
    STATEFIP               = "State"
))

dir.create("tables", showWarnings = FALSE)

## Table S2: Geography models (G1-G5, G7)
etable(g1, g2, g3, g4, g5, g7,
       cluster = ~county_id,
       fitstat = c("r2", "n"),
       style.tex = style.tex("aer"),
       tex = TRUE,
       file = "tables/tab_geography.tex",
       replace = TRUE,
       title = "Name Americanization in the 1930 Census: Geography",
       label = "tab:geography",
       notes = c("Linear probability models. Outcome: indicator for English-sounding surname.",
                  "Reference origin: Italy. Reference generation: Gen 1.",
                  "Standard errors clustered by county."))

## Table S3: Years in US (G6)
etable(g6,
       cluster = ~county_id,
       fitstat = c("r2", "n"),
       style.tex = style.tex("aer"),
       tex = TRUE,
       file = "tables/tab_years_in_us.tex",
       replace = TRUE,
       title = "Name Americanization by Years in the United States (Foreign-Born Only)",
       label = "tab:years",
       notes = c("Linear probability model. Foreign-born European-origin male household heads only.",
                  "Reference category for years in US: 0--4 years.",
                  "Standard errors clustered by county."))

## Table S4: Occupation models (O1-O4, O5)
etable(o1, o3, o2, o5,
       cluster = ~county_id,
       fitstat = c("r2", "n"),
       style.tex = style.tex("aer"),
       tex = TRUE,
       file = "tables/tab_occupation.tex",
       replace = TRUE,
       title = "Name Americanization in the 1930 Census: Occupation",
       label = "tab:occupation",
       notes = c("Linear probability models. Outcome: indicator for English-sounding surname.",
                  "Reference origin: Italy. Reference generation: Gen 1.",
                  "Models (1)--(3): European origins only. Model (4): includes Chinese and Japanese origins.",
                  "Standard errors clustered by county."))

cat("\nLaTeX tables written to tables/\n")
