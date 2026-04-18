## 12c_build_covariates.R
## Build regression covariates from classified census data.
## This is the fast script you re-run when adding variables.
##
## Input:  data/census_1930_classified.rds  (from 12b)
##         data/census_1930_all_hh.rds      (from 12a, for county denominators)
## Output: data/census_1930_regression_ready.csv

library(data.table)

dt <- readRDS("data/census_1930_classified.rds")
all_hh <- readRDS("data/census_1930_all_hh.rds")
cat(sprintf("Loaded classified census: %d rows\n", nrow(dt)))
cat(sprintf("Loaded all male HH heads: %d rows (for denominators)\n", nrow(all_hh)))

## ============================================================
## Covariates
## ============================================================

## Urban
dt[, urban := as.integer(URBAN == 2)]

## Log occupational income
dt[OCCSCORE > 0, log_occscore := log(OCCSCORE)]

## Occupational score percentile rank
dt[, occscore_pctl := rank(OCCSCORE, ties.method = "average") / .N]

## Speaks English (IPUMS 1930: 1=N/A, 2=Yes, 3=No)
dt[, speaks_eng := as.integer(SPEAKENG == 2)]

## Literate (IPUMS 1930: 4=literate, 3=illiterate, others=NA)
dt[, literate := as.integer(LIT == 4)]

## Race
## IPUMS: 1=White, 2=Black, 3=Amer Indian, 4=Chinese, 5=Japanese, 6=Other Asian
dt[, visible_minority := as.integer(RACE >= 4)]

## County identifier
dt[, county_id := STATEFIP * 1000 + COUNTYICP]

## ============================================================
## County-level shares (denominator = all male HH heads)
## ============================================================

county_pop <- all_hh[, .(n_county_all = .N), by = county_id]
dt <- merge(dt, county_pop, by = "county_id", all.x = TRUE)

## Co-ethnic share
dt[, n_own_county := .N, by = .(county_id, work_origin)]
dt[, own_share := n_own_county / n_county_all]

## Foreign-born share
fb_county <- all_hh[NATIVITY == 5, .(n_fb_county = .N), by = county_id]
dt <- merge(dt, fb_county, by = "county_id", all.x = TRUE)
dt[is.na(n_fb_county), n_fb_county := 0L]
dt[, fb_share := n_fb_county / n_county_all]

## Black share (RACE == 2)
black_county <- all_hh[RACE == 2, .(n_black_county = .N), by = county_id]
dt <- merge(dt, black_county, by = "county_id", all.x = TRUE)
dt[is.na(n_black_county), n_black_county := 0L]
dt[, county_share_black := n_black_county / n_county_all]

## Percentile ranks
dt[, own_share_pctl := rank(own_share, ties.method = "average") / .N,
   by = work_origin]
dt[, fb_share_pctl := rank(fb_share, ties.method = "average") / .N]
dt[, black_share_pctl := rank(county_share_black, ties.method = "average") / .N]

## Years in US categories (foreign-born only)
dt[gen %in% c("gen1", "gen1.5") & YRSUSA1 > 0,
   yrs_cat := cut(YRSUSA1, breaks = c(0, 4, 9, 19, Inf),
                   labels = c("0-4", "5-9", "10-19", "20+"),
                   right = TRUE)]

## ============================================================
## Occupation categories (OCC1950 codes)
## ============================================================

dt[, occ_group := NA_character_]
dt[OCC1950 >= 0   & OCC1950 <= 99,  occ_group := "professional"]
dt[OCC1950 >= 100 & OCC1950 <= 123, occ_group := "farmer"]
dt[OCC1950 >= 200 & OCC1950 <= 290, occ_group := "manager_proprietor"]
dt[OCC1950 >= 300 & OCC1950 <= 390, occ_group := "clerical"]
dt[OCC1950 >= 400 & OCC1950 <= 490, occ_group := "sales"]
dt[OCC1950 >= 500 & OCC1950 <= 595, occ_group := "craftsman"]
dt[OCC1950 >= 600 & OCC1950 <= 690, occ_group := "operative"]
dt[OCC1950 >= 700 & OCC1950 <= 790, occ_group := "service"]
dt[OCC1950 >= 800 & OCC1950 <= 840, occ_group := "farm_laborer"]
dt[OCC1950 >= 900 & OCC1950 <= 970, occ_group := "laborer"]

## Public-facing occupations (Fermaglich hypothesis)
dt[, public_facing := as.integer(occ_group %in%
       c("sales", "clerical", "professional", "manager_proprietor"))]

cat("\n=== Occupation distribution ===\n")
print(dt[, .N, by = occ_group][order(-N)])

## ============================================================
## Save
## ============================================================

keep_cols <- c("county_id", "work_origin", "gen", "lname",
               "americanized", "urban", "log_occscore", "occscore_pctl",
               "speaks_eng", "literate", "visible_minority",
               "own_share", "own_share_pctl",
               "fb_share", "fb_share_pctl",
               "county_share_black", "black_share_pctl",
               "STATEFIP", "COUNTYICP", "AGE", "YRSUSA1",
               "OCCSCORE", "OCC1950", "SEI", "RACE", "BPL", "FBPL",
               "NATIVITY", "SPEAKENG", "LIT",
               "n_county_all", "n_own_county", "n_fb_county", "n_black_county",
               "yrs_cat", "occ_group", "public_facing")
OUTFILE <- "data/census_1930_regression_ready.csv"
fwrite(dt[, ..keep_cols], OUTFILE)
cat(sprintf("\nSaved: %s (%d rows, %d cols)\n", OUTFILE, nrow(dt), length(keep_cols)))
