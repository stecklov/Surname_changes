## 01_prepare_data.R
## PURPOSE: build the analysis sample and its covariates from raw BUNMD.
## IN:      data/raw/bunmd_v2.csv, data/raw/oasdi_zip05_combined_new.csv
## OUT:     data/derived/analysis_sample.csv  (N = 172,939)
##          data/derived/funnel.csv           (sample-selection counts)
## NOTE:    ~90s, almost all of it the single fread of a 7 GB file.
##
## Two samples are built here. The denominator sample (n7, ~10.7M) includes
## natives and is used only to count origins within each 3-digit ZIP. The
## analysis sample (n10) is the subset from the 11 origins, and is what is
## written. Surname classification is in 02.

library(data.table)

source("code/functions.R")   # clean_last_names(), assign_origin(), division_of


## ============================================================
## 1. Read
## ============================================================

BUNMD_VARS <- c("ssn", "zip_residence", "lname", "byear",
                "socstate", "socstate_string", "sex",
                "bpl", "bpl_string",
                "father_lname", "mother_lname",
                "fname", "father_fname", "mother_fname",
                "race_first", "age_first_application")
BUNMD_CSV <- "./data/raw/bunmd_v2.csv"

if (!exists("bunmd"))   # skip the re-read when re-running interactively
    bunmd <- fread(BUNMD_CSV, select = BUNMD_VARS)

n0 <- nrow(bunmd)   # 49,337,827

## `bunmd` is not modified below; all work is on `d`, so no copy() is needed.


## ============================================================
## 2. Reduce to the sample
## ============================================================
## Filters are ordered cheapest-first for speed. They are all AND conditions,
## so the surviving sample does not depend on the order.
##
## n1 ... n10 record nrow(d) after each filter and are assembled into
## funnel.csv, the source for the sample-selection counts reported in the paper.

d <- bunmd[sex == 1]
n1 <- nrow(d)   # 25,769,568

## bpl and race_first are integer columns, so these are true NAs.
d <- d[!is.na(bpl) & !is.na(race_first)]
n2 <- nrow(d)   # 18,307,957

## Application year is not recorded; reconstruct from birth year and age.
d[, year_first_application := byear + age_first_application]
d <- d[year_first_application %in% 1936:1970]
n3 <- nrow(d)   # 15,182,059

## Residence ZIP recorded. Missing strings in BUNMD are "", never NA.
d <- d[zip_residence != ""]
n4 <- nrow(d)   # 11,096,763

## US residence, by 3-digit prefix. as.integer() warns on non-numeric prefixes
## (military and territorial codes are stored as "XX..."); the NAs it returns
## are dropped on the next line, so the warning is expected.
d[, zip3 := as.integer(substr(zip_residence, 1, 3))]
d <- d[!is.na(zip3) & zip3 >= 005]                # prefixes 000-004 do not exist
non_usa_zip3 <- c(6:9, 90:98, 340, 962:966, 969)  # PR, USVI, APO/FPO, Guam
d <- d[!(zip3 %in% non_usa_zip3)]
n5 <- nrow(d)   # 10,867,628

## Applied from one of the 50 states or DC. Territorial applicants have no
## census division, which the regression and Figure 2 both require.
d <- d[socstate_string %in% c(state.name, "District of Columbia")]
n6 <- nrow(d)   # 10,748,933

## Names recorded. Six string comparisons per row and the least selective test
## in the chain, so it runs last.
d <- d[lname != "" &
       father_lname != "" &
       mother_lname != "" &
       fname != "" &
       father_fname != "" &
       mother_fname != ""]
n7 <- nrow(d)   # 10,739,736 -- denominator sample for the ZIP shares

## Twelve passes including two regexes, so run after the filters above.
assign_origin(d)


## ============================================================
## 3. Co-ethnic share of the applicant's ZIP
## ============================================================
## From the denominator sample, before surname cleaning: neighbourhood
## composition should not depend on whether a resident's name can be classified.
##
##   n_zip3     everyone in the 3-digit ZIP
##   n_own      people of the applicant's own origin in that ZIP
##   own_share  n_own / n_zip3

shares.dt = d[, .(n_own = .N), by = .(zip3, origin)]
shares.dt[, n_zip3 := sum(n_own), by = zip3]   # across all origins
shares.dt[, own_share := n_own / n_zip3]

## Ranked within origin, and over ZIP-origin cells rather than over people: the
## regressor is a property of the neighbourhood, so each neighbourhood counts
## once. Values near 1 are the most co-ethnic ZIPs.
shares.dt[, own_share_percentile := rank(own_share, ties.method = 'average')/ .N, by = origin]

d = merge(x = d, y = shares.dt[, .(zip3, origin, own_share_percentile, own_share)],
          by = c("zip3", "origin"), all.x = TRUE)


## ============================================================
## 4. Reduce to the analysis sample
## ============================================================
## Natives and other origins are already inside the ZIP denominators above and
## are not needed again. Dropping them here means the surname cleaning runs on
## ~180k rows rather than ~10.7M.
d <- d[!is.na(origin)]
n8 <- nrow(d)   # 180,262

d[, lname := clean_last_names(lname)]
d[, father_lname := clean_last_names(father_lname)]
d[, mother_lname := clean_last_names(mother_lname)]

## All three surnames must survive cleaning. The mother's name is used only by
## the ROSS maternal adjustment in 06.
d <- d[!is.na(lname) &
       !is.na(father_lname) &
       !is.na(mother_lname)]
n9 <- nrow(d)   # 175,713

## Race exclusions, removing Americans abroad (servicemen, missionaries,
## expatriates) whose English surnames would otherwise register as the birth
## country's naming pattern. race_first: 1 = white, 2 = black.
d <- d[race_first != 2]
d <- d[!(origin == "China" & race_first == 1)]
d <- d[!(origin == "Japan" & race_first == 1)]
n10 <- nrow(d)   # 172,939 -- analysis sample


## ============================================================
## 5. The funnel
## ============================================================
## Stages follow the filter order above, which is chosen for speed. To present
## them in a different order, recompute rather than reorder the filters.
## n9 and n10 are both post-cleaning; n10 is the sample size to quote.

funnel <- data.table(
    stage = c("n0_raw",
              "n1_male",
              "n2_birthplace_and_race_recorded",
              "n3_app_year_1936_70",
              "n4_zip_recorded",
              "n5_us_zip3",
              "n6_socstate_50_plus_dc",
              "n7_names_nonempty",           # denominator for the ZIP shares
              "n8_one_of_11_origins",
              "n9_surnames_survive_cleaning",
              "n10_race_exclusions"),        # analysis sample
    n = c(n0, n1, n2, n3, n4, n5, n6, n7, n8, n9, n10))

funnel[, dropped      := c(NA_integer_, -diff(n))]
funnel[, pct_of_prev  := round(100 * n / shift(n), 2)]
funnel[, pct_of_raw   := round(100 * n / n0, 3)]

print(funnel)


## ============================================================
## 6. Remaining covariates
## ============================================================

## Whether the surname differs from the father's. Computed after cleaning, so
## "O'BRIEN" against "OBRIEN" is not a change. 02 splits this by name type.
d[, mismatch := father_lname != lname]

## Census division, the geographic fixed effect.
d[, census_division := division_of[socstate_string]]
d[census_division == "Middle Atlantic", census_division := "Mid-Atlantic"]

## Scrabble score of the father's surname: standard English letter values,
## summed. Proxy for the day-to-day cost of the name, the c term in the
## framework. Scored over unique names and matched back, for speed.
scrabble_points <- c(A=1, B=3, C=3, D=2, E=1, F=4, G=2, H=4, I=1, J=8,
                     K=5, L=1, M=3, N=1, O=1, P=3, Q=10, R=1, S=1, T=1,
                     U=1, V=4, W=4, X=8, Y=4, Z=10)

u <- unique(d$father_lname)
u_score <- vapply(strsplit(u, ""),
                  function(ch) sum(scrabble_points[ch], na.rm = TRUE),
                  numeric(1))
d[, father_lname_scrabble := u_score[match(father_lname, u)]]

## Application cohort in 5-year bins. cut() returns an ordered factor, which the
## regression and Figure 3 both need. It also returns NA outside its breaks, and
## an NA in a factor covariate makes feols drop those rows silently.
d[, app_bin5 := cut(year_first_application,
                    breaks = seq(1935, 1970, by = 5),
                    labels = c("1936-40", "1941-45", "1946-50", "1951-55",
                               "1956-60", "1961-65", "1966-70"),
                    right = TRUE, include.lowest = TRUE)]
stopifnot(!anyNA(d$app_bin5))

## Average monthly retirement benefit in the applicant's 5-digit ZIP, from the
## SSA OASDI 2005 release. Proxy for the local gain from passing, w' - w.
##
## The guard: zip_ben is retired_benefits / retired_number, so a ZIP with no
## retired beneficiaries gives Inf unless 00 has forced it to NA. is.na(Inf) is
## FALSE, so an Inf would pass every missing-value check and then rank as the
## highest benefit in the country.
oasdi <- fread("./data/raw/oasdi_zip05_combined_new.csv",
               select = c("zip", "zip_ben"))
oasdi <- oasdi[!is.na(zip)]
stopifnot(all(is.na(oasdi$zip_ben) | is.finite(oasdi$zip_ben)))
setnames(oasdi, "zip", "zip5")

d[, zip5 := as.integer(substr(zip_residence, 1, 5))]
d <- merge(d, oasdi, by = "zip5", all.x = TRUE)

## Unmatched are 1960s-70s ZIPs no longer in use by 2005.
cat(sprintf("zip_ben unmatched: %d of %d (%.1f%%)\n",
            sum(is.na(d$zip_ben)), nrow(d), 100 * mean(is.na(d$zip_ben))))

## zip_ben is not ranked here. Individual-level ranks are computed in 03, on the
## rows the model actually uses; own_share_percentile above is a property of
## neighbourhoods and does not move when rows are dropped.


## ============================================================
## 7. Write
## ============================================================

fwrite(d, "./data/derived/analysis_sample.csv")
fwrite(funnel, "./data/derived/funnel.csv")
