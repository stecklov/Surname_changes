## 01_prepare_data.R -- assemble the analysis sample and its covariates.
##
## Reads   data/raw/bunmd_v2.csv                  BUNMD v2, 49.3M SSA records
##         data/raw/oasdi_zip05_combined_new.csv  SSA benefits by 5-digit ZIP, 2005
## Writes  data/derived/analysis_sample.csv       one row per applicant, N = 172,939
##         data/derived/funnel.csv                sample-selection counts (SI Table S1)
##
## Runtime is dominated by the one fread() of a 7 GB file; everything after it
## is seconds.
##
## Surname classification is NOT here. This script only builds the sample and
## the right-hand-side variables; the n-gram profiles, the English/ethnic call
## and change_type are in 02_classify_names.R.
##
## TWO SAMPLES come out of this script, and keeping them apart is the one thing
## a replicator has to watch:
##
##   DENOMINATOR (n7, ~10.7M)  every man passing the basic screens, natives
##     included. Used only to count how many people of each origin live in each
##     3-digit ZIP. Never analysed directly.
##
##   ANALYSIS (n10, 172,939)   those men restricted to the 11 immigrant origins,
##     after surname cleaning and the race exclusions. This is what gets written.

library(data.table)

source("code/functions.R")   ## clean_last_names(), ORIGINS


## ============================================================
## 1. Read the raw data
## ============================================================
## 13 columns via fread(select=). Reading all columns, or reading the file more
## than once, is most of the runtime.

BUNMD_VARS <- c("ssn", "zip_residence", "lname", "byear",
                "socstate", "socstate_string", "sex",
                "bpl", "bpl_string",
                "father_lname", "mother_lname",
                "fname", "father_fname", "mother_fname",
                "race_first", "age_first_application")
BUNMD_CSV <- "./data/raw/bunmd_v2.csv"

if (!exists("bunmd"))   ## skip the 7 GB re-read when re-running interactively
    bunmd <- fread(BUNMD_CSV, select = BUNMD_VARS)

n0 <- nrow(bunmd)   ## raw BUNMD

## No copy() needed: nothing below modifies `bunmd`. All work happens on `d`,
## and the first subset below already allocates a fresh table. copy() here would
## duplicate a multi-GB object for nothing.


## ============================================================
## 2. Reduce to the sample
## ============================================================
## Filters run cheapest-and-most-selective first, so each later test sees fewer
## rows. They are all AND conditions, so the surviving sample is identical in
## any order -- only the run time changes.
##
## n1 ... n10 each store nrow(d) after one filter. They are assembled into
## funnel.csv at the end, which is the source for every sample-selection count
## reported in the text and SI Table S1, so no count in the paper is typed by
## hand.

## assign_origin() is in functions.R, because 04 rebuilds the same birthplace
## groups from raw BUNMD to count who was excluded and why.

## men only: drops 48% for the price of one integer comparison
d <- bunmd[sex == 1]
n1 <- nrow(d)

## birthplace and race are integer columns, so these are true NAs
d <- d[!is.na(bpl) & !is.na(race_first)]
n2 <- nrow(d)

## first SS-5 filed 1936-1970. The application year is not recorded; reconstruct
## it from birth year plus age at application.
d[, year_first_application := byear + age_first_application]
d <- d[year_first_application %in% 1936:1970]
n3 <- nrow(d)

## a residence ZIP has to be recorded at all. Missing strings in BUNMD are "",
## never NA. Distinct from the next filter: no ZIP here, a non-US ZIP there.
d <- d[zip_residence != ""]
n4 <- nrow(d)

## US residence, by 3-digit ZIP prefix. as.integer() warns on the non-numeric
## prefixes (military and territorial codes are stored as "XX..."); the NAs it
## produces are exactly what the next line drops, so the warning is expected.
d[, zip3 := as.integer(substr(zip_residence, 1, 3))]
d <- d[!is.na(zip3) & zip3 >= 005]                ## prefixes 000-004 do not exist
non_usa_zip3 <- c(6:9, 90:98, 340, 962:966, 969)  ## PR, USVI, APO/FPO, Guam
d <- d[!(zip3 %in% non_usa_zip3)]
n5 <- nrow(d)

## applied for the SSN from one of the 50 states or DC. Territorial applicants
## (~107) have no census division, which the regression and Figure 2 both need.
d <- d[socstate_string %in% c(state.name, "District of Columbia")]
n6 <- nrow(d)

## names recorded. Least selective test in the chain and six string comparisons
## per row, so it goes last rather than running on 25M rows.
d <- d[lname != "" &
       father_lname != "" &
       mother_lname != "" &
       fname != "" &
       father_fname != "" &
       mother_fname != ""]
n7 <- nrow(d)   ## DENOMINATOR SAMPLE, used for the zip3 shares below

## origin last of all: twelve passes including two regexes, so run it on the
## ~10.7M survivors rather than all 49.3M. Nothing above needs it.
assign_origin(d)


## ============================================================
## 3. Co-ethnic share of the applicant's ZIP
## ============================================================
## Built from the DENOMINATOR sample, and deliberately before any surname
## cleaning: neighbourhood composition should not depend on whether we can
## classify a given resident's name.
##
##   n_zip3     everyone in the 3-digit ZIP
##   n_own      people of the applicant's own origin in that ZIP
##   own_share  n_own / n_zip3

shares.dt = d[, .(n_own = .N), by = .(zip3, origin)]
shares.dt[, n_zip3 := sum(n_own), by = zip3]   ## sums across all origins
shares.dt[, own_share := n_own / n_zip3]

## Rank within origin, so an Italian is ranked against Italian neighbourhoods
## rather than against the whole country. Ranked over ZIP-origin cells, not over
## people: the regressor is a property of the neighbourhood, so each
## neighbourhood counts once. Values near 1 are the most co-ethnic ZIPs.
shares.dt[, own_share_percentile := rank(own_share, ties.method = 'average')/ .N, by = origin]

d = merge(x = d, y = shares.dt[, .(zip3, origin, own_share_percentile, own_share)],
          by = c("zip3", "origin"), all.x = TRUE)


## ============================================================
## 4. Reduce to the analysis sample
## ============================================================
## The natives and other-origin records have done their job -- they are inside
## the zip3 denominators computed above -- and nothing downstream needs them.
## Dropping them here means the surname cleaning (15 regex passes over three
## columns) runs on ~180k rows instead of ~10.7M.
d <- d[!is.na(origin)]
n8 <- nrow(d)

## Surname cleaning, applied identically to the applicant's, his father's and
## his mother's name. Defined in functions.R because 02 cleans the England
## corpus with the same rules. One length rule, applied once, in one place.
d[, lname := clean_last_names(lname)]
d[, father_lname := clean_last_names(father_lname)]
d[, mother_lname := clean_last_names(mother_lname)]

## All three names must survive cleaning. Requiring the MOTHER's name costs
## 2,598 records and only the SI maternal-name check uses it -- an open decision
## on whether that belongs in the main sample.
d <- d[!is.na(lname) &
       !is.na(father_lname) &
       !is.na(mother_lname)]
n9 <- nrow(d)

## Race exclusions. These remove Americans abroad -- servicemen, missionaries,
## expatriates -- whose English surnames would otherwise register as their
## birth country's naming pattern and inflate that origin's change rate.
## race_first: 1 = white, 2 = black.
d <- d[race_first != 2]                          ## drop blacks, every origin
d <- d[!(origin == "China" & race_first == 1)]   ## drop whites born in China
d <- d[!(origin == "Japan" & race_first == 1)]   ## drop whites born in Japan
n10 <- nrow(d)   ## ANALYSIS SAMPLE


## ============================================================
## 5. The funnel
## ============================================================
## Stages are in the order the filters are applied above, which is chosen for
## speed. The sample is the same in any order, so if the paper wants the stages
## presented differently, recompute them separately rather than reordering the
## filters.
##
## Note that n9 is the sample size to quote: it is post-cleaning, so it matches
## what the regressions estimate on. Reporting a pre-cleaning count in the SI
## and a post-cleaning count in the text reads as an inconsistency.

funnel <- data.table(
    stage = c("n0_raw",
              "n1_male",
              "n2_birthplace_and_race_recorded",
              "n3_app_year_1936_70",
              "n4_zip_recorded",
              "n5_us_zip3",
              "n6_socstate_50_plus_dc",
              "n7_names_nonempty",           ## <- denominator for the zip3 shares
              "n8_one_of_11_origins",
              "n9_surnames_survive_cleaning",
              "n10_race_exclusions"),        ## <- analysis sample
    n = c(n0, n1, n2, n3, n4, n5, n6, n7, n8, n9, n10))

funnel[, dropped      := c(NA_integer_, -diff(n))]
funnel[, pct_of_prev  := round(100 * n / shift(n), 2)]
funnel[, pct_of_raw   := round(100 * n / n0, 3)]

print(funnel)


## ============================================================
## 6. Remaining covariates
## ============================================================

## Did the applicant's surname differ from his father's? The outcome in 02 is a
## refinement of this: mismatch says a change happened, the classifier says
## what kind. Computed after cleaning, so "O'BRIEN" vs "OBRIEN" is not a change.
d[, mismatch := father_lname != lname]

## Census division, the geographic fixed effect. division_of comes from
## functions.R, because 03 colours the map by the same divisions. Base R calls
## the NY/NJ/PA division "Middle Atlantic"; the paper calls it "Mid-Atlantic".
d[, census_division := division_of[socstate_string]]
d[census_division == "Middle Atlantic", census_division := "Mid-Atlantic"]

## Scrabble score of the father's surname: standard English letter values,
## summed. Proxy for how awkward the name is to spell and say day to day -- the
## cost term c in the framework. Scored over unique names and matched back,
## since strsplit() on 173k strings is far slower than on 40k.
scrabble_points <- c(A=1, B=3, C=3, D=2, E=1, F=4, G=2, H=4, I=1, J=8,
                     K=5, L=1, M=3, N=1, O=1, P=3, Q=10, R=1, S=1, T=1,
                     U=1, V=4, W=4, X=8, Y=4, Z=10)

u <- unique(d$father_lname)
u_score <- vapply(strsplit(u, ""),
                  function(ch) sum(scrabble_points[ch], na.rm = TRUE),
                  numeric(1))
d[, father_lname_scrabble := u_score[match(father_lname, u)]]

## Application cohort in 5-year bins, a factor in the regression and the x-axis
## of Figure 3, so the levels must come out chronological -- cut() gives that.
## The stopifnot matters: cut() returns NA outside its breaks, and an NA in a
## factor covariate makes feols drop those rows without saying so.
d[, app_bin5 := cut(year_first_application,
                    breaks = seq(1935, 1970, by = 5),
                    labels = c("1936-40", "1941-45", "1946-50", "1951-55",
                               "1956-60", "1961-65", "1966-70"),
                    right = TRUE, include.lowest = TRUE)]
stopifnot(!anyNA(d$app_bin5))   ## every year 1936-1970 must land in a bin

## Local benefit level: average monthly retirement benefit in the applicant's
## 5-digit ZIP, from the SSA OASDI 2005 release. Stands in for what there was to
## gain locally -- the w' - w term in the framework.
##
## The guard is worth the line. zip_ben is retired_benefits / retired_number,
## and a handful of ZIPs have no retired beneficiaries, so a bad rebuild of this
## file yields Inf rather than NA. is.na(Inf) is FALSE, so an Inf clears every
## missing-value check and then ranks as the highest benefit in the country.
oasdi <- fread("./data/raw/oasdi_zip05_combined_new.csv",
               select = c("zip", "zip_ben"))
oasdi <- oasdi[!is.na(zip)]
stopifnot(all(is.na(oasdi$zip_ben) | is.finite(oasdi$zip_ben)))
setnames(oasdi, "zip", "zip5")

d[, zip5 := as.integer(substr(zip_residence, 1, 5))]
d <- merge(d, oasdi, by = "zip5", all.x = TRUE)

## ~0.4% unmatched: 1960s-70s ZIPs that no longer existed by 2005.
cat(sprintf("zip_ben unmatched: %d of %d (%.1f%%)\n",
            sum(is.na(d$zip_ben)), nrow(d), 100 * mean(is.na(d$zip_ben))))

## NOT ranked here. own_share_percentile above is a property of neighbourhoods,
## so it is fixed once the ZIP counts are known. zip_ben and any other
## individual-level rank belong in the script that estimates the model, on
## whatever rows actually enter it -- a rank computed before rows are dropped is
## a rank of a different population.


## ============================================================
## 7. Write
## ============================================================

fwrite(d, "./data/derived/analysis_sample.csv")
fwrite(funnel, "./data/derived/funnel.csv")
