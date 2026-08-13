## 12_prepare_1930_census.R
## 1930 census: classify last names using ENI + n-gram hybrid
## (same method as 02_process_many_names.R), then build analysis variables.
##
## Input:  data/usa_00218.xml + .dat.gz (IPUMS 1930 5% with county)
##         data/many_countries_classified.csv (SS-5 father names for profiles)
##         data/all_texts.csv (England 1851 census surnames)
## Output: data/census_1930_regression_ready.csv

library(data.table)
library(textcat)
library(ipumsr)

OUTFILE <- "data/census_1930_regression_ready.csv"

## ============================================================
## Load and filter
## ============================================================

cat("Reading 1930 census (IPUMS 5% extract)...\n")
ddi <- read_ipums_ddi("data/usa_00218.xml")
census <- as.data.table(read_ipums_micro(ddi, verbose = FALSE))
cat(sprintf("Loaded: %d rows\n", nrow(census)))

## Male household heads only
census <- census[SEX == 1 & RELATE == 1]
cat(sprintf("Male household heads: %d rows\n", nrow(census)))

## ============================================================
## Map BPL codes to origin names
## ============================================================

bpl_map <- c(
    "434" = "Italy",    "453" = "Germany",  "455" = "Poland",
    "465" = "Russia",   "450" = "Austria",  "454" = "Hungary",
    "433" = "Greece",   "501" = "Japan",    "500" = "China",
    "600" = "Egypt",    "522" = "Iran"
)

census[, origin := bpl_map[as.character(BPL)]]
census[, f_origin := bpl_map[as.character(FBPL)]]

## Assign generation
census[, gen := NA_character_]
census[NATIVITY == 5 & YRSUSA1 > 0, age_immig := AGE - YRSUSA1]
census[NATIVITY == 5 & age_immig > 16, gen := "gen1"]
census[NATIVITY == 5 & age_immig <= 16, gen := "gen1.5"]
census[NATIVITY == 4 & !is.na(f_origin), gen := "gen2"]

## Working origin: own BPL for gen1/1.5, father's BPL for gen2
census[gen %in% c("gen1", "gen1.5"), work_origin := origin]
census[gen == "gen2", work_origin := f_origin]

## Keep only our origins
dt <- census[!is.na(work_origin) & !is.na(gen)]
cat(sprintf("After origin + generation filter: %d rows\n", nrow(dt)))
cat("\nOrigins retained:\n")
print(dt[, .N, by = work_origin][order(-N)])
cat("\nBy generation:\n")
print(dt[, .N, by = gen][order(gen)])

## ============================================================
## Clean names, matching 02_process_many_names.R but for IPUMS census fields
## Handles: JR./SR. with periods, parenthetical alt-names,
##   bracket notes, illegible-transcription ? marks, @ prefixes
## ============================================================

clean_last_names <- function(w) {
    w[w == "" | w == "UNK" | w == "UNKNOWN"] <- NA
    w <- sub("[(].*", "", w)
    w <- sub("[[].*", "", w)
    w <- gsub(" (JR|SR|II|III|IV|MD)[.]?$", "", w)
    w <- gsub("(JR|SR|II|III|IV|MD)[.]?$", "", w)
    w[!is.na(w) & grepl("[?]", gsub("^[?] *", "", w))] <- NA
    w <- gsub("^[?] *", "", w)
    w <- gsub("[^A-Z ]", "", w)
    w <- gsub(" ", "", w)
    w <- trimws(w)
    w[!is.na(w) & nchar(w) < 3] <- NA
    w
}

dt[, lname := clean_last_names(NAMELAST)]
dt <- dt[!is.na(lname)]
cat(sprintf("After name cleaning: %d rows\n", nrow(dt)))

## ============================================================
## Build n-gram profiles from SS-5 father names
## ============================================================

cat("\nLoading SS-5 classified data for profile building...\n")
ss5 <- fread("data/many_countries_classified.csv",
             select = c("father_lname", "origin"))

all_texts_eng <- fread("data/all_texts.csv")
eng_names <- clean_last_names(all_texts_eng[origin == "england_1851"]$lname)
eng_names <- eng_names[!is.na(eng_names)]

classify_origins <- unique(dt$work_origin)
cat("Building n-gram profiles for", length(classify_origins), "origins...\n")

profile_texts <- list()
profile_texts[["england_1851"]] <- paste(eng_names, collapse = " ")

for (org in classify_origins) {
    father_names <- ss5[origin == org]$father_lname
    father_names <- father_names[!is.na(father_names) & nchar(father_names) > 2]
    set.seed(42)
    if (length(father_names) > 10000) father_names <- sample(father_names, 10000)
    profile_texts[[org]] <- paste(father_names, collapse = " ")
}
full_db <- textcat_profile_db(unlist(profile_texts))

## ============================================================
## ENI + n-gram classification of census NAMELAST
## ============================================================

cat("\n=== ENI + n-gram classification ===\n")

eng_names_dt <- all_texts_eng[origin == "england_1851"]
eng_names_dt[, lname := clean_last_names(lname)]
eng_names_dt <- eng_names_dt[!is.na(lname)]

dt[, eni := NA_real_]
dt[, eni_origin_hat := NA_character_]
dt[, ngram_origin_hat := NA_character_]

for (org in classify_origins) {
    cat("  ", org, "...")

    org_father_names <- ss5[origin == org, .(lname = father_lname)]
    org_father_names <- org_father_names[!is.na(lname)]
    org_father_names[, origin := org]

    eni_pool <- rbind(eng_names_dt, org_father_names)
    eni_pool[, english := origin == "england_1851"]
    tt <- eni_pool[, table(lname, english)]
    N_eni <- rowSums(tt)
    ptt <- prop.table(tt, 2)
    eni_vec <- ptt[, "TRUE"] / (ptt[, "TRUE"] + ptt[, "FALSE"])
    eni_vec <- eni_vec[N_eni >= 5]

    dt[work_origin == org, eni := eni_vec[lname]]
    dt[work_origin == org, eni_origin_hat := ifelse(eni > 0.5,
                                                     "england_1851", org)]

    this_db <- full_db[c("england_1851", org)]
    dt[work_origin == org, ngram_origin_hat := textcat(lname, p = this_db)]

    cat(" done\n")
}

## Hybrid: ENI where available, n-gram fallback
dt[, origin_tilde := ifelse(!is.na(eni), eni_origin_hat, ngram_origin_hat)]
dt[is.na(origin_tilde) | origin_tilde == "", origin_tilde := work_origin]

## ============================================================
## Outcome
## ============================================================

dt[, americanized := as.integer(origin_tilde == "england_1851")]

cat("\n=== Americanization rates by origin ===\n")
print(dt[, .(N = .N,
             pct_amer = round(100 * mean(americanized), 1)),
         by = work_origin][order(pct_amer)])

cat("\n=== Americanization rates by generation ===\n")
print(dt[, .(N = .N,
             pct_amer = round(100 * mean(americanized), 1)),
         by = gen][order(gen)])

cat("\n=== Americanization by origin x generation ===\n")
print(dcast(dt, work_origin ~ gen, value.var = "americanized",
            fun.aggregate = function(x) round(100 * mean(x), 1)))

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

## Race (for passing probability p)
## IPUMS: 1=White, 2=Black, 3=Amer Indian, 4=Chinese, 5=Japanese, 6=Other Asian
dt[, visible_minority := as.integer(RACE >= 4)]

## County identifier
dt[, county_id := STATEFIP * 1000 + COUNTYICP]

## Co-ethnic share: fraction of ALL male HH heads in county from same origin
## Denominator uses full census (before origin filter), not just our sample
census[, county_id := STATEFIP * 1000 + COUNTYICP]
county_pop <- census[, .(n_county_all = .N), by = county_id]
dt <- merge(dt, county_pop, by = "county_id", all.x = TRUE)
dt[, n_own_county := .N, by = .(county_id, work_origin)]
dt[, own_share := n_own_county / n_county_all]

## Foreign-born share of county (all foreign-born, not just our origins)
fb_county <- census[NATIVITY == 5, .(n_fb_county = .N), by = county_id]
dt <- merge(dt, fb_county, by = "county_id", all.x = TRUE)
dt[is.na(n_fb_county), n_fb_county := 0L]
dt[, fb_share := n_fb_county / n_county_all]

## Black share of county (RACE == 2)
black_county <- census[RACE == 2, .(n_black_county = .N), by = county_id]
dt <- merge(dt, black_county, by = "county_id", all.x = TRUE)
dt[is.na(n_black_county), n_black_county := 0L]
dt[, county_share_black := n_black_county / n_county_all]

## Percentile ranks (within-group for co-ethnic, pooled for county-level)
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

## Broad occupation groups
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

## Public-facing occupations (Fermaglich hypothesis: customer-facing
## work creates stronger incentives to anglicize)
dt[, public_facing := as.integer(occ_group %in%
       c("sales", "clerical", "professional", "manager_proprietor"))]

cat("\n=== Occupation distribution ===\n")
print(dt[, .N, by = occ_group][order(-N)])
cat(sprintf("\nPublic-facing: %d (%.1f%%)\n",
            sum(dt$public_facing, na.rm = TRUE),
            100 * mean(dt$public_facing, na.rm = TRUE)))

## ============================================================
## Save
## ============================================================

keep_cols <- c("county_id", "work_origin", "gen", "lname",
               "americanized", "urban", "log_occscore", "occscore_pctl", "speaks_eng",
               "literate", "visible_minority", "own_share", "own_share_pctl",
               "fb_share", "STATEFIP", "COUNTYICP", "AGE", "YRSUSA1",
               "OCCSCORE", "OCC1950", "SEI", "RACE", "BPL", "FBPL",
               "NATIVITY", "SPEAKENG", "LIT",
               "n_county_all", "n_own_county", "n_fb_county",
               "n_black_county", "county_share_black",
               "fb_share_pctl", "black_share_pctl",
               "yrs_cat", "occ_group", "public_facing")
fwrite(dt[, ..keep_cols], OUTFILE)
cat(sprintf("\nSaved: %s (%d rows, %d cols)\n", OUTFILE, nrow(dt), length(keep_cols)))
