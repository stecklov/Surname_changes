## 12a_load_census.R
## Load IPUMS 1930 5% extract, filter to male HH heads,
## map origins/generations, clean names.
##
## Input:  data/usa_00218.xml + .dat.gz
## Output: data/census_1930_filtered.rds  (study sample with clean names)
##         data/census_1930_all_hh.rds    (all male HH heads, for county denominators)

library(data.table)
library(ipumsr)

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

## County identifier (needed for denominators later)
census[, county_id := STATEFIP * 1000 + COUNTYICP]

## Save all male HH heads (for county denominators in 12c)
saveRDS(census[, .(county_id, STATEFIP, COUNTYICP, RACE, NATIVITY)],
        "data/census_1930_all_hh.rds")
cat(sprintf("Saved all male HH heads: data/census_1930_all_hh.rds (%d rows)\n",
            nrow(census)))

## ============================================================
## Filter to study sample and clean names
## ============================================================

dt <- census[!is.na(work_origin) & !is.na(gen)]
cat(sprintf("After origin + generation filter: %d rows\n", nrow(dt)))
cat("\nOrigins retained:\n")
print(dt[, .N, by = work_origin][order(-N)])
cat("\nBy generation:\n")
print(dt[, .N, by = gen][order(gen)])

## Clean names (adapted for IPUMS census data)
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

saveRDS(dt, "data/census_1930_filtered.rds")
cat(sprintf("Saved: data/census_1930_filtered.rds (%d rows)\n", nrow(dt)))
