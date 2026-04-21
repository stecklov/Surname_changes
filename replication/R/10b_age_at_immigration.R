## 10b_age_at_immigration.R
## Method 1 in Supplementary Section S2.1: share of foreign-born
## individuals who arrived in the U.S. before age 16, used to bound the
## 1.5x unobserved-changer multiplier as 1 / (1 - c).
##
## Threshold rationale: the Immigration Act of 1907 barred unaccompanied
## children under 16 from normal admission at Ellis Island, so under-16
## arrival is the era-appropriate "came with a parent/guardian" line.
## Rumbaut's 1.5-generation framework places ages 13-17 in the "1.25
## generation" precisely because adolescent migration was often solo
## (e.g., "birds of passage" teenage sons accompanying adult male kin).
##
## Input:  an IPUMS USA 1930 5% extract (DDI .xml + fixed-width .dat.gz)
##         under data/.  Any extract containing AGE, BPL, YRSUSA1, and
##         PERWT will do.  If no usable extract is present, the script
##         submits a minimal one via the IPUMS API (requires a free
##         IPUMS account and the IPUMS_API_KEY environment variable;
##         see https://developer.ipums.org/docs/v2/get-started/).
## Output: data/age_at_immigration.csv
##         console summary for the SI prose

library(data.table)
library(ipumsr)

## We need AGE, BPL, PERWT plus a way to derive year-of-immigration.
## IPUMS serves two equivalent variables: YRIMMIG (year of immigration,
## directly asked in 1930) and YRSUSA1 (years in the US = YEAR - YRIMMIG).
## The API only lets us request YRIMMIG for the 1930 sample; legacy
## extracts often have YRSUSA1 pre-computed.  Accept either and compute
## years-since-immigration downstream.
REQUEST_VARS <- c("AGE", "BPL", "YRIMMIG", "PERWT")
CORE_VARS    <- c("AGE", "BPL", "PERWT")

## ---- locate (or fetch) the IPUMS 1930 5% extract ----
find_usable_extract <- function() {
    xmls <- Sys.glob("data/usa_*.xml")
    for (xml in xmls) {
        dat <- sub("\\.xml$", ".dat.gz", xml)
        if (!file.exists(dat)) next
        ddi <- tryCatch(read_ipums_ddi(xml), error = function(e) NULL)
        if (is.null(ddi)) next
        vars <- ddi$var_info$var_name
        if (all(CORE_VARS %in% vars) &&
            ("YRIMMIG" %in% vars || "YRSUSA1" %in% vars))
            return(xml)
    }
    NA_character_
}

ddi_path <- find_usable_extract()

if (is.na(ddi_path)) {
    cat("No usable IPUMS 1930 5% extract found under data/. ",
        "Submitting one via the IPUMS API...\n", sep = "")
    if (Sys.getenv("IPUMS_API_KEY") == "") {
        stop("IPUMS_API_KEY is not set. Register a free IPUMS account, ",
             "generate an API key at https://account.ipums.org/api_keys, ",
             "and put IPUMS_API_KEY=... in ~/.Renviron (or set via ",
             "set_ipums_api_key()). Then re-run.")
    }
    ext <- define_extract_micro(
        collection  = "usa",
        description = "Name changes replication: 1930 age at immigration",
        samples     = "us1930b",
        variables   = REQUEST_VARS
    )
    ext <- submit_extract(ext)
    cat(sprintf("Submitted IPUMS extract %s; waiting for it to complete...\n",
                ext$number))
    ext <- wait_for_extract(ext)
    files <- download_extract(ext, download_dir = "data")
    ddi_path <- files[endsWith(files, ".xml")][1]
    cat(sprintf("Downloaded to %s\n", ddi_path))
}

ddi    <- read_ipums_ddi(ddi_path)
census <- as.data.table(read_ipums_micro(ddi, verbose = FALSE))
cat(sprintf("Loaded 1930 5%% extract (%s): %d rows\n",
            basename(ddi_path), nrow(census)))

## Harmonise: ensure a YRSUSA1 column exists.
if (!"YRSUSA1" %in% names(census)) {
    census[, YRSUSA1 := YEAR - YRIMMIG]
    census[YRIMMIG == 0, YRSUSA1 := 0]   # IPUMS codes "N/A" as 0
}

## Foreign-born: BPL >= 100 in IPUMS coding, YRSUSA1 > 0 gives a valid
## year of arrival. We do NOT filter on NATIVITY (which would exclude
## naturalized foreign-born); the SI claim is about all foreign-born
## who arrived in the U.S. as children.
##
## We deliberately do NOT condition on age-in-1930 or sex.  The target
## quantity c is a property of the age-at-arrival distribution of the
## immigrant population, not conditional on who is observed at any
## particular census date.  A "must be an adult in 1930" filter would
## mechanically drop currently-young child arrivals while keeping
## currently-young adult arrivals (impossible -- an adult who arrived
## last year is still an adult), biasing the child-arrival share down.
fb <- census[BPL >= 100 & YRSUSA1 > 0]
fb[, age_immig := AGE - YRSUSA1]
fb <- fb[age_immig >= 0 & age_immig <= 80]  # drop impossible values
cat(sprintf("Foreign-born with valid YRSUSA1: %d rows (weighted: %.2fM)\n",
            nrow(fb), sum(fb$PERWT) / 1e6))

pct_under16 <- function(d) 100 * sum(d$PERWT * (d$age_immig < 16)) / sum(d$PERWT)

## Pooled across ALL foreign-born (what SI claim refers to)
pooled_all <- fb[, .(
    N_rows  = .N,
    N_wtd   = sum(PERWT),
    pct_u16 = pct_under16(.SD)
)]
cat(sprintf("\nPooled (all foreign-born): N_rows = %s, N_wtd = %.2fM, %% < 16 = %.1f\n",
            format(pooled_all$N_rows, big.mark = ","),
            pooled_all$N_wtd / 1e6, pooled_all$pct_u16))

## By BPL → the 11 analysis origins (same mapping as 12a_load_census.R)
bpl_map <- c("434" = "Italy",   "453" = "Germany", "455" = "Poland",
             "465" = "Russia",  "450" = "Austria", "454" = "Hungary",
             "433" = "Greece",  "501" = "Japan",   "500" = "China",
             "600" = "Egypt",   "522" = "Iran")

fb[, origin := bpl_map[as.character(BPL)]]

by_origin <- fb[!is.na(origin), .(
    N_rows   = .N,
    N_wtd    = sum(PERWT),
    pct_u16  = 100 * sum(PERWT * (age_immig < 16)) / sum(PERWT)
), by = origin][order(pct_u16)]

cat("\nBy origin (11 analysis origins, person-weighted):\n")
print(by_origin)

## Pooled across the 11 analysis origins (narrower denominator, closer
## to the archival calc which excluded Mexican/Canadian/etc.)
pooled_11 <- fb[!is.na(origin), .(
    N_rows  = .N,
    N_wtd   = sum(PERWT),
    pct_u16 = pct_under16(.SD)
)]
cat(sprintf("Pooled (11 analysis origins):  N_rows = %s, N_wtd = %.2fM, %% < 16 = %.1f\n",
            format(pooled_11$N_rows, big.mark = ","),
            pooled_11$N_wtd / 1e6, pooled_11$pct_u16))

out <- rbind(
    data.table(origin = "(pooled, all FB)",
               N_rows = pooled_all$N_rows,
               N_wtd  = pooled_all$N_wtd,
               pct_u16 = pooled_all$pct_u16),
    data.table(origin = "(pooled, 11 origins)",
               N_rows = pooled_11$N_rows,
               N_wtd  = pooled_11$N_wtd,
               pct_u16 = pooled_11$pct_u16),
    by_origin
)
fwrite(out, "data/age_at_immigration.csv")
cat("\nWrote data/age_at_immigration.csv\n")

## Range across 11 analysis origins
cat(sprintf("\nRange across 11 origins: %.1f%% (%s) to %.1f%% (%s)\n",
            by_origin$pct_u16[1], by_origin$origin[1],
            by_origin$pct_u16[nrow(by_origin)],
            by_origin$origin[nrow(by_origin)]))

## Sensitivity: same pooled share at several neighboring thresholds
sens <- data.table(
    threshold = 14:18,
    pct = sapply(14:18, function(k)
        100 * sum(fb$PERWT * (fb$age_immig < k)) / sum(fb$PERWT))
)
cat("\nSensitivity (pooled, all foreign-born):\n")
print(sens)
