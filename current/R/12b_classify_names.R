## 12b_classify_names.R
## Classify census last names using pre-built ENI vectors and n-gram profiles.
##
## Input:  data/census_1930_filtered.rds   (from 12a)
##         data/ngram_profile_db.rds       (from 2b)
##         data/eni_vectors.rds            (from 2b)
## Output: data/census_1930_classified.rds

library(data.table)
library(textcat)

dt <- readRDS("data/census_1930_filtered.rds")
cat(sprintf("Loaded filtered census: %d rows\n", nrow(dt)))

full_db <- readRDS("data/ngram_profile_db.rds")
eni_vectors <- readRDS("data/eni_vectors.rds")
cat(sprintf("Loaded profiles for %d origins\n", length(eni_vectors)))

## ============================================================
## ENI + n-gram classification
## ============================================================

classify_origins <- unique(dt$work_origin)

dt[, eni := NA_real_]
dt[, eni_origin_hat := NA_character_]
dt[, ngram_origin_hat := NA_character_]

for (org in classify_origins) {
    cat("  ", org, "...")

    ## ENI lookup
    eni_vec <- eni_vectors[[org]]
    if (!is.null(eni_vec)) {
        dt[work_origin == org, eni := eni_vec[lname]]
        dt[work_origin == org, eni_origin_hat := ifelse(eni > 0.5,
                                                         "england_1851", org)]
    }

    ## N-gram classification
    this_db <- full_db[c("england_1851", org)]
    dt[work_origin == org, ngram_origin_hat := textcat(lname, p = this_db)]

    cat(" done\n")
}

## Hybrid: ENI where available, n-gram fallback
dt[, origin_tilde := ifelse(!is.na(eni), eni_origin_hat, ngram_origin_hat)]
dt[is.na(origin_tilde) | origin_tilde == "", origin_tilde := work_origin]

## Outcome
dt[, americanized := as.integer(origin_tilde == "england_1851")]

cat("\n=== Americanization rates by origin ===\n")
print(dt[, .(N = .N,
             pct_amer = round(100 * mean(americanized), 1)),
         by = work_origin][order(pct_amer)])

saveRDS(dt, "data/census_1930_classified.rds")
cat(sprintf("\nSaved: data/census_1930_classified.rds (%d rows)\n", nrow(dt)))
