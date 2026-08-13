## 02b_save_profiles.R
## Build and save n-gram profile DB and ENI vectors from SS-5 father names.
## These are reused by census classification (12b) so they don't need
## to be rebuilt every time.
##
## Input:  data/many_countries_classified.csv (SS-5 classified names)
##         data/all_texts.csv (England 1851 census surnames)
## Output: data/ngram_profile_db.rds
##         data/eni_vectors.rds

library(data.table)
library(textcat)

cat("Loading SS-5 classified data...\n")
dt <- fread("data/many_countries_classified.csv",
            select = c("father_lname", "origin", "lname"))

all_texts_eng <- fread("data/all_texts.csv")
eng_names <- all_texts_eng[origin == "england_1851"]$lname
eng_names <- eng_names[!is.na(eng_names) & nchar(eng_names) > 1]

classify_origins <- dt[origin != "Ireland", unique(origin)]
cat("Building n-gram profiles for", length(classify_origins), "origins...\n")

## ============================================================
## N-gram profiles
## ============================================================

profile_texts <- list()
profile_texts[["england_1851"]] <- paste(eng_names, collapse = " ")

for (org in classify_origins) {
    father_names <- dt[origin == org]$father_lname
    father_names <- father_names[!is.na(father_names) & nchar(father_names) > 1]
    set.seed(42)
    if (length(father_names) > 10000) father_names <- sample(father_names, 10000)
    profile_texts[[org]] <- paste(father_names, collapse = " ")
}
full_db <- textcat_profile_db(unlist(profile_texts))

saveRDS(full_db, "data/ngram_profile_db.rds")
cat("Saved: data/ngram_profile_db.rds\n")

## ============================================================
## ENI vectors (name -> P(English) for each origin)
## ============================================================

eng_names_dt <- all_texts_eng[origin == "england_1851"]

eni_vectors <- list()
for (org in classify_origins) {
    cat("  ENI:", org, "\n")

    org_father_names <- dt[origin == org, .(lname = father_lname)]
    org_father_names <- org_father_names[!is.na(lname)]
    org_father_names[, origin := org]

    eni_pool <- rbind(eng_names_dt, org_father_names)
    eni_pool[, english := origin == "england_1851"]
    tt <- eni_pool[, table(lname, english)]
    N_eni <- rowSums(tt)
    ptt <- prop.table(tt, 2)
    eni_vec <- ptt[, "TRUE"] / (ptt[, "TRUE"] + ptt[, "FALSE"])
    eni_vec <- eni_vec[N_eni >= 5]

    eni_vectors[[org]] <- eni_vec
}

saveRDS(eni_vectors, "data/eni_vectors.rds")
cat("Saved: data/eni_vectors.rds\n")
cat(sprintf("Origins: %s\n", paste(names(eni_vectors), collapse = ", ")))
