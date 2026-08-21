## 02_classify_names.R
## PURPOSE: classify each surname as English or ethnic, and assign a change type.
## IN:      data/derived/analysis_sample.csv, data/raw/ipumsi_*.xml
## OUT:     data/derived/classified_sample.csv
##          data/derived/english_reference.csv  (cleaned English corpus)
##          data/derived/bsi_by_origin.rds      (BSI, per origin)
##          data/derived/ngram_profiles.rds     (n-gram profiles)
## NOTE:    ~30s. No random draws, so no seed.
##
## Two instruments decide whether a surname looks like the applicant's
## birthplace or like England: the British Surname Index (BSI), a frequency
## lookup, where the name is common enough to count, and a character n-gram
## model where it is not. BSI takes precedence.
##
## "BSI" is the paper's term (SI Section S2); earlier drafts called it the ENI.

library(data.table)
library(textcat)
library(ipumsr)

source("code/functions.R")   # clean_last_names(), classify_surnames(), ORIGINS

BSI_MIN_BEARERS <- 5     # pooled occurrences needed before BSI scores a surname
BSI_CUTOFF      <- 0.5   # above this BSI value a surname classifies as English

d <- fread("data/derived/analysis_sample.csv")
stopifnot(setequal(ORIGINS, unique(d$origin)))

## Loop variables are named `this_origin`, not `origin`: inside a d[...] call
## data.table resolves `origin` to the column, giving a vector of 172,939 values
## rather than one country.


## ============================================================
## 1. English reference corpus, IPUMS GB 1851
## ============================================================
## Household heads only, so a family contributes one surname. Cleaned with the
## same function the sample was cleaned with, so the two are comparable.
## Rebuilt each run rather than cached, since it depends on clean_last_names().
## The CSV is written for the SI scripts, not for this one.

gb1851 <- as.data.table(read_ipums_micro(
    read_ipums_ddi(Sys.glob("data/raw/ipumsi_*.xml")[1]), verbose = FALSE))
heads  <- gb1851[as.integer(RELATE) == 1]

english_surnames <- clean_last_names(as.character(heads$NAMELAST))
english_surnames <- english_surnames[!is.na(english_surnames)]

cat(sprintf("GB 1851: %d persons, %d heads, %d usable surnames\n",
            nrow(gb1851), nrow(heads), length(english_surnames)))

fwrite(data.table(lname = english_surnames), "data/derived/english_reference.csv")
rm(gb1851, heads)


## ============================================================
## 2. Origin profiles, from fathers' surnames
## ============================================================
## Fathers' names are pre-migration: recorded on the son's card, before any
## change made in the US. Every name is used, with repeats, so a surname many
## men carry weights the profile more than a rare one.

profile_surnames <- list(england_1851 = english_surnames)
for (this_origin in ORIGINS) {
    profile_surnames[[this_origin]] <- d[origin == this_origin, father_lname]
}


## ============================================================
## 3. Remove English overlap from the origin profiles
## ============================================================
## Drops surnames also present in the England corpus, so a German SMITH does not
## train the model that SMITH looks German. The England profile is left as is.
##
## n-gram profiles only. BSI in section 4 is a ratio of English to origin
## frequencies; removing the shared names would force it to 0 or 1 and reduce it
## to "is this name in the 1851 list".

english_surname_set <- unique(english_surnames)
for (this_origin in ORIGINS) {
    before <- profile_surnames[[this_origin]]
    kept   <- before[!(before %in% english_surname_set)]
    cat(sprintf("  %-8s profile: dropped %6d of %6d names as English\n",
                this_origin, length(before) - length(kept), length(before)))
    profile_surnames[[this_origin]] <- kept
}

## textcat wants one space-separated string per profile.
ngram_profiles <- textcat_profile_db(
    vapply(profile_surnames, function(v) paste(v, collapse = " "), character(1)))


## ============================================================
## 4. British Surname Index, per origin
## ============================================================
## Pools the English corpus with one origin's father surnames and takes, for each
## surname, the share of bearers who are English:
##
##     BSI = p_english / (p_english + p_origin)
##
## Proportions rather than counts, because the corpora differ in size. Returns a
## named vector, 0 (no English bearers) to 1 (only English bearers). Surnames
## below BSI_MIN_BEARERS are omitted and fall through to the n-gram.

build_bsi <- function(origin_surnames) {
    pool <- data.table(
        lname   = c(english_surnames, origin_surnames),
        english = c(rep(TRUE,  length(english_surnames)),
                    rep(FALSE, length(origin_surnames))))

    bearers <- pool[, .(n_english = sum(english),
                        n_origin  = sum(!english)), by = lname]
    bearers <- bearers[n_english + n_origin >= BSI_MIN_BEARERS]

    p_english <- bearers$n_english / length(english_surnames)
    p_origin  <- bearers$n_origin  / length(origin_surnames)

    setNames(p_english / (p_english + p_origin), bearers$lname)
}

bsi_by_origin <- list()
for (this_origin in ORIGINS) {
    bsi_by_origin[[this_origin]] <- build_bsi(d[origin == this_origin, father_lname])
}

saveRDS(bsi_by_origin, "data/derived/bsi_by_origin.rds")


## ============================================================
## 5. Classify the son's surname
## ============================================================
## classify_surnames() is in functions.R; 04 reloads both instruments from disk
## to score held-back records with the same fitted classifier.

saveRDS(ngram_profiles, "data/derived/ngram_profiles.rds")

classify <- function(surnames, this_origin)
    classify_surnames(surnames, this_origin, ngram_profiles, bsi_by_origin,
                      bsi_cutoff = BSI_CUTOFF)

## Only mismatched cases are classified: where father and son share a surname the
## change type is no_change regardless of what the name looks like.
d[, surname_class := NA_character_]
for (this_origin in ORIGINS) {
    rows <- d[, which(origin == this_origin & mismatch)]
    d[rows, surname_class := classify(lname, this_origin)]
}


## ============================================================
## 6. Classify the mother's maiden name
## ============================================================
## A name the family did not choose at the moment of application, so it
## indicates whether the family was ethnically named at all. Used only by the
## ROSS maternal adjustment in 06.

d[, mother_surname_class := NA_character_]
for (this_origin in ORIGINS) {
    rows <- d[, which(origin == this_origin & !is.na(mother_lname))]
    d[rows, mother_surname_class := classify(mother_lname, this_origin)]
}
d[, mother_english := as.integer(mother_surname_class == "english")]

cat(sprintf("\nMother's maiden name classified for %d of %d applicants (%.1f%%)\n",
            sum(!is.na(d$mother_surname_class)), nrow(d),
            100 * mean(!is.na(d$mother_surname_class))))


## ============================================================
## 7. change_type
## ============================================================
## Two observed facts, in order: whether the surname changed, and if so what kind
## of name the applicant ended up with.
##
##                                surname_class
##                           ethnic          english
##                      +---------------+---------------+
##   father == son      |           no_change           |
##                      +---------------+---------------+
##   father != son      | ethnic_       | english_      |
##                      | changer       | changer       |
##                      +---------------+---------------+
##
## The top row is undivided, and surname_class is NA there: a surname is not
## classified when father and son share it, because the label would not change.
## So no applicant is marked as having concealed a change.
##
## Change made before the father's name was first recorded leaves no father-son
## mismatch and is invisible here. It is estimated in aggregate in 06.

d[, change_type := "no_change"]
d[mismatch & surname_class == "ethnic",  change_type := "ethnic_changer"]
d[mismatch & surname_class == "english", change_type := "english_changer"]

stopifnot(!anyNA(d$change_type))

cat("\n=== Change type by origin (%) ===\n")
change_type_shares <- d[, .(
    N               = .N,
    no_change       = round(100 * mean(change_type == "no_change"), 1),
    ethnic_changer  = round(100 * mean(change_type == "ethnic_changer"), 1),
    english_changer = round(100 * mean(change_type == "english_changer"), 1)),
    by = origin][order(-english_changer)]
print(change_type_shares)


## ============================================================
## 8. Write
## ============================================================

fwrite(d, "data/derived/classified_sample.csv")
