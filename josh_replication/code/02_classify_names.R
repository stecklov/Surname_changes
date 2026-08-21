## 02_classify_names.R -- classify each surname as English or ethnic, and from
## that assign each applicant a change type.
##
## Reads   data/derived/analysis_sample.csv
##         data/raw/ipumsi_00021.*                IPUMS GB 1851, English corpus
## Writes  data/derived/classified_sample.csv     analysis sample + change_type
##         data/derived/english_reference.csv     the cleaned English corpus
##         data/derived/bsi_by_origin.rds         the BSI, per origin
##         data/derived/ngram_profiles.rds        the n-gram profiles
##
## This is the method. 01 assembles the sample; this file does the measurement.
##
## The question is whether a surname looks like it came from the applicant's
## birthplace or from England. Two instruments answer it, in order of authority:
## the British Surname Index (BSI) where the name is common enough to count, and
## a character n-gram model where it is not.
##
## BSI is the paper's name for it -- see SI Section S2, which uses "BSI" rather
## than "ENI" to avoid confusion with the Black Name Index of Fryer and Levitt.
## Earlier code called it the ENI. One name, and it is the paper's.

library(data.table)
library(textcat)
library(ipumsr)

source("code/functions.R")   ## clean_last_names(), ORIGINS

BSI_MIN_BEARERS <- 5     ## pooled occurrences a surname needs before BSI scores it
BSI_CUTOFF      <- 0.5   ## above this BSI value, a surname classifies as English

d <- fread("data/derived/analysis_sample.csv")
stopifnot(setequal(ORIGINS, unique(d$origin)))

## Loop variables below are called `this_origin`, never `origin`, because `d` has
## a column of that name: inside any d[...] expression data.table resolves
## `origin` to the column, so a loop variable called `origin` would silently
## become a vector of 172,939 values instead of one country.


## ============================================================
## 1. English reference corpus, from the IPUMS GB 1851 extract
## ============================================================
## Household heads only, so a family contributes one surname rather than five.
## Cleaned with the same function the sample was cleaned with, so a corpus name
## and a sample name are comparable strings.
##
## Rebuilt on every run rather than cached: the corpus depends on
## clean_last_names(), so a cached copy would go stale the moment that function
## changed. The CSV is written for the SI scripts to read, not for this one.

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
## 2. Origin profiles, from BUNMD fathers' surnames
## ============================================================
## Fathers' names are pre-migration: recorded on the son's card, before any
## change the family made in the US. Every father name, with repeats, so a name
## many men carry weights the profile more heavily than a rare one.

profile_surnames <- list(england_1851 = english_surnames)
for (this_origin in ORIGINS) {
    profile_surnames[[this_origin]] <- d[origin == this_origin, father_lname]
}


## ============================================================
## 3. Remove English overlap from the origin profiles
## ============================================================
## A German SMITH should not teach the n-gram model that SMITH looks German.
## The English profile itself is left alone.
##
## This applies to the n-gram profiles ONLY. The index in step 4 is a ratio of
## English to origin frequencies; remove the shared names and that ratio can only
## be 0 or 1, which collapses the index into "is this name in the 1851 list".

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
## 4. British Surname Index (BSI), per origin
## ============================================================
## Pool the English corpus with one origin's father surnames and ask, for each
## surname, what share of its bearers are English:
##
##     BSI = p_english / (p_english + p_origin)
##
## Proportions rather than raw counts, because the two corpora are different
## sizes. Because BSI works from observed frequencies in a large corpus rather
## than from spelling, the SI treats its classifications as ground truth.
##
## Returns a named vector: names are surnames, values run 0 (no English bearers)
## to 1 (only English bearers). Surnames with fewer than BSI_MIN_BEARERS pooled
## occurrences are left out and fall through to the n-gram.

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
## 5. Classify surnames
## ============================================================
## classify_surnames() lives in functions.R, because 04 reloads these same two
## instruments from disk to score the zip-missing records with the identical,
## unrefitted classifier. Saving the n-gram profiles is what makes that possible.

saveRDS(ngram_profiles, "data/derived/ngram_profiles.rds")

classify <- function(surnames, this_origin)
    classify_surnames(surnames, this_origin, ngram_profiles, bsi_by_origin,
                      bsi_cutoff = BSI_CUTOFF)

## The son's surname. Only the mismatched cases need classifying: where father
## and son share a surname the change type is no_change whatever the name looks
## like, so classifying it cannot change anything.
d[, surname_class := NA_character_]
for (this_origin in ORIGINS) {
    rows <- d[, which(origin == this_origin & mismatch)]
    d[rows, surname_class := classify(lname, this_origin)]
}


## ============================================================
## 6. The mother's maiden name
## ============================================================
## A third name, and one the family did not choose at the moment of application,
## so it indicates whether the family was ethnically named at all. Its only
## consumer is the maternal adjustment to the ROSS ratios in the SI. Classified
## with the same instruments as the son's name, for every applicant who has one.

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
## Two observed facts in order: did the surname change, and if so what kind of
## name did the man end up with.
##
## Concealed change -- a family that Americanized before the father's name was
## first written down -- leaves no father-son mismatch and so is invisible here.
## It is estimated in aggregate by the ROSS ratios in the SI, which is the only
## place the problem is addressed.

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
