## 06_predictors.R
## Linguistic predictors of name changes: awkwardness vs. foreignness
##
## Awkwardness = difficulty for English speakers (spelling, pronunciation)
## Foreignness = strength of ethnic signal (recognizability as non-English)

library(data.table)
library(textcat)

dt <- fread("data/many_countries_classified.csv")
dt <- dt[origin != "Ireland" & change_type != "unclassified_change"]

## ============================================================
## (A) Compute name-level features on FATHER'S surname
## ============================================================

## --- Scrabble tile values ---
scrabble <- c(A=1, B=3, C=3, D=2, E=1, F=4, G=2, H=4, I=1, J=8,
              K=5, L=1, M=3, N=1, O=1, P=3, Q=10, R=1, S=1, T=1,
              U=1, V=4, W=4, X=8, Y=4, Z=10)

scrabble_score <- function(name) {
    chars <- strsplit(toupper(name), "")[[1]]
    sum(scrabble[chars], na.rm = TRUE)
}

dt[, name_len := nchar(father_lname)]
dt[, scrab_total := sapply(father_lname, scrabble_score)]
dt[, scrab_per_char := scrab_total / name_len]


m_len = lm(mismatch ~ name_len, data = dt)
m_scrab_per_char = lm(mismatch ~ scrab_per_char, data = dt)
m_both = lm(mismatch ~ name_len + scrab_per_char, data = dt)
library(memisc)
mtable(m_len, m_scrab_per_char, m_both)

## ==================================================================
##                       m_len      m_scrab_per_char     m_both      
## ------------------------------------------------------------------
##   (Intercept)          0.017***        0.071***        -0.066***  
##                       (0.003)         (0.002)          (0.003)    
##   name_len             0.019***                         0.019***  
##                       (0.000)                          (0.000)    
##   scrab_per_char                       0.041***         0.042***  
##                                       (0.001)          (0.001)    
## ------------------------------------------------------------------
##   R-squared            0.013           0.006            0.019     
##   N               201636          201636           201636         
## ==================================================================

m_len_origin = update(m_len, . ~ . + origin)
m_scrab_per_char_origin = update(m_scrab_per_char, . ~ . + origin)
m_both_origin = update(m_both, . ~ . + origin)
library(memisc)
mtable(m_len_origin, m_scrab_per_char_origin, m_both_origin)

## similar results

## now restrict to europe
europe = c("Austria","Germany","Greece","Hungary",
           "Italy", "Netherlands", "Poland", "Russia")


m_len_restrict = update(m_len, subset = origin %in% europe)
m_scrab_per_char_restrict = update(m_scrab_per_char, subset = origin %in% europe)
m_both_restrict = update(m_both, subset = origin %in% europe)
mtable(m_len_restrict, m_scrab_per_char_restrict, m_both_restrict)



cat("=== Scrabble score / char: examples ===\n")
examples <- c("SMITH", "KOWALSKI", "ROSENBERG", "SZCZEPANSKI",
              "CARUSO", "TANAKA", "PAPADOPOULOS", "LEE")
for (nm in examples) {
    cat(sprintf("  %-15s len=%2d  scrab=%.2f/char\n",
                nm, nchar(nm), scrabble_score(nm) / nchar(nm)))
}

## --- Consonant clusters ---
max_consonant_cluster <- function(name) {
    ## longest run of consecutive consonants
    if (is.na(name) || nchar(name) == 0) return(NA_integer_)
    nm <- toupper(name)
    runs <- gregexpr("[^AEIOU]+", nm)[[1]]
    if (length(runs) == 0 || runs[1] == -1) return(0L)
    max(attr(runs, "match.length"))
}

dt[, max_cc := sapply(father_lname, max_consonant_cluster)]

cat("\n=== Max consonant cluster: examples ===\n")
for (nm in examples) {
    cat(sprintf("  %-15s max_cc=%d\n", nm, max_consonant_cluster(nm)))
}

## --- Vowel ratio ---
vowel_ratio <- function(name) {
    nm <- toupper(name)
    n_vowels <- nchar(gsub("[^AEIOU]", "", nm))
    n_vowels / nchar(nm)
}
dt[, vowel_r := sapply(father_lname, vowel_ratio)]

## --- Bigram pronounceability ---
## Fraction of consecutive bigrams in the name that appear in
## English 1851 surnames. Rare bigrams = hard to pronounce.
all_texts_eng <- fread("data/all_texts.csv")
eng_names <- all_texts_eng[origin == "england_1851"]$lname
eng_names <- eng_names[!is.na(eng_names) & nchar(eng_names) > 1]

## build English bigram frequency table
get_bigrams <- function(name) {
    if (is.na(name) || nchar(name) < 2) return(character(0))
    nm <- toupper(name)
    sapply(seq_len(nchar(nm) - 1), function(i) substr(nm, i, i + 1))
}

cat("\nBuilding English bigram frequencies...\n")
all_eng_bigrams <- unlist(lapply(eng_names, get_bigrams))
eng_bigram_freq <- table(all_eng_bigrams)
eng_bigram_freq <- eng_bigram_freq / sum(eng_bigram_freq)

## for each name: average log-frequency of its bigrams in English
bigram_pronounce <- function(name) {
    bgs <- get_bigrams(name)
    if (length(bgs) == 0) return(NA_real_)
    freqs <- eng_bigram_freq[bgs]
    freqs[is.na(freqs)] <- 1e-6  # unseen bigram
    mean(log(freqs))
}

cat("Computing bigram pronounceability (may take a minute)...\n")
## compute on unique father names to save time
unames <- unique(dt$father_lname)
cat("  Unique father names:", length(unames), "\n")
bp_vec <- sapply(unames, bigram_pronounce)
names(bp_vec) <- unames
dt[, bigram_eng := bp_vec[father_lname]]

cat("\n=== Bigram pronounceability: examples ===\n")
for (nm in examples) {
    cat(sprintf("  %-15s bigram_eng=%.3f\n", nm, bigram_pronounce(nm)))
}

## --- Marked ethnic affixes ---
dt[, affix_ski := grepl("(SKI|SKY|WICZ|VICZ|OWSKI|EWSKI)$", father_lname)]
dt[, affix_german := grepl("^(VON|VAN)|BERG$|STEIN$|MANN$|BURG$", father_lname)]
dt[, affix_greek := grepl("(OULOS|OPOLOS|OPOULOS|AKIS|IDIS|IDES|OGLOU)$", father_lname)]
dt[, affix_italian := grepl("(INI|ETTI|ELLO|ELLI|UCCI|ACCI|OTTI)$", father_lname)]
dt[, affix_asian := grepl("^(CHIN|CHAN|WONG|WANG|CHEN|CHANG|TANA|YAMA|NAKA|SAKA|MURA|ISHI|SATO|SUZU)", father_lname)]
dt[, affix_any := affix_ski | affix_german | affix_greek | affix_italian | affix_asian]

cat("\n=== Marked affix prevalence ===\n")
cat(sprintf("  -ski/wicz:  %5.1f%%\n", 100 * mean(dt$affix_ski)))
cat(sprintf("  German:     %5.1f%%\n", 100 * mean(dt$affix_german)))
cat(sprintf("  Greek:      %5.1f%%\n", 100 * mean(dt$affix_greek)))
cat(sprintf("  Italian:    %5.1f%%\n", 100 * mean(dt$affix_italian)))
cat(sprintf("  Asian:      %5.1f%%\n", 100 * mean(dt$affix_asian)))
cat(sprintf("  Any:        %5.1f%%\n", 100 * mean(dt$affix_any)))

## --- N-gram distance from English (CT method, normalized) ---
## Rebuild profile DB
cat("\nBuilding n-gram profiles...\n")
classify_origins <- dt[, unique(origin)]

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

## For each name, get CT distance to English and to own origin
## Do this per-origin since each origin has its own profile
cat("Computing n-gram distances...\n")

dt[, ngram_dist_eng := NA_real_]
dt[, ngram_dist_origin := NA_real_]

for (org in classify_origins) {
    cat("  ", org, "\n")
    this_db <- full_db[c("england_1851", org)]
    org_names <- unique(dt[origin == org]$father_lname)

    ## batch: create profile for each unique name, compute distances
    name_profiles <- textcat_profile_db(setNames(org_names, org_names))
    xd <- textcat_xdist(name_profiles, this_db, method = "CT")

    eng_dist <- xd[, "england_1851"]
    org_dist <- xd[, org]
    names(eng_dist) <- rownames(xd)
    names(org_dist) <- rownames(xd)

    dt[origin == org, ngram_dist_eng := eng_dist[father_lname]]
    dt[origin == org, ngram_dist_origin := org_dist[father_lname]]
}

## normalize by name length
dt[, ngram_eng_per_char := ngram_dist_eng / name_len]
dt[, ngram_origin_per_char := ngram_dist_origin / name_len]

## foreignness score: relative distance (positive = more foreign)
dt[, ngram_foreignness := (ngram_dist_eng - ngram_dist_origin) / name_len]

cat("\n=== N-gram foreignness (eng - origin distance, per char): examples ===\n")
test_dt <- dt[father_lname %in% examples, .(father_lname, origin, ngram_foreignness)][
    , .SD[1], by = .(father_lname, origin)]
print(test_dt[order(-ngram_foreignness)])

## --- In English 1851 census (binary) ---
eng_name_set <- unique(toupper(eng_names))
dt[, in_english_census := father_lname %in% eng_name_set]
cat(sprintf("\n%% father names found in English 1851 census: %.1f%%\n",
            100 * mean(dt$in_english_census)))


## save individual-level features
fwrite(dt, "data/classified_with_features.csv")
cat("Wrote data/classified_with_features.csv:", nrow(dt), "rows\n")

## ============================================================
## (B) Aggregate to name × origin level
## ============================================================
cat("\n=== Aggregating to name × origin level ===\n")

## outcomes per name
name_dt <- dt[, .(
    N = .N,
    n_change = sum(mismatch),
    n_ethnic_change = sum(change_type == "ethnicity_retaining"),
    n_english_change = sum(change_type == "ethnicity_hiding"),
    ## features (constant within father_lname × origin)
    name_len = name_len[1],
    scrab_per_char = scrab_per_char[1],
    affix_any = affix_any[1],
    ngram_foreignness = ngram_foreignness[1]
), by = .(father_lname, origin)]

name_dt[, pct_change := 100 * n_change / N]
name_dt[, pct_ethnic_change := 100 * n_ethnic_change / N]
name_dt[, pct_english_change := 100 * n_english_change / N]

cat("Name × origin cells:", nrow(name_dt), "\n")
cat("  with N >= 5:", sum(name_dt$N >= 5), "\n")
cat("  with N >= 10:", sum(name_dt$N >= 10), "\n")

fwrite(name_dt, "data/name_origin_features.csv")
cat("Wrote data/name_origin_features.csv:", nrow(name_dt), "rows\n")

## ============================================================
## (C) Standardize predictors for comparability
## ============================================================

## work with names that have enough observations
reg_dt <- name_dt[N >= 10]
cat("\nRegression sample:", nrow(reg_dt), "name-origin cells\n")

## standardize all continuous predictors (mean 0, sd 1)
awkward_vars <- c("name_len", "scrab_per_char")
foreign_vars <- c("ngram_foreignness", "affix_any")

for (v in c(awkward_vars, foreign_vars)) {
    if (is.logical(reg_dt[[v]])) reg_dt[, (v) := as.numeric(get(v))]
    mn <- mean(reg_dt[[v]], na.rm = TRUE)
    sd <- sd(reg_dt[[v]], na.rm = TRUE)
    reg_dt[, paste0(v, "_z") := (get(v) - mn) / sd]
}

## ============================================================
## (D) Horse-race regressions: any change
## ============================================================

print_coefs <- function(model, pattern) {
    cf <- coef(summary(model))
    pred_rows <- grep(pattern, rownames(cf))
    cat(sprintf("%-25s %8s %8s %8s\n", "Term", "Coef", "SE", "p"))
    cat(strrep("-", 53), "\n")
    for (i in pred_rows) {
        cat(sprintf("%-25s %8.3f %8.3f %8.4f\n",
                    rownames(cf)[i], cf[i,1], cf[i,2], cf[i,4]))
    }
    cat(sprintf("R² = %.4f\n\n", summary(model)$r.squared))
}

patt <- "name_len|scrab|foreign|affix"

cat("\n\n")
cat("##############################################\n")
cat("## HORSE RACE: PREDICTING ANY NAME CHANGE  ##\n")
cat("##############################################\n\n")

cat("--- Model 1: Foreignness only ---\n")
m1 <- lm(pct_change ~ ngram_foreignness_z + affix_any_z +
              factor(origin), data = reg_dt, weights = N)
print_coefs(m1, patt)

cat("--- Model 2: Awkwardness only ---\n")
m2 <- lm(pct_change ~ name_len_z + scrab_per_char_z +
              factor(origin), data = reg_dt, weights = N)
print_coefs(m2, patt)

cat("--- Model 3: Both (horse race) ---\n")
m3 <- lm(pct_change ~ name_len_z + scrab_per_char_z +
              ngram_foreignness_z + affix_any_z +
              factor(origin), data = reg_dt, weights = N)
print_coefs(m3, patt)

## ============================================================
## (E) Horse-race: type of change (ethnic vs English)
## ============================================================
cat("##############################################\n")
cat("## ETHNIC CHANGE (awkwardness → spelling fix) ##\n")
cat("##############################################\n\n")

m_ethnic <- lm(pct_ethnic_change ~ name_len_z + scrab_per_char_z +
                   ngram_foreignness_z + affix_any_z +
                   factor(origin), data = reg_dt, weights = N)
print_coefs(m_ethnic, patt)

cat("################################################\n")
cat("## ENGLISH CHANGE (foreignness → identity hide) ##\n")
cat("################################################\n\n")

m_english <- lm(pct_english_change ~ name_len_z + scrab_per_char_z +
                    ngram_foreignness_z + affix_any_z +
                    factor(origin), data = reg_dt, weights = N)
print_coefs(m_english, patt)

## ============================================================
## (F) Correlation matrix of predictors
## ============================================================
cat("=== Predictor correlations ===\n")
cor_vars <- c("name_len", "scrab_per_char", "ngram_foreignness", "affix_any")
cor_mat <- cor(reg_dt[, ..cor_vars], use = "complete.obs")
print(round(cor_mat, 3))
