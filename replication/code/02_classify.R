## 02_classify.R
##
## Stage 2, and the heart of the analysis: decide, for each father-son
## surname pair, whether the son's surname reads as English -- then validate
## that decision against held-out names.
##
## Two classifiers are combined. The ENI (called the British Surname Index in
## the SI) is frequency-based: pooling the England-1851 corpus with the
## origin's own father surnames, it asks what share of bearers of a surname
## are English. It is accurate but only defined for surnames seen at least
## five times. The n-gram classifier (textcat) scores a surname's character
## patterns against origin profiles and covers everything else. The hybrid
## uses the ENI where available and falls back to the n-gram, defaulting to
## "ethnic" when neither decides, which makes the English-changer rate
## conservative.
##
## Before profiles are built, surnames appearing in the England-1851 corpus
## are dropped from each origin profile, so that a German SMITH is not
## treated as evidence that SMITH looks German.
##
## Reads:  data/derived/bunmd_foreign.csv, data/derived/english_reference.csv
## Writes: data/derived/many_countries_classified.csv
##         data/derived/ngram_profile_db.rds, eni_vectors.rds
##         data/derived/validation_accuracy.csv
##         output/tables/tab_overlap.tex                 (Table S5)
##         output/tables/tab_classification_methods.tex  (Table S6)
##         output/tables/tab_validation.tex              (Table S7)
##         output/tables/tab_misclass_examples.tex       (Table S8)

library(data.table)
library(textcat)

source("code/functions.R")

## The n-gram profiles cap each origin's training set at 10,000 father-names
## by random subsample, so this seed is what makes the classification, and
## every count derived from it, exactly reproducible.
set.seed(20240617)

dt <- fread("data/derived/bunmd_foreign.csv")
dt[, father_lname := clean_last_names(father_lname)]
dt[, lname        := clean_last_names(lname)]
dt[, mother_lname := clean_last_names(mother_lname)]
dt <- dt[!is.na(lname) & !is.na(father_lname)]
dt[, mismatch := father_lname != lname]

cat("\n=== Mismatch rates by origin ===\n")
print(dt[, .(N = .N, pct_changed = round(100 * mean(mismatch), 1)),
         by = origin][order(pct_changed)])

## Origins in order of first appearance. This order drives the seeded
## subsample below, so it must not be sorted.
classify_origins <- dt[, unique(origin)]

## ============================================================
## Reference corpus, two forms
## ============================================================
## The n-gram profiles use the fully cleaned corpus; the ENI pools the raw
## corpus rows, because the ENI is a frequency ratio over the corpus as
## collected. Both forms are what produced the published results.
eng_ref      <- fread("data/derived/english_reference.csv")
eng_names_dt <- eng_ref[origin == "england_1851"]

eng_names <- clean_last_names(eng_names_dt$lname)
eng_names <- eng_names[!is.na(eng_names) & nchar(eng_names) > 2]

## ============================================================
## n-gram profiles, with England-1851 overlap removed
## ============================================================

profile_texts <- list(england_1851 = paste(eng_names, collapse = " "))
for (org in classify_origins) {
    fn <- dt[origin == org]$father_lname
    fn <- fn[!is.na(fn) & nchar(fn) > 2]
    if (length(fn) > 10000) fn <- sample(fn, 10000)
    profile_texts[[org]] <- paste(fn, collapse = " ")
}

eng_token_set <- unique(eng_names)
cat("\n=== Dropping England-1851 overlap from origin profiles ===\n")
overlap <- list()
for (org in classify_origins) {
    toks <- strsplit(profile_texts[[org]], " ", fixed = TRUE)[[1]]
    kept <- toks[!(toks %in% eng_token_set)]
    profile_texts[[org]] <- paste(kept, collapse = " ")
    n_dropped <- length(toks) - length(kept)
    pct <- 100 * n_dropped / max(length(toks), 1)
    cat(sprintf("  %-14s dropped %6d / %6d (%4.1f%%)\n",
                org, n_dropped, length(toks), pct))
    overlap[[org]] <- data.table(origin = org, dropped = n_dropped,
                                total = length(toks), pct = pct)
}
overlap <- rbindlist(overlap)

full_db <- textcat_profile_db(unlist(profile_texts))
saveRDS(full_db, "data/derived/ngram_profile_db.rds")

## Table S5
ov <- overlap[order(pct)]
writeLines(c(
    "\\begin{table}[h]",
    "\\centering",
    "\\caption{Share of surnames dropped from each non-English profile",
    "  because they also appear in the 1851 England household-head list.}",
    "\\label{tab:overlap}",
    "\\begin{tabular}{lr}",
    "\\toprule",
    "Origin & Share dropped \\\\",
    "\\midrule",
    sprintf("%-8s & %4.1f\\%% \\\\", ov$origin, ov$pct),
    "\\bottomrule",
    "\\end{tabular}",
    "\\end{table}"), "output/tables/tab_overlap.tex")
cat("Wrote output/tables/tab_overlap.tex\n")

## ============================================================
## Classify the son's surname and the mother's maiden name
## ============================================================
## The mother's maiden name is a name the family did not choose at this
## point, so it serves as a check on whether pre_changer cases are genuine.
## Both names are scored against the same per-origin ENI vector.

cat("\n=== Computing ENI + n-gram ===\n")
dt[, c("eni", "eni_origin_hat", "origin_hat",
       "mother_eni", "mother_eni_origin_hat", "mother_origin_hat") :=
       .(NA_real_, NA_character_, NA_character_,
         NA_real_, NA_character_, NA_character_)]

eni_vectors <- list()
for (org in classify_origins) {
    cat(" ", org, "\n")
    eni_vec <- eni_vector(eng_names_dt, dt[origin == org]$father_lname, org)
    eni_vectors[[org]] <- eni_vec

    this_db <- full_db[c("england_1851", org)]
    dt[origin == org, `:=`(
        eni               = eni_vec[lname],
        origin_hat        = textcat(lname, p = this_db),
        mother_eni        = eni_vec[mother_lname],
        mother_origin_hat = textcat(mother_lname, p = this_db))]
    dt[origin == org, `:=`(
        eni_origin_hat        = ifelse(eni > 0.5, "england_1851", org),
        mother_eni_origin_hat = ifelse(mother_eni > 0.5, "england_1851", org))]
}
saveRDS(eni_vectors, "data/derived/eni_vectors.rds")

## Hybrid: ENI where available, n-gram fallback, ethnic when neither decides.
dt[, origin_tilde := ifelse(!is.na(eni), eni_origin_hat, origin_hat)]
dt[is.na(origin_tilde) | origin_tilde == "", origin_tilde := origin]

dt[, mother_origin_tilde := ifelse(!is.na(mother_eni), mother_eni_origin_hat,
                                   mother_origin_hat)]
dt[is.na(mother_origin_tilde) | mother_origin_tilde == "",
   mother_origin_tilde := origin]
dt[, mother_english := as.integer(mother_origin_tilde == "england_1851")]

## ============================================================
## Change types
## ============================================================

assign_change_type(dt, classify_origins)

cat("\n=== Results (4-category classification) ===\n")
tab <- dt[, .(N = .N,
              pct_unchanged = round(100 * mean(change_type == "no_change"), 1),
              pct_prehidden = round(100 * mean(change_type == "pre_changer"), 1),
              pct_retaining = round(100 * mean(change_type == "ethnic_changer"), 1),
              pct_hiding    = round(100 * mean(change_type == "english_changer"), 1),
              pct_hiding_total = round(100 * mean(change_type %in%
                                 c("english_changer", "pre_changer")), 1)),
          by = origin][order(-pct_hiding_total)]
print(tab)

fwrite(dt, "data/derived/many_countries_classified.csv")
cat(sprintf("\nWrote data/derived/many_countries_classified.csv: %d rows\n",
            nrow(dt)))

## ============================================================
## Validation: held-out n-gram error and the Rogan-Gladen correction
## ============================================================
## SI Section S4. Everything below is measured on names the classifier did
## not see: unique surnames are split 90/10 within each origin and within
## the England-1851 corpus, profiles are retrained on the 90%, and the
## held-out 10% is classified.

set.seed(123)

## This block uses the corpus with only transcriber marks stripped, which is
## the form the published validation used.
eng_val <- gsub("\\?+", "", eng_names_dt$lname)
eng_val <- eng_val[!is.na(eng_val) & nchar(eng_val) > 2]

## Load-bearing order: the 90/10 splits below are drawn origin by origin from
## one seeded stream, so reordering this vector changes every split and with
## it the published alpha and beta. It is ORIGINS_11 in a different order.
VAL_ORIGINS <- c("Italy", "Germany", "Poland", "Russia", "Greece", "Hungary",
                 "Austria", "China", "Japan", "Egypt", "Iran")
stopifnot(setequal(VAL_ORIGINS, ORIGINS_11))

## (1) How much of the work the ENI does versus the n-gram fallback.
## Restricted to mismatched changers -- the subset whose classification
## actually drives the English-changer rate -- so this share equals w_BSI in
## the validation table below and the two line up on one denominator.
method_tab <- dt[origin %in% ORIGINS_11 & mismatch &
                 change_type %in% c("english_changer", "ethnic_changer"),
                 .(n_people = .N,
                   n_unique = uniqueN(lname),
                   n_people_BSI = sum(!is.na(eni)),
                   n_unique_BSI = uniqueN(lname[!is.na(eni)])),
                 by = origin]
method_tab[, `:=`(pct_people_BSI = n_people_BSI / n_people,
                  pct_unique_BSI = n_unique_BSI / n_unique)]
method_tab <- method_tab[order(-pct_people_BSI)]

cat("\n=== Classification method breakdown (sons' surnames) ===\n")
print(method_tab)

writeLines(c(
"\\begin{table}[H]",
"\\centering",
"\\caption{Share of sons' surnames classified by the British Surname Index (BSI) versus the $n$-gram fallback, by origin.}",
"\\label{tab:classification_methods}",
"\\begin{tabular}{l r D{.}{.}{-1} D{.}{.}{-1} r D{.}{.}{-1} D{.}{.}{-1}}",
"\\toprule",
" & \\multicolumn{3}{c}{Individuals} & \\multicolumn{3}{c}{Unique surnames} \\\\",
"\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}",
"Origin &",
"  \\multicolumn{1}{c}{$N$} &",
"  \\multicolumn{1}{c}{BSI (\\%)} &",
"  \\multicolumn{1}{c}{$n$-gram (\\%)} &",
"  \\multicolumn{1}{c}{$N$} &",
"  \\multicolumn{1}{c}{BSI (\\%)} &",
"  \\multicolumn{1}{c}{$n$-gram (\\%)} \\\\",
"\\midrule",
sprintf("%s & %s & %s & %s & %s & %s & %s \\\\",
        method_tab$origin,
        fmt_int(method_tab$n_people),
        fmt_pct(method_tab$pct_people_BSI),
        fmt_pct(1 - method_tab$pct_people_BSI),
        fmt_int(method_tab$n_unique),
        fmt_pct(method_tab$pct_unique_BSI),
        fmt_pct(1 - method_tab$pct_unique_BSI)),
"\\bottomrule",
"\\end{tabular}",
"\\end{table}"), "output/tables/tab_classification_methods.tex")
cat("Wrote output/tables/tab_classification_methods.tex\n")

## (2) Retrain on 90% of unique names, classify the held-out 10%.
split_pool <- function(nm, test_prob = 0.1) {
    uniq <- unique(nm)
    is_test <- sample(c(TRUE, FALSE), length(uniq), replace = TRUE,
                      prob = c(test_prob, 1 - test_prob))
    list(train = uniq[!is_test], test = uniq[is_test])
}

eng_split    <- split_pool(eng_val)
eng_pool_set <- unique(eng_val)

## Drop any surname that also appears in the English corpus: origin is
## country of birth, not ancestry, so Japan-born children of American
## expats (MILLS, SMITH) would otherwise count as "truly Japanese"
## ground truth and inflate alpha.
origin_splits <- lapply(VAL_ORIGINS, function(org) {
    fns <- dt[origin == org, father_lname]
    fns <- fns[!is.na(fns) & nchar(fns) > 2]
    split_pool(fns[!(fns %in% eng_pool_set)])
})
names(origin_splits) <- VAL_ORIGINS

eng_train_set <- unique(eng_split$train)
train_texts <- list(england_1851 = paste(eng_split$train, collapse = " "))
for (org in VAL_ORIGINS) {
    toks <- origin_splits[[org]]$train
    train_texts[[org]] <- paste(toks[!(toks %in% eng_train_set)], collapse = " ")
}
train_db <- textcat_profile_db(unlist(train_texts))

misclass <- list()
validation_rows <- rbindlist(lapply(VAL_ORIGINS, function(org) {
    test_origin  <- origin_splits[[org]]$test
    x     <- c(test_origin, eng_split$test)
    truth <- c(rep(org, length(test_origin)),
               rep("england_1851", length(eng_split$test)))
    hat <- textcat(x, p = train_db[c("england_1851", org)])

    ok <- !is.na(hat) & hat != ""
    x <- x[ok]; truth <- truth[ok]; hat <- hat[ok]

    pick <- function(v, n = 3) if (length(v) == 0) rep("---", n) else
                                   sample(v, min(n, length(v)))
    misclass[[org]] <<- list(
        false_pos = pick(x[truth == org            & hat == "england_1851"]),
        false_neg = pick(x[truth == "england_1851" & hat == org]))

    data.table(origin = org,
               n_origin_test  = sum(truth == org),
               n_english_test = sum(truth == "england_1851"),
               alpha    = mean(hat[truth == org]            == "england_1851"),
               beta     = mean(hat[truth == "england_1851"] == org),
               accuracy = mean(hat == truth))
}))

## Rogan-Gladen correction, hybrid-weighted. w_BSI is the share of changers
## classified by the BSI; treating BSI error as zero, the hybrid error rates
## are (1 - w_BSI) * {alpha, beta}. Observed shares are rescaled to % of all
## father-son pairs by the origin's mismatch rate.
changers <- dt[origin %in% ORIGINS_11 & mismatch &
               change_type %in% c("english_changer", "ethnic_changer"),
               .(n_changers = .N,
                 p_obs = mean(change_type == "english_changer"),
                 w_BSI = mean(!is.na(eni))), by = origin]
mismatch_rate <- dt[origin %in% ORIGINS_11,
                    .(mismatch_rate = mean(mismatch)), by = origin]

results <- Reduce(function(a, b) merge(a, b, by = "origin", all.x = TRUE),
                  list(validation_rows, changers, mismatch_rate))
results[, `:=`(alpha_hybrid = (1 - w_BSI) * alpha,
               beta_hybrid  = (1 - w_BSI) * beta)]
results[, p_corr := (p_obs - alpha_hybrid) / (1 - alpha_hybrid - beta_hybrid)]
results[, p_corr := pmax(0, pmin(1, p_corr))]
results[, `:=`(p_obs_total  = p_obs  * mismatch_rate,
               p_corr_total = p_corr * mismatch_rate)]
results <- results[order(-accuracy)]

cat("\n=== Held-out n-gram validation & hybrid correction ===\n")
print(results[, .(origin, alpha = round(100 * alpha, 1),
                  beta = round(100 * beta, 1),
                  acc = round(100 * accuracy, 1),
                  w_BSI = round(100 * w_BSI, 1),
                  p_obs = round(100 * p_obs, 1),
                  p_corr = round(100 * p_corr, 1),
                  p_obs_t = round(100 * p_obs_total, 1),
                  p_corr_t = round(100 * p_corr_total, 1))])

fwrite(results, "data/derived/validation_accuracy.csv")

writeLines(c(
"\\begin{table}[H]",
"\\centering",
"\\small",
"\\caption{Held-out validation of the $n$-gram classifier and the misclassification correction, by origin.}",
"\\label{tab:validation}",
"\\begin{tabular}{l",
"                D{.}{.}{-1}",
"                D{.}{.}{-1}",
"                D{.}{.}{-1}",
"                D{.}{.}{-1}",
"                D{.}{.}{-1}",
"                D{.}{.}{-1}",
"                >{\\bfseries}r",
"                >{\\bfseries}r}",
"\\toprule",
"        & &",
"  \\multicolumn{2}{c}{$n$-gram error} &",
"  \\multicolumn{3}{c}{\\% of name-changers} &",
"  \\multicolumn{2}{c}{\\textbf{\\% of all immigrants}} \\\\",
"\\cmidrule(lr){3-4}\\cmidrule(lr){5-7}\\cmidrule(lr){8-9}",
"Origin &",
"  \\multicolumn{1}{c}{$N_\\mathrm{test}$} &",
"  \\multicolumn{1}{c}{$\\alpha$} &",
"  \\multicolumn{1}{c}{$\\beta$} &",
"  \\multicolumn{1}{c}{$w_{\\mathrm{BSI}}$} &",
"  \\multicolumn{1}{c}{$p_{\\mathrm{obs}}$} &",
"  \\multicolumn{1}{c}{$p_{\\mathrm{corr}}$} &",
"  \\multicolumn{1}{c}{$p_{\\mathrm{obs}}$} &",
"  \\multicolumn{1}{c}{$p_{\\mathrm{corr}}$} \\\\",
"\\midrule",
sprintf("%s & %d & %s & %s & %s & %s & %s & %s & %s \\\\",
        results$origin,
        results$n_origin_test + results$n_english_test,
        fmt_pct(results$alpha), fmt_pct(results$beta),
        fmt_pct(results$w_BSI), fmt_pct(results$p_obs),
        fmt_pct(results$p_corr), fmt_pct(results$p_obs_total),
        fmt_pct(results$p_corr_total)),
"\\bottomrule",
"\\end{tabular}",
"",
"\\smallskip",
"{\\footnotesize \\textit{Note:} Unique surnames are split 90/10 within each origin and the England-1851 corpus; profiles are retrained on the 90\\% and the held-out 10\\% classified. $\\alpha$: rate a truly-origin surname is labelled English; $\\beta$: the reverse. $w_{\\mathrm{BSI}}$: share classified by the BSI (taken as exact), so hybrid rates are $(1-w_{\\mathrm{BSI}})\\alpha$ and $(1-w_{\\mathrm{BSI}})\\beta$. $p_{\\mathrm{obs}}$ and $p_{\\mathrm{corr}}$ are the observed and Rogan--Gladen--corrected English-changer shares.}",
"\\end{table}"), "output/tables/tab_validation.tex")
cat("Wrote output/tables/tab_validation.tex\n")

## (3) Examples of the names the n-gram classifier gets wrong.
writeLines(c(
"\\begin{table}[H]",
"\\centering",
"\\caption{Surnames misclassified by the $n$-gram classifier on the held-out test set, by origin.}",
"\\label{tab:misclass_examples}",
"\\begin{tabular}{l l l}",
"\\toprule",
"Origin & Ethnic names misclassified as English & English names misclassified as ethnic \\\\",
"\\midrule",
vapply(results$origin, function(org) {
    sprintf("%s & %s & %s \\\\", org,
            paste(misclass[[org]]$false_pos, collapse = ", "),
            paste(misclass[[org]]$false_neg, collapse = ", "))
}, character(1), USE.NAMES = FALSE),
"\\bottomrule",
"\\end{tabular}",
"\\end{table}"), "output/tables/tab_misclass_examples.tex")
cat("Wrote output/tables/tab_misclass_examples.tex\n")
