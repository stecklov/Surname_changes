## 05_si_classifier_validation.R
## PURPOSE: SI. Measure how much of the classification each instrument does, how
##          often the n-gram is wrong on held-out names, and correct the
##          observed rate for that error.
## IN:      data/derived/classified_sample.csv, bsi_by_origin.rds,
##          english_reference.csv
## OUT:     output/tables/tab_si_bsi_share.tex
##          output/tables/tab_si_validation.tex
##          output/tables/tab_si_corpus_overlap.tex
## NOTE:    ~15s. Contains the only random draw in the package, see below.
##
## BSI counts bearers in a large corpus and is treated as exact; the n-gram
## infers from spelling and is the only source of error. The hybrid error rate is
## therefore the n-gram error rate scaled by the share of names it decides.

library(data.table)
library(textcat)

source("code/functions.R")   ## clean_last_names(), ORIGINS

## The 90/10 split is seeded per origin inside the loop, so adding or reordering
## an origin cannot change another origin's split.
SPLIT_TEST_FRACTION <- 0.10

dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

d                <- fread("data/derived/classified_sample.csv")
bsi_by_origin    <- readRDS("data/derived/bsi_by_origin.rds")
english_surnames <- fread("data/derived/english_reference.csv")$lname

## Changers are the relevant population: their surname classification decides
## the English-changer rate. No classification was made where father and son
## share a name.
changers <- d[mismatch == TRUE]
cat(sprintf("Changers: %s of %s applicants (%.1f%%)\n",
            format(nrow(changers), big.mark = ","),
            format(nrow(d), big.mark = ","), 100 * nrow(changers) / nrow(d)))


## ============================================================
## 1. How much of the work BSI does
## ============================================================
## A surname is BSI-scored if it appears in that origin's BSI vector. Reported by
## individuals and by unique surnames: BSI covers the common names, so it reaches
## more people than names.

has_bsi <- function(surnames, this_origin)
    surnames %in% names(bsi_by_origin[[this_origin]])

bsi_share <- changers[, {
    scored <- has_bsi(lname, .BY$origin)
    .(n_people      = .N,
      pct_people    = 100 * mean(scored),
      n_unique      = uniqueN(lname),
      pct_unique    = 100 * mean(unique(lname) %in% names(bsi_by_origin[[.BY$origin]])))
}, by = origin][order(-pct_people)]

cat("\n=== BSI vs n-gram, share of changers classified by each ===\n")
print(bsi_share[, .(origin, n_people, pct_people = round(pct_people, 1),
                    n_unique, pct_unique = round(pct_unique, 1))])

writeLines(c(
"\\begin{table}[H]",
"\\centering",
paste("\\caption{Share of changers' surnames classified by the British Surname",
      "Index (BSI) rather than the $n$-gram fallback, by country of birth.",
      "BSI covers a larger share of individuals than of unique surnames",
      "because common surnames recur.}"),
"\\label{tab:si_bsi_share}",
"\\begin{tabular}{l r r r r}",
"\\toprule",
" & \\multicolumn{2}{c}{Individuals} & \\multicolumn{2}{c}{Unique surnames} \\\\",
"\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
"Origin & $N$ & BSI (\\%) & $N$ & BSI (\\%) \\\\",
"\\midrule",
sprintf("%-8s & %s & %.1f & %s & %.1f \\\\",
        bsi_share$origin,
        formatC(bsi_share$n_people, format = "d", big.mark = "{,}"),
        bsi_share$pct_people,
        formatC(bsi_share$n_unique, format = "d", big.mark = "{,}"),
        bsi_share$pct_unique),
"\\bottomrule",
"\\end{tabular}",
"\\end{table}"), "output/tables/tab_si_bsi_share.tex")
cat("Wrote output/tables/tab_si_bsi_share.tex\n")


## ============================================================
## 2. Held-out validation of the n-gram
## ============================================================
## Unique surnames split 90/10, profiles refit on the 90%, the held-out 10%
## classified. Unique surnames rather than people, so a common name cannot appear
## in both training and test.
##
##   alpha = Pr(labelled English | truly origin)
##   beta  = Pr(labelled origin  | truly English)
##
## Surnames present in both corpora are dropped before splitting. Origin is
## country of birth, not ancestry, so a Japan-born child of American missionaries
## named MILLS would otherwise count as truly Japanese ground truth.

english_set <- unique(english_surnames)

split_in_two <- function(surnames, seed) {
    unique_names <- unique(surnames[!is.na(surnames)])
    set.seed(seed)
    is_test <- runif(length(unique_names)) < SPLIT_TEST_FRACTION
    list(train = unique_names[!is_test], test = unique_names[is_test])
}

## Split once and reused, so every origin is tested against the same hold-out.
english_split <- split_in_two(english_surnames, seed = 1)

validate_one_origin <- function(this_origin) {
    own <- d[origin == this_origin, father_lname]
    own <- own[!is.na(own) & !(own %in% english_set)]
    own_split <- split_in_two(own, seed = 1 + match(this_origin, ORIGINS))

    ## Refit on the training halves only: a smaller profile than 02 fits.
    train_profiles <- textcat_profile_db(c(
        england_1851 = paste(english_split$train, collapse = " "),
        setNames(list(paste(own_split$train, collapse = " ")), this_origin)))

    test_names <- c(own_split$test, english_split$test)
    truth      <- rep(c(this_origin, "england_1851"),
                      c(length(own_split$test), length(english_split$test)))
    predicted  <- textcat(test_names, p = train_profiles)

    ## textcat returns NA when it cannot decide. Those are dropped, so alpha and
    ## beta describe decisions actually made.
    decided <- !is.na(predicted)
    truth <- truth[decided]; predicted <- predicted[decided]

    data.table(
        origin = this_origin,
        n_test_origin  = sum(truth == this_origin),
        n_test_english = sum(truth == "england_1851"),
        alpha = mean(predicted[truth == this_origin]   == "england_1851"),
        beta  = mean(predicted[truth == "england_1851"] == this_origin))
}

validation <- rbindlist(lapply(ORIGINS, validate_one_origin))


## ============================================================
## 3. Misclassification correction
## ============================================================
## The n-gram's error rates apply only to the names it decides, so they are
## scaled by (1 - BSI share). Inverting the observed rate then gives the
## Rogan-Gladen correction:
##
##   p_corrected = (p_observed - alpha_hybrid) / (1 - alpha_hybrid - beta_hybrid)
##
## alpha inflates the observed rate, beta deflates it.
##
## The correction is applied among changers, the population whose surnames were
## classified, and then rescaled by the changer rate. Applied to the rate among
## all applicants it returns a negative rate, because alpha_hybrid exceeds the
## all-applicant rate.

validation <- merge(validation, bsi_share[, .(origin, pct_people)], by = "origin")
validation[, ngram_weight := 1 - pct_people / 100]
validation[, `:=`(alpha_hybrid = ngram_weight * alpha,
                  beta_hybrid  = ngram_weight * beta)]

observed <- d[, .(changer_rate = mean(mismatch),
                  p_obs_all    = mean(change_type == "english_changer")), by = origin]
observed[, p_obs_changers := p_obs_all / changer_rate]

validation <- merge(validation, observed, by = "origin")
validation[, p_corr_changers := (p_obs_changers - alpha_hybrid) /
                                (1 - alpha_hybrid - beta_hybrid)]
validation[, p_corr_all := p_corr_changers * changer_rate]
validation <- validation[order(-p_obs_all)]

## A corrected share outside [0, 1] cannot be reconciled with what was observed.
stopifnot(all(validation$p_corr_changers > 0 & validation$p_corr_changers < 1))

## This correction lowers the rate, since alpha exceeds beta for every origin.
## The ROSS multiplier in 06 raises it. The two are separate biases, measurement
## error against unobserved change, and are not a single net adjustment.

cat("\n=== Held-out n-gram error and corrected rates ===\n")
print(validation[, .(origin,
                     alpha = round(alpha, 3), beta = round(beta, 3),
                     w_ngram = round(ngram_weight, 3),
                     alpha_h = round(alpha_hybrid, 4),
                     beta_h  = round(beta_hybrid, 4),
                     obs_chg  = round(100 * p_obs_changers, 1),
                     corr_chg = round(100 * p_corr_changers, 1),
                     obs_all  = round(100 * p_obs_all, 2),
                     corr_all = round(100 * p_corr_all, 2))])

writeLines(c(
"\\begin{table}[H]",
"\\centering",
"\\small",
paste("\\caption{Held-out $n$-gram misclassification and the corrected",
      "English-changer rate. $\\alpha$: rate at which a truly-origin surname is",
      "labelled English; $\\beta$: the reverse. $w_{n\\text{-gram}}$: share of",
      "changers the $n$-gram decides. Hybrid rates are $w_{n\\text{-gram}}$",
      "times the held-out rates, since BSI is taken as exact. The correction is",
      "applied among changers, the population whose surnames were classified,",
      "then rescaled by each origin's changer rate to give a share of all",
      "applicants. All entries in percent.}"),
"\\label{tab:si_validation}",
"\\begin{tabular}{l r r r r r r r r r}",
"\\toprule",
" & & & & & & \\multicolumn{2}{c}{Among changers} & \\multicolumn{2}{c}{All applicants} \\\\",
"\\cmidrule(lr){7-8}\\cmidrule(lr){9-10}",
"Origin & $\\alpha$ & $\\beta$ & $w_{n\\text{-gram}}$ & $\\alpha_h$ & $\\beta_h$ &",
"  obs. & corr. & obs. & corr. \\\\",
"\\midrule",
sprintf("%-8s & %.3f & %.3f & %.3f & %.4f & %.4f & %.1f & %.1f & %.2f & %.2f \\\\",
        validation$origin, validation$alpha, validation$beta,
        validation$ngram_weight, validation$alpha_hybrid, validation$beta_hybrid,
        100 * validation$p_obs_changers, 100 * validation$p_corr_changers,
        100 * validation$p_obs_all, 100 * validation$p_corr_all),
"\\bottomrule",
"\\end{tabular}",
"\\end{table}"), "output/tables/tab_si_validation.tex")
cat("Wrote output/tables/tab_si_validation.tex\n")


## ============================================================
## 4. Examples the n-gram gets wrong
## ============================================================
## Illustrative, not evidence. Printed rather than tabulated.

cat("\n=== Held-out names the n-gram misreads (up to 5 each way) ===\n")
for (this_origin in ORIGINS) {
    own <- d[origin == this_origin, father_lname]
    own <- own[!is.na(own) & !(own %in% english_set)]
    own_split <- split_in_two(own, seed = 1 + match(this_origin, ORIGINS))

    train_profiles <- textcat_profile_db(c(
        england_1851 = paste(english_split$train, collapse = " "),
        setNames(list(paste(own_split$train, collapse = " ")), this_origin)))

    called_english <- own_split$test[
        which(textcat(own_split$test, p = train_profiles) == "england_1851")]
    called_origin <- english_split$test[
        which(textcat(english_split$test, p = train_profiles) == this_origin)]

    cat(sprintf("  %-8s origin read as English: %s\n", this_origin,
                paste(head(called_english, 5), collapse = ", ")))
    cat(sprintf("  %-8s English read as origin: %s\n", "",
                paste(head(called_origin, 5), collapse = ", ")))
}


## ============================================================
## 5. Corpus overlap
## ============================================================
## Share of each origin's n-gram profile dropped for appearing in the England
## corpus (step 3 of 02_classify_names.R). Reported with denominators for all 11
## origins, since a small pool inflates the share.
##
## The largest shares arise from different mechanisms: romanization collisions,
## small pools, and authentic origin surnames that are also English (FISCHER,
## KISS, KLEIN). They are not interchangeable evidence of Americanization.

overlap <- rbindlist(lapply(ORIGINS, function(this_origin) {
    own <- d[origin == this_origin, father_lname]
    own <- own[!is.na(own)]
    dropped <- own[own %in% english_set]
    top <- sort(table(dropped), decreasing = TRUE)
    data.table(origin = this_origin,
               n_total = length(own), n_dropped = length(dropped),
               pct = 100 * length(dropped) / length(own),
               top_names = paste(names(head(top, 3)), collapse = ", "))
}))[order(pct)]

cat("\n=== Profile names dropped as English ===\n")
print(overlap)

writeLines(c(
"\\begin{table}[H]",
"\\centering",
paste("\\caption{Share of each origin's $n$-gram training names dropped for",
      "also appearing in the England-1851 corpus, with the three most",
      "frequently dropped surnames.}"),
"\\label{tab:si_corpus_overlap}",
"\\begin{tabular}{l r r r l}",
"\\toprule",
"Origin & Names & Dropped & \\% & Most frequent \\\\",
"\\midrule",
sprintf("%-8s & %s & %s & %.1f & %s \\\\",
        overlap$origin,
        formatC(overlap$n_total,   format = "d", big.mark = "{,}"),
        formatC(overlap$n_dropped, format = "d", big.mark = "{,}"),
        overlap$pct, overlap$top_names),
"\\bottomrule",
"\\end{tabular}",
"\\end{table}"), "output/tables/tab_si_corpus_overlap.tex")
cat("Wrote output/tables/tab_si_corpus_overlap.tex\n")
