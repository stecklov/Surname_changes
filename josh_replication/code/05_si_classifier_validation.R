## 05_si_classifier_validation.R -- SI: is the measurement right, and how wrong
## is it?
##
## Reads   data/derived/classified_sample.csv, bsi_by_origin.rds,
##         english_reference.csv
## Writes  output/tables/tab_si_bsi_share.tex
##         output/tables/tab_si_validation.tex
##         output/tables/tab_si_corpus_overlap.tex
##
## Second of four SI scripts (see 04 for the set). Two questions: how much of the
## work each of the two instruments does, and how often the fallible one is
## wrong. The answer to the second feeds a corrected rate, so this is the file
## that says how much to trust the headline number.
##
## The logic throughout: BSI counts actual bearers in a large corpus, so we treat
## it as exact. The n-gram infers from spelling, so it is the only source of
## error. That makes the hybrid's error rate the n-gram's error rate scaled by
## how much of the work the n-gram does.

library(data.table)
library(textcat)

source("code/functions.R")   ## clean_last_names(), ORIGINS

## The 90/10 split below is genuinely random, unlike anything in 01-03. Seeded
## per origin inside the loop, so adding or reordering an origin cannot change
## another origin's split.
SPLIT_TEST_FRACTION <- 0.10

dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

d                <- fread("data/derived/classified_sample.csv")
bsi_by_origin    <- readRDS("data/derived/bsi_by_origin.rds")
english_surnames <- fread("data/derived/english_reference.csv")$lname

## The changers are the population that matters here: their surname
## classification is what decides the English-changer rate. Where father and son
## share a name, no classification was needed and none was made.
changers <- d[mismatch == TRUE]
cat(sprintf("Changers: %s of %s applicants (%.1f%%)\n",
            format(nrow(changers), big.mark = ","),
            format(nrow(d), big.mark = ","), 100 * nrow(changers) / nrow(d)))


## ============================================================
## 1. How much of the work BSI does
## ============================================================
## A surname is BSI-scored if it appears in that origin's BSI vector. Reported
## by individuals and by unique surnames, because the two differ a lot: BSI
## covers the common names, so it reaches far more people than names.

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
## Split unique surnames 90/10, refit the profiles on the 90%, classify the
## held-out 10%. Unique surnames rather than people, so a common name cannot
## appear in both training and test.
##
##   alpha = Pr(labelled English | truly origin)
##   beta  = Pr(labelled origin  | truly English)
##
## Surnames appearing in BOTH corpora are dropped before splitting. Origin is
## country of birth, not ancestry, so a Japan-born child of American
## missionaries named MILLS would otherwise be "truly Japanese" ground truth and
## inflate alpha.

english_set <- unique(english_surnames)

split_in_two <- function(surnames, seed) {
    unique_names <- unique(surnames[!is.na(surnames)])
    set.seed(seed)
    is_test <- runif(length(unique_names)) < SPLIT_TEST_FRACTION
    list(train = unique_names[!is_test], test = unique_names[is_test])
}

## The English corpus is split once and reused, so every origin is tested
## against the same English hold-out.
english_split <- split_in_two(english_surnames, seed = 1)

validate_one_origin <- function(this_origin) {
    own <- d[origin == this_origin, father_lname]
    own <- own[!is.na(own) & !(own %in% english_set)]
    own_split <- split_in_two(own, seed = 1 + match(this_origin, ORIGINS))

    ## Refit on the training halves only. This is a different, smaller profile
    ## than 02 fits -- that is the point.
    train_profiles <- textcat_profile_db(c(
        england_1851 = paste(english_split$train, collapse = " "),
        setNames(list(paste(own_split$train, collapse = " ")), this_origin)))

    test_names <- c(own_split$test, english_split$test)
    truth      <- rep(c(this_origin, "england_1851"),
                      c(length(own_split$test), length(english_split$test)))
    predicted  <- textcat(test_names, p = train_profiles)

    ## textcat returns NA when it cannot decide; those are dropped rather than
    ## scored, so alpha and beta describe decisions actually made.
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
## The n-gram's error rates apply only to the share of names it actually
## decides, so scale them by (1 - BSI share). Then invert the observed rate:
##
##   p_corrected = (p_observed - alpha_hybrid) / (1 - alpha_hybrid - beta_hybrid)
##
## This is the Rogan-Gladen correction. alpha (origin names called English)
## inflates the observed rate, beta (English names called origin) deflates it.
##
## DENOMINATOR. The correction has to be applied on the population the classifier
## actually acts on -- the CHANGERS. alpha is "given a truly-origin surname, how
## often is it called English", and only changers ever had a surname classified.
## Applied instead to the rate among all applicants it is nonsense: alpha_hybrid
## for Germany is 0.117 against an all-applicant rate of 0.039, so the formula
## returns a negative "true" rate, as though every observed changer were an
## error. Correct among changers, then multiply back by the changer rate.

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

## A corrected share outside [0, 1] means the error rates cannot be reconciled
## with what was observed, which would invalidate the table rather than just
## look odd. Fail rather than print it.
stopifnot(all(validation$p_corr_changers > 0 & validation$p_corr_changers < 1))

## TWO CORRECTIONS, OPPOSITE DIRECTIONS. The correction here lowers the rate
## (alpha exceeds beta for every origin, so the n-gram invents more English
## changers than it misses), while the ROSS multiplier in 06 raises it. They are
## separate biases -- measurement error in what we see, versus changes we cannot
## see at all -- and they partly offset. Do not apply one and call it the net
## adjustment, and do not stack them without saying so.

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
## Illustrative, not evidence. Printed to the console for the SI prose to quote
## a few of, rather than tabulated.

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
## corpus (step 3 of 02_classify_names.R). All 11 origins with denominators, so
## a small-pool origin is not read as a heavily-Americanized one.
##
## The high rows are three different mechanisms and should not be read as one:
## China is largely a romanization collision (LEE), Iran and Egypt are small-pool
## effects, and the frequently-dropped names are often authentic origin surnames
## -- FISCHER for Germany, KISS for Hungary, KLEIN for Austria. Only the
## German/Austrian/Hungarian rows plausibly reflect back-reported Americanization.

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
