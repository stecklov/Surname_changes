## 19_ngram_validation.R
##
## Classifier validation and misclassification correction (SI Section S4).
##
## Three outputs feed the new SI section:
##
## 1. tables/tab_classification_methods.tex
##    Per-origin share of sons' surnames (individuals) and unique surnames
##    classified by the British Surname Index (BSI) vs the n-gram fallback.
##    BSI is used when a surname has >=5 combined occurrences in the pooled
##    training corpus (production rule in 2_process_many_names.R).
##
## 2. tables/tab_misclassified_examples.tex
##    Per-origin illustrative names misclassified in each direction by
##    the held-out n-gram classifier (true-origin -> English, and
##    true-English -> origin).
##
## 3. tables/tab_validation.tex
##    Held-out n-gram validation (name-level 90/10):
##      alpha = Pr(n-gram labels as English | truly origin)
##      beta  = Pr(n-gram labels as origin  | truly English)
##    Hybrid error rates (1 - w_BSI) * {alpha, beta} applied via
##    Rogan-Gladen to correct the observed ethnicity-hiding share; both
##    as % of mismatched changers and as % of all father-son pairs.

library(data.table)
library(textcat)

set.seed(123)

## ---- inputs ----
dt_cls <- fread("data/many_countries_classified.csv")
all_texts <- fread("data/all_texts.csv")
eng_names <- all_texts[origin == "england_1851", lname]
eng_names <- gsub("\\?+", "", eng_names)   # strip IPUMS transcriber ?
eng_names <- eng_names[!is.na(eng_names) & nchar(eng_names) > 2]

origins <- c("Italy", "Germany", "Poland", "Russia", "Greece", "Hungary",
             "Austria", "China", "Japan", "Egypt", "Iran")

fmt_pct <- function(x, d = 1) formatC(100 * x, digits = d, format = "f")

## ============================================================
## (1) Classification method breakdown: BSI vs n-gram
## ============================================================
## Restricted to the mismatched-changer population (ethnicity_hiding +
## ethnicity_retaining) -- the subset whose son's surname classification
## actually drives the English-changer rate.  This makes the BSI% here
## equal to w_BSI in the validation table, so the descriptive split and
## the misclassification correction line up on the same denominator.
method_tab <- dt_cls[origin %in% origins & mismatch == TRUE &
                     change_type %in% c("ethnicity_hiding",
                                        "ethnicity_retaining"),
                     .(n_people    = .N,
                       n_unique    = uniqueN(lname),
                       n_people_BSI = sum(!is.na(eni)),
                       n_unique_BSI = uniqueN(lname[!is.na(eni)])),
                     by = origin]
method_tab[, pct_people_BSI := n_people_BSI / n_people]
method_tab[, pct_unique_BSI := n_unique_BSI / n_unique]
method_tab <- method_tab[order(-pct_people_BSI)]

cat("\n=== (1) Classification method breakdown (sons' surnames) ===\n\n")
print(method_tab[, .(origin,
                     n_people,
                     pct_people_BSI = round(100 * pct_people_BSI, 1),
                     pct_people_ngram = round(100 * (1 - pct_people_BSI), 1),
                     n_unique,
                     pct_unique_BSI = round(100 * pct_unique_BSI, 1),
                     pct_unique_ngram = round(100 * (1 - pct_unique_BSI), 1))])

body_m <- character(nrow(method_tab))
for (i in seq_len(nrow(method_tab))) {
    r <- method_tab[i]
    body_m[i] <- sprintf(
        "%s & %s & %s & %s & %s & %s & %s \\\\",
        r$origin,
        format(r$n_people, big.mark = ","),
        fmt_pct(r$pct_people_BSI),
        fmt_pct(1 - r$pct_people_BSI),
        format(r$n_unique, big.mark = ","),
        fmt_pct(r$pct_unique_BSI),
        fmt_pct(1 - r$pct_unique_BSI))
}

tex_m <- c(
"\\begin{table}[H]",
"\\centering",
"\\caption{Share of sons' surnames classified by the British Surname Index (BSI) vs.\\ the $n$-gram fallback, by origin, restricted to the mismatched-changer population (father--son surname differs; son classified as either ethnicity-hiding or ethnicity-retaining).  This is the subset whose son-surname classification drives the English-changer rate, so the BSI (\\%) column equals $w_{\\mathrm{BSI}}$ in Table~\\ref{tab:validation}.  The hybrid classifier uses the BSI when a surname has at least five occurrences in the pooled (English~$+$~origin) training corpus, and falls back to the $n$-gram classifier otherwise.  Because common surnames are repeated, the BSI covers a larger share of individuals than of unique names.}",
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
body_m,
"\\bottomrule",
"\\end{tabular}",
"\\end{table}")
writeLines(tex_m, "tables/tab_classification_methods.tex")
cat("Wrote tables/tab_classification_methods.tex\n")

## ============================================================
## (2) Held-out validation of the n-gram classifier
## ============================================================

split_pool <- function(nm_vec, test_prob = 0.1) {
    uniq <- unique(nm_vec)
    is_test <- sample(c(TRUE, FALSE), length(uniq), replace = TRUE,
                      prob = c(test_prob, 1 - test_prob))
    list(train = uniq[!is_test], test = uniq[is_test])
}

eng_split <- split_pool(eng_names)
eng_pool_set <- unique(eng_names)

origin_splits <- list()
for (org in origins) {
    fns <- dt_cls[origin == org, father_lname]
    fns <- fns[!is.na(fns) & nchar(fns) > 2]
    ## Drop any surname that also appears in the 1851 English corpus.
    ## Origin = country of birth, not ancestry, so Japan-born children of
    ## American expats (MILLS, SMITH, etc.) would otherwise count as
    ## "truly Japanese" ground-truth and inflate alpha.
    fns <- fns[!(fns %in% eng_pool_set)]
    origin_splits[[org]] <- split_pool(fns)
}

eng_token_set <- unique(eng_split$train)
profile_texts <- list()
profile_texts[["england_1851"]] <- paste(eng_split$train, collapse = " ")
for (org in origins) {
    toks <- origin_splits[[org]]$train
    toks <- toks[!(toks %in% eng_token_set)]
    profile_texts[[org]] <- paste(toks, collapse = " ")
}
train_db <- textcat_profile_db(unlist(profile_texts))

## classify each origin's held-out test set and collect misclassified examples
misclass_examples <- list()
validation_rows <- rbindlist(lapply(origins, function(org) {

    test_origin  <- origin_splits[[org]]$test
    test_english <- eng_split$test
    x <- c(test_origin, test_english)
    truth <- c(rep(org, length(test_origin)),
               rep("england_1851", length(test_english)))

    hat <- textcat(x, p = train_db[c("england_1851", org)])

    ok <- !is.na(hat) & hat != ""
    x <- x[ok]; truth <- truth[ok]; hat <- hat[ok]

    false_pos <- x[truth == org            & hat == "england_1851"]  # origin -> English
    false_neg <- x[truth == "england_1851" & hat == org]            # English -> origin

    pick_examples <- function(vv, n = 3) {
        if (length(vv) == 0) return(rep("---", n))
        s <- sample(vv, min(n, length(vv)))
        c(s, rep("", n - length(s)))
    }
    misclass_examples[[org]] <<- list(
        false_pos = pick_examples(false_pos),
        false_neg = pick_examples(false_neg))

    alpha <- mean(hat[truth == org]            == "england_1851")
    beta  <- mean(hat[truth == "england_1851"] == org)
    acc   <- mean(hat == truth)

    data.table(origin = org,
               n_origin_test  = sum(truth == org),
               n_english_test = sum(truth == "england_1851"),
               alpha = alpha, beta = beta, accuracy = acc)
}))

## ---- Rogan-Gladen correction (hybrid-weighted) ----
## For each origin, p_obs is the observed share of mismatched changers
## whose son's surname is labelled English. w_BSI is the share of those
## changers whose son's surname is classified via the BSI (the remaining
## 1 - w_BSI go through the n-gram classifier, where error is measured).
## Treating BSI error as zero:
##   alpha_hybrid = (1 - w_BSI) * alpha
##   beta_hybrid  = (1 - w_BSI) * beta
## Observed share is rescaled to % of all father-son pairs by multiplying
## by the origin-specific mismatch rate m = Pr(son changes surname).
changers <- dt_cls[origin %in% origins & mismatch == TRUE &
                   change_type %in% c("ethnicity_hiding",
                                      "ethnicity_retaining"),
                   .(n_changers = .N,
                     p_obs = mean(change_type == "ethnicity_hiding"),
                     w_BSI = mean(!is.na(eni))),
                   by = origin]

mismatch_rate <- dt_cls[origin %in% origins,
                        .(mismatch_rate = mean(mismatch)), by = origin]

results <- Reduce(function(a, b) merge(a, b, by = "origin", all.x = TRUE),
                  list(validation_rows, changers, mismatch_rate))

results[, alpha_hybrid := (1 - w_BSI) * alpha]
results[, beta_hybrid  := (1 - w_BSI) * beta]
results[, p_corr := (p_obs - alpha_hybrid) /
                    (1 - alpha_hybrid - beta_hybrid)]
results[, p_corr := pmax(0, pmin(1, p_corr))]

## % of total (all father-son pairs) = changer share × mismatch rate
results[, p_obs_total  := p_obs  * mismatch_rate]
results[, p_corr_total := p_corr * mismatch_rate]

results <- results[order(-accuracy)]

cat("\n=== (2) Held-out n-gram validation & hybrid correction ===\n\n")
print(results[, .(origin,
                  alpha    = round(100 * alpha,         1),
                  beta     = round(100 * beta,          1),
                  acc      = round(100 * accuracy,      1),
                  w_BSI    = round(100 * w_BSI,         1),
                  p_obs    = round(100 * p_obs,         1),
                  p_corr   = round(100 * p_corr,        1),
                  p_obs_t  = round(100 * p_obs_total,   1),
                  p_corr_t = round(100 * p_corr_total,  1))])

fwrite(results, "data/validation_accuracy.csv")

body_v <- character(nrow(results))
for (i in seq_len(nrow(results))) {
    r <- results[i]
    body_v[i] <- sprintf(
        "%s & %d & %s & %s & %s & %s & %s & %s & %s \\\\",
        r$origin,
        r$n_origin_test + r$n_english_test,
        fmt_pct(r$alpha),
        fmt_pct(r$beta),
        fmt_pct(r$w_BSI),
        fmt_pct(r$p_obs),
        fmt_pct(r$p_corr),
        fmt_pct(r$p_obs_total),
        fmt_pct(r$p_corr_total))
}

tex_v <- c(
"\\begin{table}[H]",
"\\centering",
"\\small",
"\\caption{Held-out validation of the $n$-gram branch of the classifier and hybrid misclassification correction. Unique surnames are split 90/10 (name-level) within each origin and within the England-1851 reference corpus; profiles are rebuilt on the 90\\% training set and the held-out 10\\% is classified. $\\alpha$ is the rate at which the $n$-gram labels a truly-origin surname as English; $\\beta$ is the reverse. $w_{\\mathrm{BSI}}$ is the share of mismatched changers whose son's surname is classified by the BSI rather than the $n$-gram. Treating BSI error as zero, the hybrid rates are $(1-w_{\\mathrm{BSI}})\\alpha$ and $(1-w_{\\mathrm{BSI}})\\beta$. $p_{\\mathrm{obs}}$ is the observed ethnicity-hiding share among mismatched changers; $p_{\\mathrm{corr}}$ is the Rogan--Gladen--corrected share. The last two columns rescale both to \\% of all immigrants by multiplying by the origin-specific changer rate.}",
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
body_v,
"\\bottomrule",
"\\end{tabular}",
"\\end{table}")
writeLines(tex_v, "tables/tab_validation.tex")
cat("Wrote tables/tab_validation.tex\n")

## ============================================================
## (3) Misclassified name examples
## ============================================================

## order examples same as method_tab
ex_origins <- results$origin
body_e <- character(length(ex_origins))
for (i in seq_along(ex_origins)) {
    org <- ex_origins[i]
    fp <- misclass_examples[[org]]$false_pos
    fn <- misclass_examples[[org]]$false_neg
    body_e[i] <- sprintf(
        "%s & %s & %s \\\\",
        org,
        paste(fp[fp != ""], collapse = ", "),
        paste(fn[fn != ""], collapse = ", "))
}

tex_e <- c(
"\\begin{table}[H]",
"\\centering",
"\\caption{Illustrative surnames misclassified by the $n$-gram branch on the held-out test set, by origin. Left column: truly-origin surnames that the classifier labelled English (false positives for ethnicity-hiding). Right column: truly-English surnames labelled as the origin.}",
"\\label{tab:misclass_examples}",
"\\begin{tabular}{l l l}",
"\\toprule",
"Origin & Ethnic names misclassified as English & English names misclassified as ethnic \\\\",
"\\midrule",
body_e,
"\\bottomrule",
"\\end{tabular}",
"\\end{table}")
writeLines(tex_e, "tables/tab_misclass_examples.tex")
cat("Wrote tables/tab_misclass_examples.tex\n")

cat("\nDone.\n")
