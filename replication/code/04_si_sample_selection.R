## 04_si_sample_selection.R
## PURPOSE: SI. Account for every foreign-born applicant excluded from the
##          analysis sample, and test whether the ZIP requirement selects on
##          name-changing.
## IN:      data/raw/bunmd_v2.csv, data/derived/classified_sample.csv,
##          bsi_by_origin.rds, ngram_profiles.rds
## OUT:     output/tables/tab_si_origins.tex
##          output/tables/tab_si_zip_missing.tex
##          output/tables/tab_si_birth_cohort.tex
## NOTE:    ~3 min. The only SI script that re-reads the raw BUNMD, which it must:
##          both questions concern applicants 01 excluded, who are in no derived
##          file.
##
## The four SI scripts are independent, and none feeds the main paper:
##   04  the sample      who is excluded, and does exclusion bias the rate
##   05  the classifier  how much of the work each instrument does, and its error
##   06  unobserved      changes that leave no father-son mismatch
##   07  the regression  the specification fit within each origin

library(data.table)
library(textcat)

source("code/functions.R")   ## clean_last_names(), assign_origin(), ORIGINS,
                             ## classify_surnames()

FOREIGN_BPL_MIN <- 15000   ## IPUMS 5-digit BPLD: below this is US-born

dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)


## ============================================================
## Rebuild the sample, holding back the ZIP filters
## ============================================================
## Every screen 01 applies, in the same order, except the two ZIP ones. The
## result contains both the analysis sample and the applicants it excluded.

BUNMD_VARS <- c("ssn", "zip_residence", "lname", "byear",
                "socstate_string", "sex", "bpl", "bpl_string",
                "father_lname", "mother_lname",
                "fname", "father_fname", "mother_fname",
                "race_first", "age_first_application")

if (!exists("bunmd"))
    bunmd <- fread("./data/raw/bunmd_v2.csv", select = BUNMD_VARS)

d <- bunmd[sex == 1]
d <- d[!is.na(bpl) & !is.na(race_first)]
d[, year_first_application := byear + age_first_application]
d <- d[year_first_application %in% 1936:1970]
d <- d[lname != "" & father_lname != "" & mother_lname != "" &
       fname != "" & father_fname != "" & mother_fname != ""]

assign_origin(d)

d[, lname := clean_last_names(lname)]
d[, father_lname := clean_last_names(father_lname)]
d[, mother_lname := clean_last_names(mother_lname)]
d <- d[!is.na(lname) & !is.na(father_lname) & !is.na(mother_lname)]

d <- d[race_first != 2]
d <- d[!(origin == "China" & race_first == 1)]
d <- d[!(origin == "Japan" & race_first == 1)]

## Three states, not two: no ZIP recorded, a ZIP outside the US, or a usable US
## ZIP. The third is the analysis sample. The first two are different exclusions
## and are kept apart.
d[, zip3 := suppressWarnings(as.integer(substr(zip_residence, 1, 3)))]
NON_US_ZIP3 <- c(6:9, 90:98, 340, 962:966, 969)
d[, zip_status := fcase(
    zip_residence == "",                                    "missing",
    is.na(zip3) | zip3 < 5 | zip3 %in% NON_US_ZIP3,         "non-US",
    default =                                               "US")]

cat("\n=== ZIP status, all screens except ZIP applied ===\n")
print(d[, .N, by = zip_status][order(-N)])


## ============================================================
## 1. Table S1 -- foreign-born applicants by country of birth
## ============================================================
## Counts are computed; the labels and exclusion reasons are editorial.
##
## Denominator: foreign-born applicants clearing every screen including the ZIP
## one, plus separate rows for those excluded only on territory or ZIP, so the
## parts sum to the foreign-born total.

foreign <- d[bpl >= FOREIGN_BPL_MIN]
in_us_state <- foreign$socstate_string %in% c(state.name, "District of Columbia")

n_territory <- sum(foreign$zip_status == "US" & !in_us_state)
eligible    <- foreign[zip_status == "US" & in_us_state]
n_no_us_zip <- nrow(foreign) - nrow(eligible) - n_territory

panel_a <- eligible[!is.na(origin), .(N = .N), by = origin][order(-N)]
setnames(panel_a, "origin", "label")
panel_a[label == "Russia", label := "Russia/USSR"]

## Origins excluded by design, each with the reason.
excluded_reasons <- data.table(
    bpl_string = c("Mexico", "Canada", "Cuba", "England", "Ireland",
                   "Philippines", "Portugal", "Yugoslavia",
                   "Czechoslovakia", "Netherlands"),
    reason = c("Spanish surname convention (paternal $+$ maternal)",
               "Majority English-speaking",
               "Spanish surname convention",
               "Reference population defining ``English''",
               "English-speaking",
               "Hispanic-origin naming following Spanish colonization",
               "No $n$-gram profile built; small analytic cell",
               "Heterogeneous multi-ethnic origin",
               "No $n$-gram profile built; small analytic cell",
               "Dutch name patterns overlap German and English"))

panel_b <- merge(excluded_reasons,
                 eligible[is.na(origin), .(N = .N), by = bpl_string],
                 by = "bpl_string", all.x = TRUE)[order(-N)]

total_foreign  <- nrow(foreign)
n_other        <- total_foreign - sum(panel_a$N) - sum(panel_b$N) -
                  n_territory - n_no_us_zip

cat(sprintf("\nForeign-born applicants: %s\n", format(total_foreign, big.mark = ",")))
cat(sprintf("  analysed (11 origins): %s\n", format(sum(panel_a$N), big.mark = ",")))
cat(sprintf("  named exclusions:      %s\n", format(sum(panel_b$N), big.mark = ",")))
cat(sprintf("  US territory:          %s\n", format(n_territory, big.mark = ",")))
cat(sprintf("  no usable US ZIP:      %s\n", format(n_no_us_zip, big.mark = ",")))
cat(sprintf("  all other origins:     %s\n", format(n_other, big.mark = ",")))
stopifnot(n_other >= 0)

fmt <- function(x) formatC(x, format = "d", big.mark = "{,}")

writeLines(c(
"\\begin{table}[H]",
"\\centering",
"\\small",
paste("\\caption{Foreign-born male applicants filing a first SS-5 between 1936",
      "and 1970, by country of birth. Panel (a) is the analysis sample. Panel",
      "(b) lists origins excluded by design, with the reason. The remaining",
      "rows account for the difference, so the parts sum to the total.}"),
"\\label{tab:si_origins}",
"\\begin{tabular}{l r l}",
"\\toprule",
"Country of birth & $N$ & Reason for exclusion \\\\",
"\\midrule",
"\\multicolumn{3}{l}{\\textit{(a) Analysed}} \\\\",
sprintf("\\quad %-14s & %s & \\\\", panel_a$label, fmt(panel_a$N)),
sprintf("\\quad \\textit{Subtotal} & %s & \\\\", fmt(sum(panel_a$N))),
"\\midrule",
"\\multicolumn{3}{l}{\\textit{(b) Excluded by design}} \\\\",
sprintf("\\quad %-14s & %s & %s \\\\", panel_b$bpl_string, fmt(panel_b$N),
        panel_b$reason),
"\\midrule",
sprintf("\\quad Other origins & %s & Not individually tabulated \\\\", fmt(n_other)),
sprintf("\\quad US territory & %s & No census division \\\\", fmt(n_territory)),
sprintf("\\quad No usable US ZIP & %s & Residence not identifiable \\\\",
        fmt(n_no_us_zip)),
"\\midrule",
sprintf("\\textbf{Total foreign-born} & %s & \\\\", fmt(total_foreign)),
"\\bottomrule",
"\\end{tabular}",
"\\end{table}"), "output/tables/tab_si_origins.tex")
cat("Wrote output/tables/tab_si_origins.tex\n")


## ============================================================
## 2. Is the ZIP requirement selecting on name-changing?
## ============================================================
## The ZIP requirement is the binding constraint on sample size. If the
## applicants it drops changed names at a higher rate than those it keeps, the
## reported rate is inflated by selection.
##
## The zip-missing records are classified with the classifier 02 fitted, reloaded
## from disk rather than refitted, so the comparison is not confounded by a
## change of instrument. Analysis origins only, the classifier being per-origin.

bsi_by_origin  <- readRDS("data/derived/bsi_by_origin.rds")
ngram_profiles <- readRDS("data/derived/ngram_profiles.rds")

compare <- d[!is.na(origin) & zip_status %in% c("US", "missing") &
             socstate_string %in% c(state.name, "District of Columbia")]
compare[, mismatch := father_lname != lname]

## Only the changers are classified, as in 02.
compare[, surname_class := NA_character_]
for (this_origin in ORIGINS) {
    rows <- compare[, which(origin == this_origin & mismatch)]
    compare[rows, surname_class := classify_surnames(
        lname, this_origin, ngram_profiles, bsi_by_origin)]
}
compare[, english_changer := as.integer(!is.na(surname_class) &
                                        surname_class == "english")]

zip_gap <- dcast(compare[, .(N = .N, rate = 100 * mean(english_changer)),
                         by = .(origin, zip_status)],
                 origin ~ zip_status, value.var = c("N", "rate"))
zip_gap[, difference := rate_missing - rate_US]
zip_gap <- zip_gap[order(difference)]

pooled <- compare[, .(N = .N, rate = 100 * mean(english_changer)), by = zip_status]

cat("\n=== English-changer rate, ZIP present vs ZIP missing ===\n")
print(zip_gap[, .(origin, N_US, rate_US = round(rate_US, 2),
                  N_missing, rate_missing = round(rate_missing, 2),
                  difference = round(difference, 2))])
print(pooled)
cat(sprintf("\nPooled difference (missing - present): %+.2f pp\n",
            pooled[zip_status == "missing", rate] -
            pooled[zip_status == "US", rate]))
cat("A negative difference means the excluded group changed names LESS often,\n")
cat("so the ZIP requirement is conservative rather than inflationary.\n")

writeLines(c(
"\\begin{table}[H]",
"\\centering",
"\\small",
paste("\\caption{English-changer rates among applicants with and without a",
      "recorded residence ZIP. The zip-missing records are classified with the",
      "classifier fitted on the zip-present data, unrefitted. A negative",
      "difference means the excluded applicants changed names less often than",
      "those retained.}"),
"\\label{tab:si_zip_missing}",
"\\begin{tabular}{l r r r r r}",
"\\toprule",
" & \\multicolumn{2}{c}{ZIP present} & \\multicolumn{2}{c}{ZIP missing} & \\\\",
"\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
"Origin & $N$ & \\% & $N$ & \\% & Difference \\\\",
"\\midrule",
sprintf("%-8s & %s & %.2f & %s & %.2f & %+.2f \\\\",
        zip_gap$origin, fmt(zip_gap$N_US), zip_gap$rate_US,
        fmt(zip_gap$N_missing), zip_gap$rate_missing, zip_gap$difference),
"\\midrule",
sprintf("Pooled & %s & %.2f & %s & %.2f & %+.2f \\\\",
        fmt(pooled[zip_status == "US", N]), pooled[zip_status == "US", rate],
        fmt(pooled[zip_status == "missing", N]),
        pooled[zip_status == "missing", rate],
        pooled[zip_status == "missing", rate] - pooled[zip_status == "US", rate]),
"\\bottomrule",
"\\end{tabular}",
"\\end{table}"), "output/tables/tab_si_zip_missing.tex")
cat("Wrote output/tables/tab_si_zip_missing.tex\n")

rm(bunmd, d, compare); invisible(gc())


## ============================================================
## 3. English-changing by birth cohort
## ============================================================
## Application cohort is in the regression; birth cohort is its complement. The
## two are not interchangeable, since age at application varies. Read off the
## analysis sample, so this section needs no raw data.

analysis <- fread("data/derived/classified_sample.csv")
analysis[, english_changer := as.integer(change_type == "english_changer")]

## Decade bins from 1901, earlier years pooled: splitting the 19th century into
## decades gives cells of a few dozen applicants.
analysis[, birth_bin := cut(byear,
                            breaks = c(1870, 1900, 1910, 1920, 1930, 1940, 1950),
                            labels = c("1871-1900", "1901-10", "1911-20",
                                       "1921-30", "1931-40", "1941-50"),
                            right = TRUE, include.lowest = TRUE)]

## Birth years outside 1871-1950 are counted rather than silently dropped to NA
## by cut().
cat(sprintf("\nBirth years outside 1871-1950: %d of %d\n",
            sum(is.na(analysis$birth_bin)), nrow(analysis)))

cohort <- analysis[!is.na(birth_bin),
                   .(N = .N, rate = 100 * mean(english_changer),
                     mean_age = mean(age_first_application)),
                   by = birth_bin][order(birth_bin)]

cat("\n=== English-changer rate by birth cohort ===\n")
print(cohort[, .(birth_bin, N, rate = round(rate, 2),
                 mean_age = round(mean_age, 1))])

writeLines(c(
"\\begin{table}[H]",
"\\centering",
paste("\\caption{English-changer rate by birth cohort, unadjusted. Mean age at",
      "application is shown because birth cohort and application cohort are not",
      "interchangeable: later-born applicants filed younger.}"),
"\\label{tab:si_birth_cohort}",
"\\begin{tabular}{l r r r}",
"\\toprule",
"Birth cohort & $N$ & English changers (\\%) & Mean age at SS-5 \\\\",
"\\midrule",
sprintf("%-10s & %s & %.2f & %.1f \\\\",
        as.character(cohort$birth_bin), fmt(cohort$N),
        cohort$rate, cohort$mean_age),
"\\bottomrule",
"\\end{tabular}",
"\\end{table}"), "output/tables/tab_si_birth_cohort.tex")
cat("Wrote output/tables/tab_si_birth_cohort.tex\n")
