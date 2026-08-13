## 15c_zip_missing_changers.R
##
## Are the 4.16M records dropped for missing ZIP systematically
## different on name-changing? Apply the main-analysis classifier to
## zip-missing records and compare English-changer rates with the
## zip-present analytic sample, by origin.
##
## Strategy:
##   - Replay the n2 -> n3 funnel WITHOUT the ZIP filter.
##   - Keep the zip_missing flag alongside the zip_present records.
##   - Clean names identically.
##   - Reuse the saved classifier artifacts (ngram_profile_db.rds,
##     eni_vectors.rds) from the main pipeline so both groups are
##     scored by the same classifier trained on the zip-present data.
##   - Compare mismatch and English-changer rates by origin x zip_status.
##
## Output:
##   data/zip_missing_changers.csv

library(data.table)
library(textcat)

## Input locations (BUNMD_CSV, OASDI_CSV) -- see R/config.R
source("R/config.R")

stopifnot(file.exists("data/ngram_profile_db.rds"),
          file.exists("data/eni_vectors.rds"))

myvars <- c("ssn", "zip_residence", "lname", "fname", "byear",
            "socstate", "sex", "bpl", "bpl_string",
            "father_lname", "father_fname", "race_first",
            "mother_lname", "age_first_application")

cat("Loading BUNMD v2...\n")
bunmd <- fread(BUNMD_CSV, select = myvars)

bunmd <- bunmd[sex == 1]
bunmd[, year_first_application := byear + age_first_application]
bunmd <- bunmd[year_first_application %in% 1936:1970]

## n3 WITHOUT the ZIP filter (everything else matches 15_bunmd_funnel_counts.R)
bunmd <- bunmd[!is.na(bpl) &
               !is.na(race_first) &
               !is.na(socstate) &
               !is.na(age_first_application) &
               nchar(lname) > 1 &
               nchar(father_lname) > 1 &
               nchar(mother_lname) > 1]

bunmd[, zip_missing := is.na(zip_residence) | zip_residence == ""]

cat(sprintf("After n3-without-ZIP: %d (zip_present %d, zip_missing %d)\n",
            nrow(bunmd), sum(!bunmd$zip_missing), sum(bunmd$zip_missing)))

## foreign-born
bunmd <- bunmd[bpl >= 15000]

## origin grouping (same as 01_data_prep.R / 15_bunmd_funnel_counts.R)
bunmd[bpl_string == "Iran",                 origin := "Iran"]
bunmd[bpl_string == "Egypt/United Arab Rep.", origin := "Egypt"]
bunmd[bpl_string == "Italy",                origin := "Italy"]
bunmd[bpl_string == "Greece",               origin := "Greece"]
bunmd[bpl_string == "Turkey Greece",        origin := "Greece"]
bunmd[grepl("Germany", bpl_string),          origin := "Germany"]
bunmd[bpl_string == "Poland",               origin := "Poland"]
bunmd[bpl_string == "Austria-Hungary",       origin := "Hungary"]
bunmd[bpl_string == "Austria",              origin := "Austria"]
bunmd[grepl("Russia", bpl_string),           origin := "Russia"]
bunmd[bpl_string == "Japan",                origin := "Japan"]
bunmd[bpl_string == "China",                origin := "China"]

## race drops
bunmd[, todrop := FALSE]
bunmd[race_first == 2, todrop := TRUE]
bunmd[origin %in% c("Japan", "China") & race_first == 1, todrop := TRUE]
bunmd <- bunmd[todrop == FALSE]

selected_11 <- c("Italy", "Greece", "Germany", "Poland", "Hungary",
                  "Austria", "Russia", "Japan", "China", "Egypt", "Iran")
bunmd <- bunmd[origin %in% selected_11]

cat(sprintf("\nForeign-born, 11 origins: %d (zip_present %d, zip_missing %d)\n",
            nrow(bunmd), sum(!bunmd$zip_missing), sum(bunmd$zip_missing)))

## ============================================================
## Clean names identically to 02_process_many_names.R
## ============================================================
clean_last_names <- function(w) {
    w[w == "" | w == "UNK" | w == "UNKNOWN"] <- NA
    w <- gsub(" (JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("(JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("[-'/*%]", "", w)
    w <- gsub("\\?+", "", w)
    w <- gsub(" ", "", w)
    w[!is.na(w) & nchar(w) < 3] <- NA
    w
}

bunmd[, father_lname := clean_last_names(father_lname)]
bunmd[, lname        := clean_last_names(lname)]
bunmd[, mother_lname := clean_last_names(mother_lname)]
bunmd <- bunmd[!is.na(lname) & !is.na(father_lname)]

bunmd[, mismatch := father_lname != lname]

## ============================================================
## Classify son's surname with saved main-pipeline artifacts
## ============================================================
full_db     <- readRDS("data/ngram_profile_db.rds")
eni_vectors <- readRDS("data/eni_vectors.rds")

bunmd[, eni := NA_real_]
bunmd[, eni_origin_hat := NA_character_]
bunmd[, origin_hat := NA_character_]

for (org in selected_11) {
    cat("  classify:", org, "\n")
    eni_vec <- eni_vectors[[org]]
    bunmd[origin == org, eni := eni_vec[lname]]
    bunmd[origin == org, eni_origin_hat :=
              ifelse(eni > 0.5, "england_1851", org)]
    this_db <- full_db[c("england_1851", org)]
    bunmd[origin == org, origin_hat := textcat(lname, p = this_db)]
}

## Hybrid: ENI where available, n-gram fallback; conservative default = origin
bunmd[, origin_tilde := ifelse(!is.na(eni), eni_origin_hat, origin_hat)]
bunmd[is.na(origin_tilde) | origin_tilde == "", origin_tilde := origin]

## English-changer = observed mismatch + son's name classified English
bunmd[, english_changer := mismatch == TRUE &
                           origin_tilde == "england_1851"]

## ============================================================
## Compare zip_present vs zip_missing
## ============================================================
cat("\n=== Mismatch and English-changer rates by origin x zip_status ===\n")

summary_tab <- bunmd[, .(
    N              = .N,
    pct_mismatch   = round(100 * mean(mismatch), 2),
    pct_eng_change = round(100 * mean(english_changer), 2)),
    by = .(origin, zip_missing)][order(origin, zip_missing)]

print(summary_tab, nrows = 100)

## wide form for direct comparison
wide <- dcast(summary_tab, origin ~ zip_missing,
              value.var = c("N", "pct_mismatch", "pct_eng_change"))
setnames(wide,
         c("N_FALSE", "N_TRUE",
           "pct_mismatch_FALSE", "pct_mismatch_TRUE",
           "pct_eng_change_FALSE", "pct_eng_change_TRUE"),
         c("N_zip", "N_nozip",
           "pct_mismatch_zip", "pct_mismatch_nozip",
           "pct_engch_zip",    "pct_engch_nozip"))

wide[, diff_mismatch := round(pct_mismatch_nozip - pct_mismatch_zip, 2)]
wide[, diff_engch    := round(pct_engch_nozip    - pct_engch_zip,    2)]
setorder(wide, -N_zip)

cat("\n=== Wide comparison (zip-present vs zip-missing) ===\n")
print(wide, nrows = 100)

## pooled
pooled <- bunmd[, .(
    N            = .N,
    pct_mismatch = round(100 * mean(mismatch), 2),
    pct_engch    = round(100 * mean(english_changer), 2)),
    by = zip_missing]
cat("\n=== Pooled across 11 origins ===\n")
print(pooled)

fwrite(wide, "data/zip_missing_changers.csv")
cat("\nWrote data/zip_missing_changers.csv\n")

## ============================================================
## Emit tables/tab_zip_missing_changers.tex
## ============================================================
## Previously typed by hand from the console blocks above, which let it drift:
## the published .tex was written 48 minutes before the CSV it was meant to
## reflect, and six of eleven English-changer rates ended up stale. The pooled
## row was correct, which is why the prose quoting it stayed right.
## Style per current/CLAUDE.md: one D{.}{.}{-1} cell per number, [H] float.

big <- function(n) formatC(n, format = "d", big.mark = "{,}")
row_tex <- function(o, nz, nn, ez, en, df)
    sprintf("%-8s & %9s & %8s & %5.2f & %5.2f & %6.2f \\\\",
            o, big(nz), big(nn), ez, en, df)

body <- vapply(seq_len(nrow(wide)), function(i) {
    r <- wide[i]
    row_tex(r$origin, r$N_zip, r$N_nozip,
            r$pct_engch_zip, r$pct_engch_nozip, r$diff_engch)
}, character(1))

pz <- pooled[zip_missing == FALSE]; pn <- pooled[zip_missing == TRUE]
pooled_row <- row_tex("Pooled", pz$N, pn$N, pz$pct_engch, pn$pct_engch,
                      round(pn$pct_engch - pz$pct_engch, 2))

tex <- c(
"\\begin{table}[H]",
"\\caption{\\label{tab:zip_missing_changers} English-changer rates among",
"  zip-present and zip-missing applicants, by origin (observed, not",
"  $1.5\\times$-adjusted).}",
"\\centering",
"\\small",
"\\begin{tabular}{l r r D{.}{.}{-1} D{.}{.}{-1} D{.}{.}{-1}}",
"\\toprule",
paste0("          & \\multicolumn{2}{c}{$N$} & \\multicolumn{2}{c}",
       "{English-changer (\\%)} &                \\\\"),
paste0("Origin    & \\multicolumn{1}{c}{zip}   & \\multicolumn{1}{c}{no zip}",
       "   & \\multicolumn{1}{c}{zip} & \\multicolumn{1}{c}{no zip} & ",
       "\\multicolumn{1}{c}{diff} \\\\"),
"\\midrule",
body,
"\\midrule",
pooled_row,
"\\bottomrule",
"\\end{tabular}",
"",
"\\par \\raggedright",
"\\footnotesize",
paste0("Father--son pairs are classified using the same BSI$+n$-gram procedure"),
"as the main analysis, with the classifier trained on the zip-present",
"data and applied unchanged to the zip-missing group.  Negative \\textit{diff}",
"means the zip-missing group has a lower observed English-changer rate",
"than the analytic sample.",
"\\end{table}")

writeLines(tex, "tables/tab_zip_missing_changers.tex")
cat("Wrote tables/tab_zip_missing_changers.tex\n")
