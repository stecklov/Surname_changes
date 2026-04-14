## 4_hidden_changes.R
## Methodological appendix: estimating hidden (pre-) changers
##
## Three methods to justify the 1.5x multiplier used in main text:
##   1. Age-at-immigration (1930 census): ~33% arrived before 17
##   2. ROSS ratio method: ratio of pre-changers to observed changers
##      for known English destination names
##   3. Maternal maiden name: among pre_hidden, how many have ethnic
##      mothers (validating they are real hidden changers)
##
## Input:  data/classified.csv (from 2_name_classification.R)
##         1930 census (~/Dropbox/last_name_changes/)
## Output: console tables for appendix text

sink("R/4_hidden_changes.logfile", split = TRUE)
on.exit(sink())

library(data.table)

dt <- fread("data/classified.csv")

euro_origins <- c("Italy", "Greece", "Germany", "Poland",
                  "Hungary", "Austria", "Russia")
cls <- dt[origin %in% euro_origins & !is.na(change_type)]

## ============================================================
## METHOD 1: Age at immigration (1930 census)
## ============================================================
cat("\n=== METHOD 1: Age at immigration ===\n")

census <- fread("~/Dropbox/last_name_changes/census_1930_namelast_and_covars_immig_gen12-2.csv")

## Foreign-born only (NATIVITY == 5 or BPL foreign)
gen1 <- census[NATIVITY == 5 & YRSUSA1 > 0]
gen1[, age_immig := AGE - YRSUSA1]

## Fraction arriving before age 17 (child immigrants)
cat(sprintf("N foreign-born in 1930 census: %d\n", nrow(gen1)))
cat(sprintf("Arrived before age 17: %.1f%%\n",
            100 * mean(gen1$age_immig < 17, na.rm = TRUE)))
cat(sprintf("Arrived before age 18: %.1f%%\n",
            100 * mean(gen1$age_immig < 18, na.rm = TRUE)))

## By origin
our_origins <- c("Italy", "Greece", "Germany", "Poland",
                 "Hungary", "Austria", "Russia")
gen1_ours <- gen1[origin %in% our_origins]

cat("\nBy origin:\n")
age_tab <- gen1_ours[, .(
    N = .N,
    pct_under17 = round(100 * mean(age_immig < 17, na.rm = TRUE), 1)
), by = origin][order(-pct_under17)]
print(age_tab)

cat("\nImplication: ~33% of immigrants arrived as children with parents.\n")
cat("These families could have changed together (hidden changes).\n")
cat("If ALL child immigrants' families changed, the true rate would\n")
cat("be inflated by 1/(1-0.33) = 1.5x.\n")

## ============================================================
## METHOD 2: ROSS ratio method
## ============================================================
cat("\n\n=== METHOD 2: ROSS ratio estimator ===\n")
cat("For known English destination names, compute:\n")
cat("  ratio = N(same name, no mismatch) / N(same name, mismatch=TRUE)\n")
cat("This gives pre-changers per observed changer.\n\n")

## Handpicked clearly English destination names by origin
## (from archive/berkeley/pre_changers.R)
names_list <- list(
    "Austria"  = c("BAKER", "CHESTER", "CURTIS", "DAVIS", "DODGE",
                   "FIELD", "FOX", "GORDON", "GOULD", "GRANT",
                   "HARRIS", "KAYNE", "KENT", "KINGSLEY", "LEEDS",
                   "MORGAN", "NORTON", "PARKER", "PERRY", "ROGERS",
                   "SCOTT", "SHERIDAN", "STEVENS", "STONE"),
    "Germany"  = c("BAKER", "BLACK", "BROOKS", "COLLINS", "COOK",
                   "CURTIS", "DALTON", "FIELD", "FORESTER", "FOX",
                   "GORDON", "GRANT", "GRAY", "GREEN", "HALL",
                   "HARRIS", "HARVEY", "HASTINGS", "HENDERSON", "HILL",
                   "HILTON", "HOWARD", "HUNTER", "JACKSON", "KAY",
                   "KENT", "LANE", "LAWRENCE", "LEE", "LEEDS", "LEWIS",
                   "LIPTON", "LORD", "LYNTON", "MARSHALL", "MASON",
                   "MORRIS", "NELSON", "PARKER", "PERRY", "PHILLIPS",
                   "REED", "REYNOLDS", "ROBINS", "SANDERS", "SCOTT",
                   "SHELDON", "SHELTON", "SMITH", "STANFORD",
                   "STEVENS", "STEWART", "STUART", "TAYLOR",
                   "THOMPSON", "TURNER", "WALTON", "WARTON", "WHITE",
                   "WILLIAMS", "WINSTON", "YOUNG"),
    "Greece"   = c("ALEX", "ALEXANDER", "ANDREWS", "ANTHONY", "DIAMOND",
                   "HARRIS", "JAMES", "MARTIN", "MICHAELS", "MITCHELL",
                   "NICHOLS", "PALMER", "PHILLIPS", "STEVENS", "THOMAS",
                   "ZACHARY"),
    "Hungary"  = c("BELL", "BENNETT", "BLACK", "BROWN", "COOPER", "DAVIS",
                   "FIELD", "FONTAINE", "FOSTER", "GORDON", "GREY",
                   "HALL", "HARRIS", "HUNTER", "KENT", "LAWRENCE",
                   "MARSHALL", "NELSON", "PARKER", "PETERS", "ROBERTS",
                   "ROGERS", "SAUNDERS", "SCOTT", "SHAW", "SMITH",
                   "STERLING", "STEVENS", "TAYLOR"),
    "Italy"    = c("ALLEN", "ANTHONY", "BENNETT", "CAMP", "CARR",
                   "GANNETT", "MARS", "NOLAN", "ROSS"),
    "Poland"   = c("ADAMS", "CARTER", "BROWN", "DAVIS", "FIELD", "GALE",
                   "GOULD", "GORDON", "PARKER", "SHELDON", "SMITH",
                   "STUART", "TAYLOR", "THOMAS"),
    "Russia"   = c("ADAMS", "ALLEN", "BAKER", "COLTON", "DAVIS", "LIPTON",
                   "PARKER", "STEVENS", "NELSON", "SCOTT", "TAYLOR")
)

cat("(a) Raw ratio (pooled across destination names):\n")
cat(sprintf("%-12s %8s %8s %8s\n", "Origin", "Obs_chg", "Pre_chg", "Ratio"))
cat(strrep("-", 42), "\n")

ratio_results <- list()
for (org in names(names_list)) {
    my_names <- names_list[[org]]
    n_obs <- nrow(cls[origin == org & lname %in% my_names & mismatch == TRUE])
    n_pre <- nrow(cls[origin == org & lname %in% my_names & mismatch == FALSE])
    ratio <- if (n_obs > 0) n_pre / n_obs else NA
    cat(sprintf("%-12s %8d %8d %8.3f\n", org, n_obs, n_pre, ratio))
    ratio_results[[org]] <- data.table(origin = org, n_obs = n_obs,
                                        n_pre = n_pre, ratio = ratio)
}
ratio_dt <- rbindlist(ratio_results)

cat(sprintf("\nMedian ratio: %.3f\n", median(ratio_dt$ratio, na.rm = TRUE)))
cat(sprintf("Mean ratio:   %.3f\n", mean(ratio_dt$ratio, na.rm = TRUE)))

## (b) Maternal-adjusted: exclude pre-changers with English mothers
cat("\n(b) Maternal-adjusted ratio (exclude pre-changers with English mother):\n")
cat("    Removes likely non-ethnic families (e.g., Americans born in Germany)\n")
cat(sprintf("%-12s %8s %8s %8s %8s\n",
            "Origin", "Obs_chg", "Pre_adj", "Ratio_adj", "Ratio_raw"))
cat(strrep("-", 55), "\n")

ratio_adj_results <- list()
for (org in names(names_list)) {
    my_names <- names_list[[org]]
    n_obs <- nrow(cls[origin == org & lname %in% my_names & mismatch == TRUE])
    n_pre_adj <- nrow(cls[origin == org & lname %in% my_names &
                          mismatch == FALSE & mother_english == 0])
    ratio_adj <- if (n_obs > 0) n_pre_adj / n_obs else NA
    ratio_raw <- ratio_dt[origin == org, ratio]
    cat(sprintf("%-12s %8d %8d %8.3f %8.3f\n",
                org, n_obs, n_pre_adj, ratio_adj, ratio_raw))
    ratio_adj_results[[org]] <- data.table(origin = org, n_obs = n_obs,
                                            n_pre_adj = n_pre_adj,
                                            ratio_adj = ratio_adj)
}
ratio_adj_dt <- rbindlist(ratio_adj_results)

cat(sprintf("\nAdjusted median ratio: %.3f (raw: %.3f)\n",
            median(ratio_adj_dt$ratio_adj, na.rm = TRUE),
            median(ratio_dt$ratio, na.rm = TRUE)))
cat(sprintf("Adjusted mean ratio:   %.3f (raw: %.3f)\n",
            mean(ratio_adj_dt$ratio_adj, na.rm = TRUE),
            mean(ratio_dt$ratio, na.rm = TRUE)))

## ============================================================
## METHOD 3: Maternal maiden name validation
## ============================================================
cat("\n\n=== METHOD 3: Maternal maiden name ===\n")
cat("Among pre_hidden cases, what fraction have ethnic mothers?\n")
cat("Ethnic mother + English son name = genuine hidden changer.\n")
cat("English mother + English son name = possibly non-ethnic family.\n\n")

mother_tab <- cls[change_type %in% c("no_change", "pre_hidden"),
                  .(N = .N,
                    pct_mother_english = round(100 * mean(mother_english), 1)),
                  by = .(origin, change_type)]

mother_wide <- dcast(mother_tab, origin ~ change_type,
                     value.var = c("N", "pct_mother_english"))

setnames(mother_wide, c("origin",
                        "N_no_change", "N_pre_hidden",
                        "eng_pct_no_change", "eng_pct_pre_hidden"))

mother_wide <- mother_wide[order(-eng_pct_pre_hidden)]

cat(sprintf("%-12s %7s %6s   %15s %15s\n",
            "Origin", "N_nochg", "N_pre", "Eng_mum%_nochg", "Eng_mum%_pre"))
cat(strrep("-", 62), "\n")
for (i in seq_len(nrow(mother_wide))) {
    cat(sprintf("%-12s %7d %6d   %14.1f%% %14.1f%%\n",
                mother_wide[i, origin],
                mother_wide[i, N_no_change],
                mother_wide[i, N_pre_hidden],
                mother_wide[i, eng_pct_no_change],
                mother_wide[i, eng_pct_pre_hidden]))
}

cat("\nIf pre_hidden cases with English mothers are actually non-ethnic,\n")
cat("the true pre-hidden count is reduced. The excess of English mothers\n")
cat("in pre_hidden vs. no_change is substantial (e.g., Austria 15%->42%,\n")
cat("Italy 3%->36%), suggesting many pre_hidden are non-ethnic families.\n")
cat("See adjusted bounds table below for corrected estimates.\n")

## ============================================================
## Adjusted bounds using maternal name
## ============================================================
cat("\n=== Adjusted pre-changer bounds ===\n")

main <- cls[, .(
    N = .N,
    no_change  = round(100 * mean(change_type == "no_change"), 1),
    eth_retain = round(100 * mean(change_type == "ethnicity_retaining"), 1),
    eng_chg    = round(100 * mean(change_type == "ethnicity_hiding"), 1),
    pre_chg    = round(100 * mean(change_type == "pre_hidden"), 1)
), by = origin]

mother_rates <- cls[change_type %in% c("no_change", "pre_hidden"),
                    .(base_eng = 100 * mean(mother_english[change_type == "no_change"]),
                      pre_eng  = 100 * mean(mother_english[change_type == "pre_hidden"])),
                    by = origin]

main <- merge(main, mother_rates, by = "origin")

## Lower bound: all English mothers in pre-hidden are non-ethnic
main[, pre_low := round(pre_chg * (1 - pre_eng / 100), 1)]
## Upper bound: only excess above baseline are non-ethnic
main[, excess := pmax(0, (pre_eng - base_eng) / (100 - base_eng))]
main[, pre_high := round(pre_chg * (1 - excess), 1)]

## Total English changers with bounds
main[, total_raw  := eng_chg + pre_chg]
main[, total_conservative := eng_chg + pre_low]
main[, total_generous     := eng_chg + pre_high]
main[, total_1_5x := round(eng_chg * 1.5, 1)]

main <- main[order(-total_1_5x)]

cat("\nTotal English-changer rate under different assumptions:\n")
cat("  Eng_chg     = observed English changers (father!=son, son English-classified)\n")
cat("  Pre_raw     = raw pre-hidden (father==son, both English-classified)\n")
cat("  Total_raw   = Eng_chg + Pre_raw (no maternal adjustment)\n")
cat("  Conservative= Eng_chg + Pre adjusted assuming ALL English mothers are non-ethnic\n")
cat("  Generous    = Eng_chg + Pre adjusted assuming only EXCESS above baseline are non-ethnic\n")
cat("  1.5x        = simple Eng_chg * 1.5 multiplier used in main text\n\n")

cat(sprintf("%-12s %8s %8s %10s   %13s %10s %8s\n",
            "Origin", "Eng_chg", "Pre_raw", "Total_raw",
            "Conservative", "Generous", "1.5x"))
cat(strrep("-", 80), "\n")
for (i in seq_len(nrow(main))) {
    cat(sprintf("%-12s %7.1f%% %7.1f%% %9.1f%%   %12.1f%% %9.1f%% %7.1f%%\n",
                main[i, origin],
                main[i, eng_chg],
                main[i, pre_chg],
                main[i, total_raw],
                main[i, total_conservative],
                main[i, total_generous],
                main[i, total_1_5x]))
}
