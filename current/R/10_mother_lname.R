## 10_mother_lname.R
##
## Validation check on pre-changer detection, using a third name the family
## did not choose: the mother's maiden name.
##
## Input:   data/many_countries_classified.csv, data/all_texts.csv
## Output:  console figures for the bounds discussion in SI Section S3
##
## If mother's maiden name is ethnic, the family is genuinely ethnic
## (real pre-changer or real no-change). If mother's maiden name is
## English, the family may be non-ethnic (e.g., Irish family in Iran).

library(data.table)
library(textcat)

dt <- fread("data/many_countries_classified.csv")
dt <- dt[origin != "Ireland" &
         change_type %in% c("no_change", "pre_hidden")]
dt <- dt[!is.na(mother_lname) & nchar(mother_lname) > 2]

## ============================================================
## Build n-gram profiles (same as 02_process_many_names.R)
## ============================================================

all_texts_eng <- fread("data/all_texts.csv")
eng_names <- all_texts_eng[origin == "england_1851"]$lname
eng_names <- gsub("\\?+", "", eng_names)   # strip IPUMS transcriber ?
eng_names <- eng_names[!is.na(eng_names) & nchar(eng_names) > 2]

classify_origins <- dt[, unique(origin)]

profile_texts <- list()
profile_texts[["england_1851"]] <- paste(eng_names, collapse = " ")

for (org in classify_origins) {
    father_names <- dt[origin == org]$father_lname
    father_names <- father_names[!is.na(father_names) & nchar(father_names) > 2]
    if (length(father_names) > 10000) father_names <- sample(father_names, 10000)
    profile_texts[[org]] <- paste(father_names, collapse = " ")
}
full_db <- textcat_profile_db(unlist(profile_texts))

## ============================================================
## ENI + n-gram on mother's maiden name (same hybrid as pipeline)
## ============================================================

eng_names_dt <- all_texts_eng[origin == "england_1851"]

dt[, mother_eni := NA_real_]
dt[, mother_origin_hat := NA_character_]
dt[, mother_eni_origin_hat := NA_character_]

for (org in classify_origins) {
    cat(" ", org, "\n")

    ## ENI: frequency-based
    org_father_names <- dt[origin == org, .(lname = father_lname)]
    org_father_names <- org_father_names[!is.na(lname)]
    org_father_names[, origin := org]

    eni_pool <- rbind(eng_names_dt, org_father_names)
    eni_pool[, english := origin == "england_1851"]
    tt <- eni_pool[, table(lname, english)]
    N_eni <- rowSums(tt)
    ptt <- prop.table(tt, 2)
    eni_vec <- ptt[, "TRUE"] / (ptt[, "TRUE"] + ptt[, "FALSE"])
    eni_vec <- eni_vec[N_eni >= 5]

    dt[origin == org, mother_eni := eni_vec[mother_lname]]
    dt[origin == org, mother_eni_origin_hat := ifelse(mother_eni > 0.5,
                                                      "england_1851", org)]

    ## n-gram
    this_db <- full_db[c("england_1851", org)]
    dt[origin == org, mother_origin_hat := textcat(mother_lname, p = this_db)]
}

## Hybrid: ENI where available, n-gram fallback
dt[, mother_class := ifelse(!is.na(mother_eni), mother_eni_origin_hat, mother_origin_hat)]
dt[is.na(mother_class) | mother_class == "", mother_class := origin]

## Simplify to ethnic / english
dt[, mother_english := mother_class == "england_1851"]

## ============================================================
## Summary table: by origin x change_type
## ============================================================

cat("\n=== Mother's maiden name classification ===\n")
cat("=== (pct with English-classified mother's name) ===\n\n")

tab <- dt[, .(
    N = .N,
    pct_mother_english = round(100 * mean(mother_english), 1)
), by = .(origin, change_type)]

tab_wide <- dcast(tab, origin ~ change_type, value.var = c("N", "pct_mother_english"))

setnames(tab_wide, c("origin",
                      "N_no_change", "N_pre_hidden",
                      "pct_mother_english_no_change", "pct_mother_english_pre_hidden"))

tab_wide <- tab_wide[order(-pct_mother_english_pre_hidden)]

cat(sprintf("%-14s %7s %6s   %10s %10s\n",
            "Origin", "N_nochg", "N_pre", "Mum_eng_%_nochg", "Mum_eng_%_pre"))
cat(strrep("-", 65), "\n")
for (i in seq_len(nrow(tab_wide))) {
    cat(sprintf("%-14s %7d %6d   %10.1f%% %10.1f%%\n",
                tab_wide[i, origin],
                tab_wide[i, N_no_change],
                tab_wide[i, N_pre_hidden],
                tab_wide[i, pct_mother_english_no_change],
                tab_wide[i, pct_mother_english_pre_hidden]))
}

## ============================================================
## Supplementary table: all 4 categories + adjusted pre-changer bounds
## ============================================================

## Need full data for all categories
dt_full <- fread("data/many_countries_classified.csv")
dt_full <- dt_full[origin != "Ireland" & change_type != "unclassified_change"]

main <- dt_full[, .(
    N = .N,
    no_change  = round(100 * mean(change_type == "no_change"), 1),
    eth_retain = round(100 * mean(change_type == "ethnicity_retaining"), 1),
    eng_chg    = round(100 * mean(change_type == "ethnicity_hiding"), 1),
    pre_chg    = round(100 * mean(change_type == "pre_hidden"), 1)
), by = origin]

## Compute bounds from maternal name rates
mother_tab <- dt[, .(
    base_eng = 100 * mean(mother_english[change_type == "no_change"]),
    pre_eng  = 100 * mean(mother_english[change_type == "pre_hidden"])
), by = origin]

main <- merge(main, mother_tab, by = "origin")

## Lower bound: all English mothers in pre-hidden are non-ethnic
main[, pre_low := round(pre_chg * (1 - pre_eng / 100), 1)]
## Upper bound: only excess above baseline are non-ethnic
main[, excess := pmax(0, (pre_eng - base_eng) / (100 - base_eng))]
main[, pre_high := round(pre_chg * (1 - excess), 1)]

main <- main[order(-(eng_chg + pre_chg))]

cat("\n\n============================================================\n")
cat("Supplementary Table: Adjusted pre-changer bounds\n")
cat("using mother's maiden name to identify non-ethnic births\n")
cat("============================================================\n\n")

cat(sprintf("%-14s %9s %9s %9s %9s   %9s %9s\n",
            "Origin", "No_chg%", "Eth_ret%", "Eng_chg%", "Pre_chg%",
            "Pre_low%", "Pre_high%"))
cat(strrep("-", 80), "\n")
for (i in seq_len(nrow(main))) {
    cat(sprintf("%-14s %8.1f%% %8.1f%% %8.1f%% %8.1f%%   %8.1f%% %8.1f%%\n",
                main[i, origin],
                main[i, no_change],
                main[i, eth_retain],
                main[i, eng_chg],
                main[i, pre_chg],
                main[i, pre_low],
                main[i, pre_high]))
}
cat("\nPre_low%  = pre_chg adjusted assuming all English mothers are non-ethnic births\n")
cat("Pre_high% = pre_chg adjusted assuming only excess above baseline are non-ethnic\n")
