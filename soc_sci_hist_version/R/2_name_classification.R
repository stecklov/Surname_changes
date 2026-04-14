## 2_name_classification.R
## Classify name changes: BNI + n-gram hybrid, DJN flag, mother classification
##
## Input:  data/bunmd_foreign.csv (from 1_data_prep.R)
##         data/all_texts.csv (England 1851 census surnames)
##         data/clean_language_profiles_to_source.Rdata (n-gram profiles)
##
## Output: data/classified.csv
##
## Categories:
##   no_change          — father == son, ethnic-classified
##   ethnicity_retaining — father != son, son still ethnic
##   ethnicity_hiding    — father != son, son English-classified
##   pre_hidden          — father == son, but English-classified (hidden change)

library(data.table)
library(textcat)

dt <- fread("data/bunmd_foreign.csv")

## ============================================================
## Clean names
## ============================================================

clean_last_names <- function(w) {
    w[w == "" | w == "UNK" | w == "UNKNOWN"] <- NA
    w <- gsub(" (JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("(JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("[-'/*%]", "", w)
    w <- gsub(" ", "", w)
    w[!is.na(w) & nchar(w) < 2] <- NA
    w
}

dt[, father_lname := clean_last_names(father_lname)]
dt[, lname := clean_last_names(lname)]
dt[, mother_lname := clean_last_names(mother_lname)]

## drop rows with missing names
dt <- dt[!is.na(lname) & !is.na(father_lname)]

## mismatch flag
dt[, mismatch := father_lname != lname]

cat("\n=== Mismatch rates by origin ===\n")
print(dt[, .(N = .N, pct_changed = round(100 * mean(mismatch), 1)),
         by = origin][order(pct_changed)])

## ============================================================
## Build n-gram profiles
## ============================================================

## Only classify Euro + Asia origins (Ireland gets prefix analysis only)
classify_origins <- dt[origin != "Ireland", unique(origin)]
cat("\n=== Building n-gram profiles for", length(classify_origins), "origins ===\n")

## England 1851 reference corpus (BNI — British Name Index)
all_texts_eng <- fread("data/all_texts.csv")
eng_names <- all_texts_eng[origin == "england_1851"]$lname
eng_names <- eng_names[!is.na(eng_names) & nchar(eng_names) > 1]

## Build all profiles together
profile_texts <- list()
profile_texts[["england_1851"]] <- paste(eng_names, collapse = " ")

for (org in classify_origins) {
    father_names <- dt[origin == org]$father_lname
    father_names <- father_names[!is.na(father_names) & nchar(father_names) > 1]
    if (length(father_names) > 10000) father_names <- sample(father_names, 10000)
    profile_texts[[org]] <- paste(father_names, collapse = " ")
}
full_db <- textcat_profile_db(unlist(profile_texts))

## ============================================================
## BNI (ENI) + n-gram classification for son's name
## ============================================================
cat("\n=== Computing BNI + n-gram ===\n")

eng_names_dt <- all_texts_eng[origin == "england_1851"]

dt[, eni := NA_real_]
dt[, eni_origin_hat := NA_character_]
dt[, origin_hat := NA_character_]

for (org in classify_origins) {
    cat("  ", org, "\n")

    ## BNI: frequency-based
    org_father_names <- dt[origin == org, .(lname = father_lname)]
    org_father_names <- org_father_names[!is.na(lname)]
    org_father_names[, origin := org]

    eni_pool <- rbind(eng_names_dt, org_father_names)
    eni_pool[, english := origin == "england_1851"]
    tt <- eni_pool[, table(lname, english)]
    N_eni <- rowSums(tt)
    ptt <- prop.table(tt, 2)
    eni_vec <- ptt[, "TRUE"] / (ptt[, "TRUE"] + ptt[, "FALSE"])
    eni_vec <- eni_vec[N_eni >= 5]  # min cell size = 5

    dt[origin == org, eni := eni_vec[lname]]
    dt[origin == org, eni_origin_hat := ifelse(eni > 0.5, "england_1851", org)]

    ## n-gram classification (binary: english vs this origin)
    this_db <- full_db[c("england_1851", org)]
    dt[origin == org, origin_hat := textcat(lname, p = this_db)]
}

## Hybrid: BNI where available, n-gram fallback
dt[origin %in% classify_origins,
   origin_tilde := ifelse(!is.na(eni), eni_origin_hat, origin_hat)]
dt[origin %in% classify_origins & (is.na(origin_tilde) | origin_tilde == ""),
   origin_tilde := origin]

## ============================================================
## Classify mother's maiden name (same hybrid)
## ============================================================
cat("\n=== Classifying mother's maiden name ===\n")

dt[, mother_eni := NA_real_]
dt[, mother_eni_origin_hat := NA_character_]
dt[, mother_origin_hat := NA_character_]

for (org in classify_origins) {
    cat("  ", org, "\n")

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
    this_db <- full_db[c("england_1851", org)]
    dt[origin == org, mother_origin_hat := textcat(mother_lname, p = this_db)]
}

dt[origin %in% classify_origins,
   mother_origin_tilde := ifelse(!is.na(mother_eni),
                                 mother_eni_origin_hat, mother_origin_hat)]
dt[origin %in% classify_origins &
   (is.na(mother_origin_tilde) | mother_origin_tilde == ""),
   mother_origin_tilde := origin]
dt[, mother_english := as.integer(mother_origin_tilde == "england_1851")]

## ============================================================
## Assign change type (4 categories)
## ============================================================
cat("\n=== Assigning change types ===\n")

dt[, change_type := NA_character_]

for (org in classify_origins) {
    ## names used as hiding destinations
    dest_names <- dt[origin == org & mismatch == TRUE &
                     origin_tilde == "england_1851"]$lname

    dt[origin == org & mismatch == FALSE & origin_tilde == org,
       change_type := "no_change"]
    dt[origin == org & mismatch == TRUE & origin_tilde == org,
       change_type := "ethnicity_retaining"]
    dt[origin == org & mismatch == TRUE & origin_tilde == "england_1851",
       change_type := "ethnicity_hiding"]

    ## pre-hidden: unchanged but English-looking
    pre_rows <- which(dt$origin == org & dt$mismatch == FALSE &
                      dt$origin_tilde == "england_1851")
    if (length(pre_rows) > 0) {
        is_pre <- dt[pre_rows]$lname %in% dest_names |
                  (dt[pre_rows]$eni_origin_hat == "england_1851" &
                   !is.na(dt[pre_rows]$eni_origin_hat))
        dt[pre_rows[is_pre],  change_type := "pre_hidden"]
        dt[pre_rows[!is_pre], change_type := "no_change"]
    }
}

## Ireland: just mismatch, no classification
dt[origin == "Ireland" & mismatch == FALSE, change_type := "no_change"]
dt[origin == "Ireland" & mismatch == TRUE,  change_type := "unclassified_change"]

## ============================================================
## DJN (Distinctive Jewish Names) flag
## ============================================================
## Sheskin (1998) / Chiswick (2009), 36 names

djn_names <- c("BERMAN", "CAPLAN", "COHEN", "EPSTEIN", "FELDMAN",
               "FREEDMAN", "FRIEDMAN", "GOLDBERG", "GOLDMAN", "GOLDSTEIN",
               "GOODMAN", "GREENBERG", "GROSS", "GROSSMAN", "JACOBS",
               "JAFFE", "KAHN", "KAPLAN", "KATZ", "KOHN",
               "LEVIN", "LEVINE", "LEVINSON", "LEVY", "LIEBERMAN",
               "ROSEN", "ROSENBERG", "ROSENTHAL", "RUBIN", "SCHWARTZ",
               "SHAPIRO", "SIEGEL", "SILVERMAN", "STERN", "WEINSTEIN",
               "WEISS")

dt[, djn := as.integer(father_lname %in% djn_names)]

cat("\n=== DJN summary ===\n")
cat(sprintf("DJN fathers: %d / %d (%.1f%%)\n",
            sum(dt$djn, na.rm = TRUE), nrow(dt),
            100 * mean(dt$djn, na.rm = TRUE)))
print(dt[, .(N = .N, n_djn = sum(djn), pct_djn = round(100 * mean(djn), 1)),
         by = origin][order(-pct_djn)])

## ============================================================
## Summary table
## ============================================================

cat("\n=== Results (4-category classification) ===\n")
tab <- dt[origin %in% classify_origins,
          .(N = .N,
            pct_unchanged = round(100 * mean(change_type == "no_change"), 1),
            pct_prehidden = round(100 * mean(change_type == "pre_hidden"), 1),
            pct_retaining = round(100 * mean(change_type == "ethnicity_retaining"), 1),
            pct_hiding    = round(100 * mean(change_type == "ethnicity_hiding"), 1),
            pct_hiding_total = round(100 * mean(change_type %in%
                               c("ethnicity_hiding", "pre_hidden")), 1)),
          by = origin][order(-pct_hiding_total)]

cat(sprintf("\n%-12s %7s %10s %8s %10s %8s %8s\n",
            "Origin", "N", "Unchanged", "Pre-hid", "Retaining", "Hiding", "Total"))
cat(strrep("-", 70), "\n")
for (i in seq_len(nrow(tab))) {
    cat(sprintf("%-12s %7d %9.1f%% %7.1f%% %9.1f%% %7.1f%% %7.1f%%\n",
                tab[i, origin], tab[i, N],
                tab[i, pct_unchanged], tab[i, pct_prehidden],
                tab[i, pct_retaining], tab[i, pct_hiding],
                tab[i, pct_hiding_total]))
}

## Ireland summary
cat(sprintf("\n%-12s %7d %9.1f%%     --  %9s %7s %7s  (prefix analysis only)\n",
            "Ireland", nrow(dt[origin == "Ireland"]),
            round(100 * mean(dt[origin == "Ireland"]$mismatch == FALSE), 1),
            "--", "--", "--"))

## ============================================================
## Irish prefix analysis (O', Mc, Mac)
## ============================================================
cat("\n=== Irish prefix analysis ===\n")

ire <- dt[origin == "Ireland"]
changers <- ire[mismatch == TRUE]

changers[, o_drop := grepl("^O", father_lname) &
         sub("^O", "", father_lname) == lname]
changers[, o_add := grepl("^O", lname) &
         sub("^O", "", lname) == father_lname]
changers[, mc_drop := grepl("^MC", father_lname) &
         sub("^MC", "", father_lname) == lname]
changers[, mc_add := grepl("^MC", lname) &
         sub("^MC", "", lname) == father_lname]
changers[, mac_drop := grepl("^MAC", father_lname) &
         sub("^MAC", "", father_lname) == lname]
changers[, mac_add := grepl("^MAC", lname) &
         sub("^MAC", "", lname) == father_lname]
changers[, prefix_any := o_drop | o_add | mc_drop | mc_add | mac_drop | mac_add]

N_ire <- nrow(ire)
N_mismatch <- nrow(changers)

cat(sprintf("  Total: %d, Mismatches: %d (%.1f%%)\n",
            N_ire, N_mismatch, 100 * N_mismatch / N_ire))
cat(sprintf("  Prefix changes: %d (%.1f%% of total)\n",
            sum(changers$prefix_any), 100 * sum(changers$prefix_any) / N_ire))

## ============================================================
## Save
## ============================================================

fwrite(dt, "data/classified.csv")
cat("\nWrote data/classified.csv:", nrow(dt), "rows\n")
