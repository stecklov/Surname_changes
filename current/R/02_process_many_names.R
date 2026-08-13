## 02_process_many_names.R
##
## Step 2 of the pipeline, and the heart of the analysis. Decides, for each
## father-son surname pair, whether the son's surname reads as English.
##
## Two classifiers are combined. The ENI is frequency-based: pooling the
## England-1851 corpus with the origin's own father surnames, it asks what
## share of bearers of a given surname are English. It is accurate but only
## defined for surnames seen at least five times. The n-gram classifier
## (textcat) scores a surname's character patterns against origin profiles and
## covers everything else. The hybrid uses the ENI where available and falls
## back to the n-gram, defaulting to "ethnic" when neither decides, which
## makes the English-changer rate conservative.
##
## Before profiles are built, surnames appearing in the England-1851 corpus
## are dropped from each origin profile, so that a German SMITH is not treated
## as evidence that SMITH looks German. Table S4 reports how much this removes.
##
## Input:   data/bunmd_foreign.csv, data/english_reference.csv
## Output:  data/many_countries_classified.csv -- adds eni, origin_hat,
##          origin_tilde and a four-way change_type per applicant
##          data/ngram_profile_db.rds, data/eni_vectors.rds -- the fitted
##          classifier, reused by 15c and the census scripts
##          tables/tab_overlap.tex (SI Table S4)
## Runtime: the slowest step, a few minutes.

library(data.table)
library(textcat)

## The n-gram profiles cap each origin's training set at 10,000 father-names
## by random subsample, so the seed is what makes the classification, and
## every count derived from it, exactly reproducible.
set.seed(20240617)

## Reference population for the "English" class. The default is the 1851
## England census used throughout the paper; NAME_REF=1880 substitutes a
## US-native-born 1880 reference as a robustness check. Outputs from the
## alternative run take a "_1880ref" suffix so the two never overwrite.
NAME_REF <- Sys.getenv("NAME_REF", "1851")
if (NAME_REF == "1880") {
    ref_file   <- "data/english_reference_1880.csv"
    out_suffix <- "_1880ref"
} else {
    ref_file   <- "data/english_reference.csv"
    out_suffix <- ""
}
cat(sprintf("=== Reference: %s  (file: %s) ===\n", NAME_REF, ref_file))

## bunmd data (immigrants only) preprocessed
dt <- fread("data/bunmd_foreign.csv")


## -- clean the names

clean_last_names <- function(w)
{
    w[w == "" | w == "UNK" | w == "UNKNOWN"] <- NA
    w <- gsub(" (JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("(JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("[-'/*%]", "", w)  # dash, apostrophe, slash, asterisk, percent
    w <- gsub("\\?+", "", w)     # ? marks (IPUMS transcriber uncertainty)
    w <- gsub(" ", "", w)        # remove spaces
    w[!is.na(w) & nchar(w) < 3] <- NA
    w
}

dt[, father_lname := clean_last_names(father_lname)]
dt[, lname := clean_last_names(lname)]
dt[, mother_lname := clean_last_names(mother_lname)]

## drop rows with missing names
dt <- dt[!is.na(lname) & !is.na(father_lname)]


## -- mismatch

dt[, mismatch := father_lname != lname]

cat("\n=== Mismatch rates by origin ===\n")
tt = dt[, .(N = .N,
            pct_changed = round(100 * mean(mismatch), 1)),
        by = origin][order(pct_changed)]
print(tt)
## === Mismatch rates by origin ===
##      origin     N pct_changed
##      <char> <int>       <num>
##  1: Ireland 12975         3.8
##  2:   Italy 53963         7.4
##  3:   Japan  1808         9.4
##  4: Germany 37622        11.4
##  5:  Poland 34776        16.8
##  6: Austria  5391        16.9
##  7: Hungary 10916        17.7
##  8:  Russia 17366        19.2
##  9:    Iran  1380        20.1
## 10:  Greece 16058        21.6
## 11:   Egypt  2057        21.9
## 12:   China 13230        34.3

## ============================================================
## -- ENI + n-gram classification (all origins except Ireland)
## ============================================================

classify_origins <- dt[origin != "Ireland", unique(origin)]
cat("\n=== Building n-gram profiles for", length(classify_origins), "origins ===\n")

## English/native reference corpus (1851 English, or 1880 US-born if NAME_REF=1880)
eng_ref <- fread(ref_file)
eng_names <- clean_last_names(eng_ref[origin == "england_1851"]$lname)
eng_names <- eng_names[!is.na(eng_names) & nchar(eng_names) > 2]

## build ALL profiles together so textcat options match
profile_texts <- list()
profile_texts[["england_1851"]] <- paste(eng_names, collapse = " ")

for (org in classify_origins) {
    father_names <- dt[origin == org]$father_lname
    father_names <- father_names[!is.na(father_names) & nchar(father_names) > 2]
    if (length(father_names) > 10000) father_names <- sample(father_names, 10000)
    profile_texts[[org]] <- paste(father_names, collapse = " ")
}

## Remove surnames appearing in the 1851 England reference corpus from each
## non-English origin profile, so that shared names like SMITH do not make an
## origin profile look English.
eng_token_set <- unique(eng_names)
cat("\n=== Dropping England-1851 overlap from origin profiles ===\n")
overlap <- list()
for (org in classify_origins) {
    toks  <- strsplit(profile_texts[[org]], " ", fixed = TRUE)[[1]]
    n0    <- length(toks)
    toks  <- toks[!(toks %in% eng_token_set)]
    n1    <- length(toks)
    profile_texts[[org]] <- paste(toks, collapse = " ")
    pct   <- 100 * (n0 - n1) / max(n0, 1)
    overlap[[org]] <- data.table(origin = org, dropped = n0 - n1,
                                 total = n0, pct = pct)
    cat(sprintf("  %-14s  dropped %6d / %6d  (%4.1f%%)\n",
                org, n0 - n1, n0, pct))
}

## Write SI Table S4: how much of each origin profile the overlap cleaning
## removes. Netherlands is computed above but excluded from the table, as it
## is not one of the 11 analysis origins. Only the 1851 reference run emits
## the table, so a NAME_REF=1880 run cannot overwrite it.
if (out_suffix == "") {
    ov <- rbindlist(overlap)[origin != "Netherlands"][order(pct)]
    tex <- c(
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
    "\\end{table}")
    writeLines(tex, "tables/tab_overlap.tex")
    cat("Wrote tables/tab_overlap.tex\n")
}

full_db <- textcat_profile_db(unlist(profile_texts))

## Save profiles for reuse by census classification (12b)
saveRDS(full_db, sprintf("data/ngram_profile_db%s.rds", out_suffix))
cat(sprintf("Saved n-gram profile DB: data/ngram_profile_db%s.rds\n", out_suffix))

## ============================================================
## -- ENI + n-gram for each origin
## ============================================================
cat("\n=== Computing ENI + n-gram ===\n")

## england_1851 name list for ENI pooling
eng_names_dt <- eng_ref[origin == "england_1851"]

dt[, eni := NA_real_]
dt[, eni_origin_hat := NA_character_]
dt[, origin_hat := NA_character_]

eni_vectors <- list()  ## collect for reuse by census scripts

for (org in classify_origins) {
    cat(" ", org, "\n")

    ## ENI: frequency-based. NOTE: overlap cleaning is NOT applied here,
    ## unlike the n-gram profiles above. The ENI's whole purpose is to
    ## compute p_eng / (p_eng + p_origin) for each surname; dropping
    ## overlap names would force the ratio to be 0 or 1 and degrade the
    ## classifier to a binary "is the name in the 1851 list" indicator.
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

    eni_vectors[[org]] <- eni_vec
    dt[origin == org, eni := eni_vec[lname]]

    ## ENI classification (threshold 0.5)
    dt[origin == org, eni_origin_hat := ifelse(eni > 0.5, "england_1851", org)]

    ## n-gram classification (binary: english vs this origin)
    this_db <- full_db[c("england_1851", org)]
    dt[origin == org, origin_hat := textcat(lname, p = this_db)]
}

## Save ENI vectors for reuse by census classification (12b)
saveRDS(eni_vectors, sprintf("data/eni_vectors%s.rds", out_suffix))
cat(sprintf("Saved ENI vectors: data/eni_vectors%s.rds\n", out_suffix))

## ============================================================
## -- Hybrid classification
## ============================================================
cat("\n=== Hybrid classification ===\n")

## ENI where available, n-gram fallback
dt[origin %in% classify_origins,
   origin_tilde := ifelse(!is.na(eni), eni_origin_hat, origin_hat)]

## ties / empty → assume ethnic (conservative)
dt[origin %in% classify_origins & (is.na(origin_tilde) | origin_tilde == ""),
   origin_tilde := origin]

## ============================================================
## -- Classify mother's maiden name (same hybrid: ENI + n-gram)
## ============================================================
cat("\n=== Classifying mother's maiden name ===\n")

dt[, mother_eni := NA_real_]
dt[, mother_eni_origin_hat := NA_character_]
dt[, mother_origin_hat := NA_character_]

for (org in classify_origins) {
    cat("  ", org, "\n")

    ## ENI: reuse same frequency pools as for son's name (no overlap
    ## cleaning — see note in the son's ENI loop above).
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
dt[origin %in% classify_origins,
   mother_origin_tilde := ifelse(!is.na(mother_eni),
                                 mother_eni_origin_hat, mother_origin_hat)]
dt[origin %in% classify_origins &
   (is.na(mother_origin_tilde) | mother_origin_tilde == ""),
   mother_origin_tilde := origin]

## Binary flag
dt[, mother_english := as.integer(mother_origin_tilde == "england_1851")]

## ============================================================
## -- Assign change type (4 categories)
## ============================================================
cat("\n=== Assigning change types ===\n")

dt[, change_type := NA_character_]

for (org in classify_origins) {
    ## names used as hiding destinations (changers who went English)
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
## -- Race filter for Asian origins
## ============================================================
## White (race_first==1) and Black (race_first==2) in Asian origins
## are colonial Europeans / US military, not ethnic locals.
## Already dropped Blacks from all origins and Whites from Japan/China
## in 01_bunmd_data_prep.R, so this may be redundant — but flag for safety.

## ============================================================
## -- Summary table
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

## Ireland summary (mismatch only)
cat(sprintf("\n%-12s %7d %9.1f%%     --  %9s %7s %7s  (prefix analysis separate)\n",
            "Ireland", nrow(dt[origin == "Ireland"]),
            round(100 * mean(dt[origin == "Ireland"]$mismatch == FALSE), 1),
            "--", "--", "--"))

## save
fwrite(dt, sprintf("data/many_countries_classified%s.csv", out_suffix))
cat(sprintf("\nWrote data/many_countries_classified%s.csv: %d rows\n", out_suffix, nrow(dt)))


## === Results (4-category classification) ===

## Origin             N  Unchanged  Pre-hid  Retaining   Hiding    Total
## ---------------------------------------------------------------------- 
## Austria         5391      80.1%     2.9%      10.0%     6.9%     9.8%
## Russia         17366      78.0%     2.8%      14.3%     4.9%     7.7%
## Germany        37622      84.8%     3.8%       7.7%     3.7%     7.5%
## Poland         34776      81.2%     2.0%      11.4%     5.4%     7.4%
## Iran            1380      77.8%     2.1%      15.9%     4.1%     6.2%
## Hungary        10916      80.9%     1.3%      13.2%     4.5%     5.9%
## Egypt           2057      76.9%     1.2%      18.0%     3.9%     5.2%
## Greece         16058      77.0%     1.4%      18.2%     3.4%     4.8%
## Japan           1808      88.9%     1.7%       8.4%     1.1%     2.8%
## China          13230      65.3%     0.3%      33.6%     0.7%     1.0%
## Italy          53963      92.2%     0.3%       6.9%     0.6%     0.9%

## Ireland        12975      96.2%     --         --      --      --  (prefix analysis separate)


## ============================================================
## -- Irish prefix analysis (O', Mc, Mac)
## ============================================================
cat("\n=== Irish prefix analysis ===\n")

ire <- dt[origin == "Ireland"]
changers <- ire[mismatch == TRUE]

cat("Ireland total:", nrow(ire), "\n")
cat("Mismatches:", nrow(changers), "(", round(100 * mean(ire$mismatch), 1), "%)\n\n")

## O-prefix: father has O + X, son has X (or vice versa)
changers[, o_drop := grepl("^O", father_lname) &
         sub("^O", "", father_lname) == lname]
changers[, o_add := grepl("^O", lname) &
         sub("^O", "", lname) == father_lname]

## MC-prefix
changers[, mc_drop := grepl("^MC", father_lname) &
         sub("^MC", "", father_lname) == lname]
changers[, mc_add := grepl("^MC", lname) &
         sub("^MC", "", lname) == father_lname]

## MAC-prefix
changers[, mac_drop := grepl("^MAC", father_lname) &
         sub("^MAC", "", father_lname) == lname]
changers[, mac_add := grepl("^MAC", lname) &
         sub("^MAC", "", lname) == father_lname]

changers[, prefix_drop := o_drop | mc_drop | mac_drop]
changers[, prefix_add  := o_add  | mc_add  | mac_add]
changers[, prefix_any  := prefix_drop | prefix_add]

N_ire <- nrow(ire)
N_mismatch <- nrow(changers)

cat(sprintf("\n%-40s %6d\n", "Total Irish immigrants", N_ire))
cat(sprintf("%-40s %6d  (%4.1f%%)\n", "Any name mismatch", N_mismatch,
            100 * N_mismatch / N_ire))
cat(strrep("-", 55), "\n")
cat(sprintf("%-40s %6d  (%4.1f%%)\n", "O' dropped (OSULLIVAN -> SULLIVAN)",
            sum(changers$o_drop), 100 * sum(changers$o_drop) / N_ire))
cat(sprintf("%-40s %6d  (%4.1f%%)\n", "O' added   (SULLIVAN -> OSULLIVAN)",
            sum(changers$o_add), 100 * sum(changers$o_add) / N_ire))
cat(sprintf("%-40s %6d  (%4.1f%%)\n", "Mc dropped (MCCARTHY -> CARTHY)",
            sum(changers$mc_drop), 100 * sum(changers$mc_drop) / N_ire))
cat(sprintf("%-40s %6d  (%4.1f%%)\n", "Mc added   (CARTHY -> MCCARTHY)",
            sum(changers$mc_add), 100 * sum(changers$mc_add) / N_ire))
cat(sprintf("%-40s %6d  (%4.1f%%)\n", "Mac dropped",
            sum(changers$mac_drop), 100 * sum(changers$mac_drop) / N_ire))
cat(sprintf("%-40s %6d  (%4.1f%%)\n", "Mac added",
            sum(changers$mac_add), 100 * sum(changers$mac_add) / N_ire))
cat(strrep("-", 55), "\n")
cat(sprintf("%-40s %6d  (%4.1f%%)\n", "Total prefix changes",
            sum(changers$prefix_any), 100 * sum(changers$prefix_any) / N_ire))
cat(sprintf("%-40s %6d  (%4.1f%%)\n", "  of which: de-Gaelicization (dropped)",
            sum(changers$prefix_drop), 100 * sum(changers$prefix_drop) / N_ire))
cat(sprintf("%-40s %6d  (%4.1f%%)\n", "  of which: re-Gaelicization (added)",
            sum(changers$prefix_add), 100 * sum(changers$prefix_add) / N_ire))
cat(sprintf("%-40s %6d  (%4.1f%%)\n", "Other mismatches (not prefix)",
            N_mismatch - sum(changers$prefix_any),
            100 * (N_mismatch - sum(changers$prefix_any)) / N_ire))

