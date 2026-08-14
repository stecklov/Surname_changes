## 04_robustness.R
##
## Stage 4: the checks in SI Sections S2-S3, all of which ask how much the
## headline English-changer rate could be wrong.
##
##   Table S3   ROSS ratios -- how many changers the data cannot see
##   (unused)   bounds on the multiplier from the observed range of ratios
##   S13, S14   sensitivity to the multiplier and to the ENI threshold
##   Table S2   are the records dropped for missing ZIP different?
##   Table S4   maternal-adjusted bounds on the pre-changer share
##   console    the share arriving before age 16 behind S2.1 Method 1
##
## Reads:  data/derived/many_countries_classified.csv, english_reference.csv,
##         bunmd_zipmissing.csv, ngram_profile_db.rds, eni_vectors.rds,
##         an IPUMS USA 1930 extract
## Writes: data/derived/ross_ratios.csv, age_at_immigration.csv,
##         zip_missing_changers.csv
##         output/tables/tab_ross.tex, tab_bounds.tex,
##         tab_robustness_ross_bounds.tex,
##         tab_robustness_multiplier.tex, tab_robustness_threshold.tex,
##         tab_zip_missing_changers.tex

library(data.table)
library(textcat)
library(ipumsr)

source("code/functions.R")

cls <- fread("data/derived/many_countries_classified.csv")

## ============================================================
## Table S3: ROSS ratios
## ============================================================
## A family that changed its name before the father's record was created
## shows no father-son mismatch, so the observed rate understates the truth.
## For each origin, count applicants whose surname matches a curated list of
## clearly-English destination surnames. Among those:
##   N_obs   = father != son (an observed changer)
##   N_unobs = father == son (an unobserved-changer candidate)
## The maternal-adjusted ratio drops candidates whose mother is also
## English-classified, which removes likely non-ethnic families.
##
## The lists are hand-curated, 9 to 62 surnames per origin, chosen to be
## unambiguously English so that a father-son pair sharing one is unlikely
## to be a coincidence.

EURO_ORIGINS <- c("Austria", "Germany", "Greece", "Hungary",
                  "Italy", "Poland", "Russia")

english_destinations <- list(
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
                   "PARKER", "STEVENS", "NELSON", "SCOTT", "TAYLOR"))

euro <- cls[origin %in% EURO_ORIGINS & !is.na(change_type)]
ross <- rbindlist(lapply(EURO_ORIGINS, function(org) {
    sub <- euro[origin == org & lname %in% english_destinations[[org]]]
    n_obs       <- nrow(sub[mismatch == TRUE])
    n_unobs_raw <- nrow(sub[mismatch == FALSE])
    n_unobs_adj <- nrow(sub[mismatch == FALSE & mother_english == 0])
    data.table(origin = org, n_obs = n_obs,
               n_unobs_raw = n_unobs_raw,
               ratio_raw = if (n_obs > 0) n_unobs_raw / n_obs else NA_real_,
               n_unobs_adj = n_unobs_adj,
               ratio_adj = if (n_obs > 0) n_unobs_adj / n_obs else NA_real_)
}))
setorder(ross, origin)

cat("\n=== ROSS ratios by origin ===\n")
print(ross)
med_raw <- median(ross$ratio_raw, na.rm = TRUE)
mean_raw <- mean(ross$ratio_raw, na.rm = TRUE)
med_adj <- median(ross$ratio_adj, na.rm = TRUE)
mean_adj <- mean(ross$ratio_adj, na.rm = TRUE)
cat(sprintf("Median ratio: raw = %.2f, adjusted = %.2f\n", med_raw, med_adj))
cat(sprintf("Mean   ratio: raw = %.2f, adjusted = %.2f\n", mean_raw, mean_adj))
fwrite(ross, "data/derived/ross_ratios.csv")

fmt_ratio <- function(x) sprintf("%.2f", x)
writeLines(c(
    "\\begin{table}[H]",
    "\\centering",
    "\\caption{ROSS ratios by origin.}",
    "\\label{tab:ross}",
    "\\begin{tabular}{lrrrrr}",
    "\\toprule",
    "Origin & $N^{\\text{obs}}_i$ & $N^{\\text{unobs}}_i$ (raw) & $\\text{RATIO}_i$ (raw) & $N^{\\text{unobs}}_i$ (adj.) & $\\text{RATIO}_i$ (adj.) \\\\",
    "\\midrule",
    sprintf("%-8s & %3s & %3s & %s & %3s & %s \\\\",
            ross$origin, fmt_int(ross$n_obs), fmt_int(ross$n_unobs_raw),
            fmt_ratio(ross$ratio_raw), fmt_int(ross$n_unobs_adj),
            fmt_ratio(ross$ratio_adj)),
    "\\midrule",
    sprintf("Median & & & %s & & %s \\\\", fmt_ratio(med_raw), fmt_ratio(med_adj)),
    sprintf("Mean   & & & %s & & %s \\\\", fmt_ratio(mean_raw), fmt_ratio(mean_adj)),
    "\\bottomrule",
    "\\end{tabular}",
    "\\end{table}"), "output/tables/tab_ross.tex")
cat("Wrote output/tables/tab_ross.tex\n")

## ============================================================
## Tables S13-S14: sensitivity to the multiplier and the ENI threshold
## ============================================================
## Both re-derive the change types from the ENI and n-gram scores already in
## the classified file; the underlying language profiles are not refitted.

reclassify <- function(dt, thresh) {
    dt <- copy(dt)
    dt[, eni_origin_hat_t := NA_character_]
    dt[!is.na(eni), eni_origin_hat_t := ifelse(eni > thresh, "england_1851", origin)]
    dt[, origin_tilde_t := ifelse(!is.na(eni), eni_origin_hat_t, origin_hat)]
    dt[is.na(origin_tilde_t) | origin_tilde_t == "", origin_tilde_t := origin]
    assign_change_type(dt, ORIGINS_11, out = "change_type_t",
                       tilde = "origin_tilde_t", eni_hat = "eni_origin_hat_t")
}

rates_at <- function(dt) dt[, .(N = .N,
    pct_retaining  = 100 * mean(change_type_t == "ethnic_changer", na.rm = TRUE),
    pct_hiding_raw = 100 * mean(change_type_t == "english_changer", na.rm = TRUE)),
    by = origin]

base_rates <- rates_at(reclassify(cls, 0.5))

## (a) Multiplier sensitivity, ENI threshold fixed at 0.5.
mult_wide <- data.table(origin = base_rates$origin, N = base_rates$N,
                        pct_raw = round(base_rates$pct_hiding_raw, 2))
for (m in c(1.0, 1.5, 2.0, 2.5))
    mult_wide[[sprintf("mult_%.1f", m)]] <- round(base_rates$pct_hiding_raw * m, 2)
mult_wide <- mult_wide[match(ORIGIN_ORDER, origin)]
cat("\n=== (a) Multiplier sensitivity (English-changer %) ===\n")
print(mult_wide)

writeLines(c(
    "\\begin{table}[H]",
    "\\caption{\\label{tab:robustness_multiplier} Robustness of the English-changer rate to the unobserved-changer multiplier. Entries are \\% of first-generation male immigrants classified as English-changers (BSI threshold 0.5), multiplied by the adjustment factor at the top of each column. The main text uses $1.5\\times$.}",
    "\\bigskip",
    "\\centering",
    "\\begin{tabular}{l r r r r r}",
    "\\toprule",
    "Origin & $N$ & $1.0\\times$ & $1.5\\times$ & $2.0\\times$ & $2.5\\times$ \\\\",
    "\\midrule",
    sprintf("%s & %s & %.1f & %.1f & %.1f & %.1f \\\\",
            mult_wide$origin, fmt_int(mult_wide$N),
            mult_wide$mult_1.0, mult_wide$mult_1.5,
            mult_wide$mult_2.0, mult_wide$mult_2.5),
    "\\bottomrule",
    "\\end{tabular}",
    "\\end{table}"), "output/tables/tab_robustness_multiplier.tex")
cat("Wrote output/tables/tab_robustness_multiplier.tex\n")

## Not in the SI: rather than arbitrary multipliers, bound the uniform adjustment
## by the multipliers implied by the origins with the lowest and highest
## maternal-adjusted ROSS ratios (multiplier = 1 + RATIO_i). This answers the
## objection that a single uniform 1.5x hides cross-origin heterogeneity.
i_lo <- which.min(ross$ratio_adj); i_hi <- which.max(ross$ratio_adj)
mult_lo <- 1 + ross$ratio_adj[i_lo]; org_lo <- ross$origin[i_lo]
mult_hi <- 1 + ross$ratio_adj[i_hi]; org_hi <- ross$origin[i_hi]
cat(sprintf("\n=== Ross-ratio bounds: low %.3fx (%s), high %.3fx (%s) ===\n",
            mult_lo, org_lo, mult_hi, org_hi))

bound_wide <- data.table(origin = base_rates$origin, N = base_rates$N,
                         raw = base_rates$pct_hiding_raw)
bound_wide[, `:=`(lo = raw * mult_lo, mid = raw * 1.5, hi = raw * mult_hi)]
bound_wide <- bound_wide[match(ORIGIN_ORDER, origin)]
print(bound_wide)
max_hi <- max(bound_wide$hi)

writeLines(c(
    "\\begin{table}[H]",
    "\\centering",
    "\\caption{\\rev{Bounds on the English-changer rate from the observed range of Ross ratios.}}",
    "\\label{tab:robustness_ross_bounds}",
    "{\\color{purple}",
    "\\begin{tabular}{l r r r r r}",
    "\\toprule",
    sprintf(paste0("Origin & $N$ & $1.0\\times$ & Low ($%.2f\\times$) & ",
                   "$1.5\\times$ & High ($%.2f\\times$) \\\\"), mult_lo, mult_hi),
    "\\midrule",
    sprintf("%s & %s & %.1f & %.1f & %.1f & %.1f \\\\",
            bound_wide$origin, fmt_int(bound_wide$N),
            bound_wide$raw, bound_wide$lo, bound_wide$mid, bound_wide$hi),
    "\\bottomrule",
    "\\end{tabular}",
    "}",
    "",
    "\\smallskip",
    sprintf(paste0(
        "{\\footnotesize \\rev{\\textit{Note:} The Low ($%.2f\\times$, %s) and ",
        "High ($%.2f\\times$, %s) columns apply the extreme origin-specific ",
        "multipliers ($1+\\text{RATIO}_i$, Table~\\ref{tab:ross}) uniformly to ",
        "all origins; the central column is the main-text $1.5\\times$. Even at ",
        "the highest observed ratio, every origin stays below %.0f\\%% and the ",
        "ranking is unchanged.}}"),
        mult_lo, org_lo, mult_hi, org_hi, ceiling(max_hi)),
    "\\end{table}"), "output/tables/tab_robustness_ross_bounds.tex")
cat("Wrote output/tables/tab_robustness_ross_bounds.tex\n")

## (b) ENI-threshold sensitivity, multiplier fixed at 1.5. A lower threshold
## is more permissive in calling a name English.
thresholds <- c(0.25, 0.5, 0.75)
thr_rates <- lapply(thresholds, function(th) {
    r <- rates_at(reclassify(cls, th))
    r[, pct_adj := pct_hiding_raw * 1.5][]
})
thr_wide <- data.table(origin = thr_rates[[2]]$origin, N = thr_rates[[2]]$N)
for (i in seq_along(thresholds))
    thr_wide[[sprintf("th_%.2f", thresholds[i])]] <- round(thr_rates[[i]]$pct_adj, 2)
thr_wide <- thr_wide[match(ORIGIN_ORDER, origin)]
cat("\n=== (b) ENI-threshold sensitivity (1.5x adjusted English-changer %) ===\n")
print(thr_wide)

writeLines(c(
    "\\begin{table}[H]",
    "\\caption{\\label{tab:robustness_threshold} Robustness of the adjusted English-changer rate ($1.5\\times$) to the BSI classification threshold. A lower threshold (0.25) is more permissive in labelling a name as English; a higher threshold (0.75) is stricter. The main text uses 0.5.}",
    "\\bigskip",
    "\\centering",
    "\\begin{tabular}{l r r r r}",
    "\\toprule",
    "Origin & $N$ & Threshold 0.25 & Threshold 0.50 & Threshold 0.75 \\\\",
    "\\midrule",
    sprintf("%s & %s & %.1f & %.1f & %.1f \\\\",
            thr_wide$origin, fmt_int(thr_wide$N),
            thr_wide$th_0.25, thr_wide$th_0.50, thr_wide$th_0.75),
    "\\bottomrule",
    "\\end{tabular}",
    "\\end{table}"), "output/tables/tab_robustness_threshold.tex")
cat("Wrote output/tables/tab_robustness_threshold.tex\n")

## ============================================================
## Maternal maiden name: bounds on the pre-changer share (SI S3)
## ============================================================
## The mother's maiden name is a third name the family did not choose. If
## unobserved-changer candidates are truly ethnic families, their mothers'
## names should be ethnic at rates similar to non-changers; if they are
## non-ethnic families, English-classified mothers will be over-represented.
##
## This block deliberately refits the classifier on the no-change +
## pre-changer subsample, without the England-overlap cleaning, rather than
## reusing mother_english from 02_classify.R. That is what produced the
## published bounds. The seed only governs the 10,000-name profile
## subsample: the bounds below are identical across seeds to one decimal.
set.seed(20240617)

mom <- cls[change_type %in% c("no_change", "pre_changer")]
mom <- mom[!is.na(mother_lname) & nchar(mother_lname) > 2]

eng_ref <- fread("data/derived/english_reference.csv")
eng_names_dt <- eng_ref[origin == "england_1851"]
eng_names <- gsub("\\?+", "", eng_names_dt$lname)
eng_names <- eng_names[!is.na(eng_names) & nchar(eng_names) > 2]

mom_origins <- mom[, unique(origin)]
profile_texts <- list(england_1851 = paste(eng_names, collapse = " "))
for (org in mom_origins) {
    fn <- mom[origin == org]$father_lname
    fn <- fn[!is.na(fn) & nchar(fn) > 2]
    if (length(fn) > 10000) fn <- sample(fn, 10000)
    profile_texts[[org]] <- paste(fn, collapse = " ")
}
mom_db <- textcat_profile_db(unlist(profile_texts))

mom[, c("mom_eni", "mom_eni_hat", "mom_ngram") :=
        .(NA_real_, NA_character_, NA_character_)]
for (org in mom_origins) {
    cat(" ", org, "\n")
    eni_vec <- eni_vector(eng_names_dt, mom[origin == org]$father_lname, org)
    mom[origin == org, `:=`(
        mom_eni   = eni_vec[mother_lname],
        mom_ngram = textcat(mother_lname, p = mom_db[c("england_1851", org)]))]
    mom[origin == org, mom_eni_hat := ifelse(mom_eni > 0.5, "england_1851", org)]
}
mom[, mom_class := ifelse(!is.na(mom_eni), mom_eni_hat, mom_ngram)]
mom[is.na(mom_class) | mom_class == "", mom_class := origin]
mom[, mother_eng := mom_class == "england_1851"]

cat("\n=== Mother's maiden name: % English-classified ===\n")
print(dcast(mom[, .(N = .N, pct = round(100 * mean(mother_eng), 1)),
                by = .(origin, change_type)],
            origin ~ change_type, value.var = c("N", "pct")))

## Two bounds on the total Americanization rate. The conservative bound
## treats every candidate with an English mother as non-ethnic; the generous
## bound removes only the excess over the non-changer baseline, allowing for
## intermarriage.
main <- cls[!is.na(change_type), .(
    N = .N,
    no_change  = round(100 * mean(change_type == "no_change"), 1),
    eth_retain = round(100 * mean(change_type == "ethnic_changer"), 1),
    eng_chg    = round(100 * mean(change_type == "english_changer"), 1),
    pre_chg    = round(100 * mean(change_type == "pre_changer"), 1)), by = origin]
mother_tab <- mom[, .(
    base_eng = 100 * mean(mother_eng[change_type == "no_change"]),
    pre_eng  = 100 * mean(mother_eng[change_type == "pre_changer"])), by = origin]
main <- merge(main, mother_tab, by = "origin")
main[, pre_low := round(pre_chg * (1 - pre_eng / 100), 1)]
main[, excess := pmax(0, (pre_eng - base_eng) / (100 - base_eng))]
main[, pre_high := round(pre_chg * (1 - excess), 1)]

cat("\n=== Adjusted pre-changer bounds ===\n")
cat("pre_low  = pre_chg assuming all English mothers are non-ethnic births\n")
cat("pre_high = pre_chg assuming only the excess over baseline is non-ethnic\n")
print(main[order(-eng_chg),
           .(origin, no_change, eth_retain, eng_chg, pre_chg,
             base_eng = round(base_eng, 1), pre_eng = round(pre_eng, 1),
             pre_low, pre_high)])

## The two ranges quoted in the SI prose, over the same seven origins the
## bounds table below covers.
euro <- main[origin %in% EURO_ORIGINS]
cat(sprintf(paste0("\nMaternal English rate, %d European origins:\n",
                   "  among non-changers          %.1f%% (%s) to %.1f%% (%s)\n",
                   "  among unobserved candidates %.1f%% (%s) to %.1f%% (%s)\n"),
            nrow(euro),
            min(euro$base_eng), euro$origin[which.min(euro$base_eng)],
            max(euro$base_eng), euro$origin[which.max(euro$base_eng)],
            min(euro$pre_eng),  euro$origin[which.min(euro$pre_eng)],
            max(euro$pre_eng),  euro$origin[which.max(euro$pre_eng)]))

## ------------------------------------------------------------
## Table S4: total Americanization rate under each assumption
## ------------------------------------------------------------
## Restricted to the seven European origins, which are the ones with curated
## destination-surname lists above. "Observed" is the directly measured
## English-changer rate; the two bounds add the surviving share of unobserved
## changers; the last column is the uniform multiplier used in the main text.
bounds <- main[origin %in% EURO_ORIGINS][order(-eng_chg)]
bounds[, `:=`(conservative = eng_chg + pre_low,
              generous     = eng_chg + pre_high,
              uniform      = eng_chg * 1.5)]

writeLines(c(
    "\\begin{table}[h]",
    "\\centering",
    "\\caption{Total Americanization rates under alternative unobserved-changer",
    "  assumptions, by origin.  ``Observed'' is the directly measured",
    "  English-changer rate; ``Conservative'' and ``Generous'' are the",
    "  maternal-adjusted bounds; ``$1.5\\times$'' is the uniform multiplier",
    "  used in the main text.}",
    "\\label{tab:bounds}",
    "\\begin{tabular}{lrrrrr}",
    "\\toprule",
    "Origin & Observed & Unobserved (raw) & Conservative & Generous & $1.5\\times$ \\\\",
    "\\midrule",
    sprintf("%-7s & %4.1f\\%% & %4.1f\\%% & %4.1f\\%% & %4.1f\\%% & %4.1f\\%% \\\\",
            bounds$origin, bounds$eng_chg, bounds$pre_chg,
            bounds$conservative, bounds$generous, bounds$uniform),
    "\\bottomrule",
    "\\end{tabular}",
    "\\end{table}"), "output/tables/tab_bounds.tex")
cat("Wrote output/tables/tab_bounds.tex\n")

## ============================================================
## Age at immigration (SI S2.1, Method 1)
## ============================================================
## Share of the foreign-born who arrived before age 16, which bounds the
## unobserved-changer multiplier at 1 / (1 - c). The Immigration Act of 1907
## barred unaccompanied children under 16 from normal admission, so under-16
## arrival is the era-appropriate "came with a parent" line.
##
## We deliberately do NOT condition on age in 1930 or on sex: c is a property
## of the age-at-arrival distribution, not of who happens to be observed at a
## census date. A "must be an adult in 1930" filter would drop currently-young
## child arrivals while keeping currently-young adult arrivals, biasing the
## child-arrival share down.

US_CORE <- c("AGE", "BPL", "PERWT")

us_extract <- NA_character_
for (xml in Sys.glob("data/raw/usa_*.xml")) {
    if (!file.exists(sub("\\.xml$", ".dat.gz", xml))) next
    vars <- read_ipums_ddi(xml)$var_info$var_name
    if (all(US_CORE %in% vars) && any(c("YRIMMIG", "YRSUSA1") %in% vars)) {
        us_extract <- xml; break
    }
}

if (is.na(us_extract)) {
    cat("No IPUMS USA 1930 extract under data/raw/. Requesting one...\n")
    ext <- define_extract_micro(
        collection  = "usa",
        description = "Name changes replication: 1930 age at immigration",
        samples     = "us1930b",
        variables   = c("AGE", "BPL", "YRIMMIG", "PERWT"))
    ext <- wait_for_extract(submit_extract(ext))
    files <- download_extract(ext, download_dir = "data/raw")
    us_extract <- files[endsWith(files, ".xml")][1]
}

census <- as.data.table(read_ipums_micro(read_ipums_ddi(us_extract),
                                         verbose = FALSE))
cat(sprintf("Loaded 1930 5%% extract (%s): %d rows\n",
            basename(us_extract), nrow(census)))

## IPUMS serves either YRIMMIG (asked directly in 1930) or YRSUSA1 (years in
## the US); accept either. YRIMMIG == 0 codes "N/A".
if (!"YRSUSA1" %in% names(census)) {
    census[, YRSUSA1 := YEAR - YRIMMIG]
    census[YRIMMIG == 0, YRSUSA1 := 0]
}

fb <- census[BPL >= 100 & YRSUSA1 > 0]
fb[, age_immig := AGE - YRSUSA1]
fb <- fb[age_immig >= 0 & age_immig <= 80]
cat(sprintf("Foreign-born with valid YRSUSA1: %d rows (weighted %.2fM)\n",
            nrow(fb), sum(fb$PERWT) / 1e6))

pct_u16 <- function(d) 100 * sum(d$PERWT * (d$age_immig < 16)) / sum(d$PERWT)

## The 11 analysis origins in IPUMS BPL codes.
BPL_MAP <- c("434" = "Italy",  "453" = "Germany", "455" = "Poland",
             "465" = "Russia", "450" = "Austria", "454" = "Hungary",
             "433" = "Greece", "501" = "Japan",   "500" = "China",
             "600" = "Egypt",  "522" = "Iran")
fb[, origin := BPL_MAP[as.character(BPL)]]

by_origin <- fb[!is.na(origin),
                .(N_rows = .N, N_wtd = sum(PERWT), pct_u16 = pct_u16(.SD)),
                by = origin][order(pct_u16)]
pooled_all <- fb[, .(origin = "(pooled, all FB)", N_rows = .N,
                     N_wtd = sum(PERWT), pct_u16 = pct_u16(.SD))]
pooled_11 <- fb[!is.na(origin), .(origin = "(pooled, 11 origins)", N_rows = .N,
                                  N_wtd = sum(PERWT), pct_u16 = pct_u16(.SD))]

cat(sprintf("\nPooled, all foreign-born: %% < 16 = %.1f\n", pooled_all$pct_u16))
cat(sprintf("Pooled, 11 origins:       %% < 16 = %.1f\n", pooled_11$pct_u16))
print(by_origin)
cat(sprintf("Range across 11 origins: %.1f%% (%s) to %.1f%% (%s)\n",
            by_origin$pct_u16[1], by_origin$origin[1],
            by_origin$pct_u16[nrow(by_origin)],
            by_origin$origin[nrow(by_origin)]))

fwrite(rbind(pooled_all, pooled_11, by_origin),
       "data/derived/age_at_immigration.csv")

cat("\nSensitivity to the age threshold (pooled, all foreign-born):\n")
print(data.table(threshold = 14:18,
                 pct = sapply(14:18, function(k)
                     100 * sum(fb$PERWT * (fb$age_immig < k)) / sum(fb$PERWT))))
rm(census, fb); invisible(gc())

## ============================================================
## Table S2: are the ZIP-missing records different?
## ============================================================
## The ZIP requirement drops 4.16M records. Replay the classification on the
## dropped records, using the classifier fitted on the zip-present data, and
## compare English-changer rates by origin. A negative difference means the
## dropped group changed names less often, which makes the ZIP requirement
## conservative rather than inflationary.

zm <- fread("data/derived/bunmd_zipmissing.csv")
zm[, father_lname := clean_last_names(father_lname)]
zm[, lname        := clean_last_names(lname)]
zm <- zm[!is.na(lname) & !is.na(father_lname)]
zm[, mismatch := father_lname != lname]

full_db     <- readRDS("data/derived/ngram_profile_db.rds")
eni_vectors <- readRDS("data/derived/eni_vectors.rds")

zm[, c("eni", "eni_hat", "ngram_hat") := .(NA_real_, NA_character_, NA_character_)]
for (org in ORIGINS_11) {
    cat("  classify:", org, "\n")
    eni_vec <- eni_vectors[[org]]
    zm[origin == org, `:=`(
        eni       = eni_vec[lname],
        ngram_hat = textcat(lname, p = full_db[c("england_1851", org)]))]
    zm[origin == org, eni_hat := ifelse(eni > 0.5, "england_1851", org)]
}
zm[, origin_tilde := ifelse(!is.na(eni), eni_hat, ngram_hat)]
zm[is.na(origin_tilde) | origin_tilde == "", origin_tilde := origin]
zm[, english_changer := mismatch & origin_tilde == "england_1851"]

by_zip <- zm[, .(N = .N,
                 pct_mismatch = round(100 * mean(mismatch), 2),
                 pct_eng_change = round(100 * mean(english_changer), 2)),
             by = .(origin, zip_missing)][order(origin, zip_missing)]
print(by_zip, nrows = 100)

wide <- dcast(by_zip, origin ~ zip_missing,
              value.var = c("N", "pct_mismatch", "pct_eng_change"))
setnames(wide,
         c("N_FALSE", "N_TRUE", "pct_mismatch_FALSE", "pct_mismatch_TRUE",
           "pct_eng_change_FALSE", "pct_eng_change_TRUE"),
         c("N_zip", "N_nozip", "pct_mismatch_zip", "pct_mismatch_nozip",
           "pct_engch_zip", "pct_engch_nozip"))
wide[, diff_mismatch := round(pct_mismatch_nozip - pct_mismatch_zip, 2)]
wide[, diff_engch    := round(pct_engch_nozip - pct_engch_zip, 2)]
setorder(wide, -N_zip)

pooled <- zm[, .(N = .N,
                 pct_mismatch = round(100 * mean(mismatch), 2),
                 pct_engch = round(100 * mean(english_changer), 2)),
             by = zip_missing]
cat("\n=== Pooled across 11 origins ===\n")
print(pooled)
fwrite(wide, "data/derived/zip_missing_changers.csv")

row_tex <- function(o, nz, nn, ez, en, df)
    sprintf("%-8s & %9s & %8s & %5.2f & %5.2f & %6.2f \\\\",
            o, fmt_int_tex(nz), fmt_int_tex(nn), ez, en, df)
pz <- pooled[zip_missing == FALSE]; pn <- pooled[zip_missing == TRUE]

writeLines(c(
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
vapply(seq_len(nrow(wide)), function(i) {
    r <- wide[i]
    row_tex(r$origin, r$N_zip, r$N_nozip, r$pct_engch_zip,
            r$pct_engch_nozip, r$diff_engch)
}, character(1)),
"\\midrule",
row_tex("Pooled", pz$N, pn$N, pz$pct_engch, pn$pct_engch,
        round(pn$pct_engch - pz$pct_engch, 2)),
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
"\\end{table}"), "output/tables/tab_zip_missing_changers.tex")
cat("Wrote output/tables/tab_zip_missing_changers.tex\n")
