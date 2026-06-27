## 17_robustness.R
##
## Robustness checks for SI:
##   (a) Multiplier sensitivity: English-changer rate by origin under
##       adjustment multipliers 1.0, 1.5, 2.0, 2.5 (ENI threshold fixed
##       at 0.5).
##   (b) ENI-threshold sensitivity: English-changer rate by origin
##       under ENI thresholds 0.25, 0.5, 0.75 (multiplier fixed at 1.5).
##
## Re-uses the already-classified ENI vectors and n-gram origin_hat
## from 2_process_many_names.R — does not recompute the underlying
## language profiles.
##
## Output:
##   tables/tab_robustness_multiplier.tex
##   tables/tab_robustness_threshold.tex

library(data.table)

dt <- fread("data/many_countries_classified.csv")
dt <- dt[!origin %in% c("Ireland", "Netherlands")]

classify_origins <- sort(unique(dt$origin))
cat("Origins:", paste(classify_origins, collapse = ", "), "\n")

## Ordering for tables (matches Figure 1 ordering — highest English-change at top)
origin_order <- c("Austria", "China", "Poland", "Russia", "Hungary",
                  "Egypt", "Iran", "Germany", "Greece", "Japan", "Italy")

## Reclassify change_type for a given ENI threshold.
reclassify <- function(dt, thresh) {
    dt <- copy(dt)

    dt[, eni_origin_hat_t := NA_character_]
    for (org in classify_origins) {
        dt[origin == org & !is.na(eni),
           eni_origin_hat_t := ifelse(eni > thresh, "england_1851", org)]
    }
    ## hybrid: ENI where available, else n-gram
    dt[, origin_tilde_t := ifelse(!is.na(eni), eni_origin_hat_t, origin_hat)]
    dt[is.na(origin_tilde_t) | origin_tilde_t == "", origin_tilde_t := origin]

    dt[, change_type_t := NA_character_]
    for (org in classify_origins) {
        dest_names <- dt[origin == org & mismatch == TRUE &
                         origin_tilde_t == "england_1851"]$lname

        dt[origin == org & mismatch == FALSE & origin_tilde_t == org,
           change_type_t := "no_change"]
        dt[origin == org & mismatch == TRUE & origin_tilde_t == org,
           change_type_t := "ethnicity_retaining"]
        dt[origin == org & mismatch == TRUE & origin_tilde_t == "england_1851",
           change_type_t := "ethnicity_hiding"]

        pre_rows <- which(dt$origin == org & dt$mismatch == FALSE &
                          dt$origin_tilde_t == "england_1851")
        if (length(pre_rows) > 0) {
            is_pre <- dt[pre_rows]$lname %in% dest_names |
                      (dt[pre_rows]$eni_origin_hat_t == "england_1851" &
                       !is.na(dt[pre_rows]$eni_origin_hat_t))
            dt[pre_rows[is_pre],  change_type_t := "pre_hidden"]
            dt[pre_rows[!is_pre], change_type_t := "no_change"]
        }
    }
    dt
}

summarise_rates <- function(dt, label) {
    out <- dt[, .(
        N = .N,
        pct_retaining   = 100 * mean(change_type_t == "ethnicity_retaining",
                                     na.rm = TRUE),
        pct_hiding_raw  = 100 * mean(change_type_t == "ethnicity_hiding",
                                     na.rm = TRUE)
    ), by = origin]
    out[, setting := label]
    out
}

## ============================================================
## (a) Multiplier sensitivity
##     (ENI threshold fixed at 0.5; adjustment multiplier varies)
## ============================================================
base <- reclassify(dt, 0.5)
base_rates <- summarise_rates(base, "thresh=0.5")

multipliers <- c(1.0, 1.5, 2.0, 2.5)
mult_wide <- data.table(origin = base_rates$origin, N = base_rates$N,
                        pct_raw = round(base_rates$pct_hiding_raw, 2))
for (m in multipliers) {
    col <- sprintf("mult_%.1f", m)
    mult_wide[[col]] <- round(base_rates$pct_hiding_raw * m, 2)
}
mult_wide <- mult_wide[match(origin_order, origin)]
cat("\n=== (a) Multiplier sensitivity (English-changer %) ===\n")
print(mult_wide)

## Write LaTeX
lines <- c(
    "\\begin{table}[H]",
    "\\caption{\\label{tab:robustness_multiplier} Robustness of the English-changer rate to the unobserved-changer multiplier. Entries are \\% of first-generation male immigrants classified as English-changers (BSI threshold 0.5), multiplied by the adjustment factor at the top of each column. The main text uses $1.5\\times$.}",
    "\\bigskip",
    "\\centering",
    "\\begin{tabular}{l r r r r r}",
    "\\toprule",
    "Origin & $N$ & $1.0\\times$ & $1.5\\times$ & $2.0\\times$ & $2.5\\times$ \\\\",
    "\\midrule"
)
for (i in seq_len(nrow(mult_wide))) {
    r <- mult_wide[i]
    lines <- c(lines,
        sprintf("%s & %s & %.1f & %.1f & %.1f & %.1f \\\\",
                r$origin,
                formatC(r$N, big.mark = ","),
                r$mult_1.0, r$mult_1.5, r$mult_2.0, r$mult_2.5))
}
lines <- c(lines,
    "\\bottomrule",
    "\\end{tabular}",
    "\\end{table}"
)
writeLines(lines, "tables/tab_robustness_multiplier.tex")
cat("Wrote tables/tab_robustness_multiplier.tex\n")

## ============================================================
## (a2) Empirically-grounded bounds on the multiplier.
##      Instead of arbitrary multipliers, bound the uniform
##      adjustment by the multipliers implied by the origins with
##      the LOWEST and HIGHEST maternal-adjusted Ross ratios
##      (Table tab:ross). multiplier = 1 + RATIO_i.
##      Addresses R1's concern that a single uniform 1.5x hides
##      cross-origin heterogeneity.
## ============================================================
ross <- fread("data/ross_ratios.csv")
i_lo <- which.min(ross$ratio_adj)
i_hi <- which.max(ross$ratio_adj)
mult_lo <- 1 + ross$ratio_adj[i_lo]
mult_hi <- 1 + ross$ratio_adj[i_hi]
org_lo  <- ross$origin[i_lo]
org_hi  <- ross$origin[i_hi]
cat(sprintf(paste0("\n=== Ross-ratio bounds on the multiplier ===\n",
                   "Low  = %.3fx (%s, adj. ratio %.3f)\n",
                   "High = %.3fx (%s, adj. ratio %.3f)\n"),
            mult_lo, org_lo, ross$ratio_adj[i_lo],
            mult_hi, org_hi, ross$ratio_adj[i_hi]))

bound_wide <- data.table(origin = base_rates$origin, N = base_rates$N,
                         raw = base_rates$pct_hiding_raw)
bound_wide[, `:=`(lo  = raw * mult_lo,
                  mid = raw * 1.5,
                  hi  = raw * mult_hi)]
bound_wide <- bound_wide[match(origin_order, origin)]
cat("\n=== (a2) Ross-ratio bounded ethnicity-hiding rates (%) ===\n")
print(bound_wide)
max_hi <- max(bound_wide$hi)
cat(sprintf("Max rate under HIGH bound: %.1f%% (%s)\n",
            max_hi, bound_wide$origin[which.max(bound_wide$hi)]))

lines_b <- c(
    "\\begin{table}[H]",
    "\\centering",
    sprintf(paste0("\\caption{\\rev{",
        "Bounds on the ethnicity-hiding rate implied by the observed ",
        "cross-origin variation in unobserved changing. For each origin ",
        "the multiplier is $1+\\text{RATIO}_i$, where $\\text{RATIO}_i$ is ",
        "the maternal-adjusted Ross ratio (Table~\\ref{tab:ross}). The ",
        "\\emph{Low} and \\emph{High} columns apply, uniformly to all ",
        "origins, the multipliers implied by the lowest (%s, $%.2f\\times$) ",
        "and highest (%s, $%.2f\\times$) origin-specific ratios; the ",
        "central column is the $1.5\\times$ adjustment used in the main ",
        "text. Even under the highest observed ratio, every origin remains ",
        "below %.0f\\%%, and the ranking is unchanged.}}"),
        org_lo, mult_lo, org_hi, mult_hi, ceiling(max_hi)),
    "\\label{tab:robustness_ross_bounds}",
    "{\\color{purple}",
    "\\begin{tabular}{l r r r r r}",
    "\\toprule",
    sprintf(paste0("Origin & $N$ & $1.0\\times$ & Low ($%.2f\\times$) & ",
                   "$1.5\\times$ & High ($%.2f\\times$) \\\\"),
            mult_lo, mult_hi),
    "\\midrule"
)
for (i in seq_len(nrow(bound_wide))) {
    r <- bound_wide[i]
    lines_b <- c(lines_b,
        sprintf("%s & %s & %.1f & %.1f & %.1f & %.1f \\\\",
                r$origin, formatC(r$N, big.mark = ","),
                r$raw, r$lo, r$mid, r$hi))
}
lines_b <- c(lines_b,
    "\\bottomrule", "\\end{tabular}", "}", "\\end{table}")
writeLines(lines_b, "tables/tab_robustness_ross_bounds.tex")
cat("Wrote tables/tab_robustness_ross_bounds.tex\n")

## ============================================================
## (b) ENI threshold sensitivity
##     (multiplier fixed at 1.5; threshold varies)
## ============================================================

thresholds <- c(0.25, 0.5, 0.75)
thr_list <- list()
for (th in thresholds) {
    d <- reclassify(dt, th)
    r <- summarise_rates(d, sprintf("thresh=%.2f", th))
    r[, pct_adj := pct_hiding_raw * 1.5]
    thr_list[[as.character(th)]] <- r
}

thr_wide <- data.table(origin = thr_list[["0.5"]]$origin,
                       N = thr_list[["0.5"]]$N)
for (th in thresholds) {
    col <- sprintf("th_%.2f", th)
    thr_wide[[col]] <- round(thr_list[[as.character(th)]]$pct_adj, 2)
}
thr_wide <- thr_wide[match(origin_order, origin)]
cat("\n=== (b) ENI-threshold sensitivity (1.5x adjusted English-changer %) ===\n")
print(thr_wide)

## Write LaTeX
lines <- c(
    "\\begin{table}[H]",
    "\\caption{\\label{tab:robustness_threshold} Robustness of the adjusted English-changer rate ($1.5\\times$) to the BSI classification threshold. A lower threshold (0.25) is more permissive in labelling a name as English; a higher threshold (0.75) is stricter. The main text uses 0.5.}",
    "\\bigskip",
    "\\centering",
    "\\begin{tabular}{l r r r r}",
    "\\toprule",
    "Origin & $N$ & Threshold 0.25 & Threshold 0.50 & Threshold 0.75 \\\\",
    "\\midrule"
)
for (i in seq_len(nrow(thr_wide))) {
    r <- thr_wide[i]
    lines <- c(lines,
        sprintf("%s & %s & %.1f & %.1f & %.1f \\\\",
                r$origin,
                formatC(r$N, big.mark = ","),
                r$th_0.25, r$th_0.50, r$th_0.75))
}
lines <- c(lines,
    "\\bottomrule",
    "\\end{tabular}",
    "\\end{table}"
)
writeLines(lines, "tables/tab_robustness_threshold.tex")
cat("Wrote tables/tab_robustness_threshold.tex\n")
