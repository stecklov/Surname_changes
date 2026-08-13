## 20_birth_cohort_analysis.R
## ---------------------------------------------------------------------------
## English-surname changing by BIRTH COHORT among foreign-born male immigrants.
##
## Reproduces, for audit, the numbers discussed in the cohort-coverage analysis:
##   (1) birth-cohort distribution + full change-type breakdown
##   (2) English-changer rate by cohort: raw, 1.5x-adjusted, ratio to 1930+
##   (3) "great wave" (<=1909) vs "later" (>=1920) two-group contrast
##   (4) two-way LPM: English-changer ~ birth cohort + origin fixed effects
##       (raw vs origin-adjusted), joint Wald test, linear per-decade trend
##   (5) origin-adjusted predicted rate by cohort
##   (6) FIGURE: cohort coefficients with 95% CIs (raw vs origin-adjusted)
##
## Sample = EXACTLY the Figure 1 sample (see 03_figure.R):
##   data/many_countries_classified.csv, 11 origins (drop Ireland/Netherlands),
##   non-missing change_type.
##
## Outcome of interest = change_type == "ethnicity_hiding"  (English-changer).
## The 1.5x multiplier on the hiding rate accounts for undetectable
## "pre-changers" (see paper Section "unobserved"); applied only where labelled.
##
## Inputs:  data/many_countries_classified.csv
## Outputs: data/birth_cohort_rates.csv     (descriptive rates by cohort)
##          data/birth_cohort_coefs.csv     (regression coefs + 95% CI)
##          figures/fig_birth_cohort_coefs.pdf
## ---------------------------------------------------------------------------

library(data.table)
suppressMessages(library(fixest))

ADJ <- 1.5  # pre-changer multiplier (paper's headline adjustment)

## ---- 0. Load & build the Figure 1 sample --------------------------------
dt  <- fread("data/many_countries_classified.csv")
fig <- dt[!origin %in% c("Ireland", "Netherlands") & !is.na(change_type)]

## coerce integer cols used in median()/quantile() to numeric (avoids
## data.table "type integer but expecting double" errors across groups)
fig[, age_first_application  := as.numeric(age_first_application)]
fig[, year_first_application := as.numeric(year_first_application)]

fig[, hiding    := as.integer(change_type == "ethnicity_hiding")]
fig[, retaining := as.integer(change_type == "ethnicity_retaining")]

cat(sprintf("\nFigure 1 sample N = %d\n", nrow(fig)))
cat(sprintf("Overall raw English-changer rate = %.2f%% (%.2f%% adjusted x%.1f)\n",
            100 * mean(fig$hiding), 100 * ADJ * mean(fig$hiding), ADJ))

## ---- cohort definitions -------------------------------------------------
## main 5-level scheme (pre-1900 pooled; cells <1900 are thin)
lab5 <- c("<=1899", "1900-09", "1910-19", "1920-29", "1930+")
fig[, cohort := factor(
        cut(byear, c(-Inf, 1899, 1909, 1919, 1929, Inf), labels = lab5),
        levels = lab5)]

## finer split *within* pre-1900, for transparency on the small cells
labf <- c("<=1879", "1880-89", "1890-99", "1900-09", "1910-19", "1920-29", "1930+")
fig[, cohort_fine := factor(
        cut(byear, c(-Inf, 1879, 1889, 1899, 1909, 1919, 1929, Inf), labels = labf),
        levels = labf)]

## ===========================================================================
## 1. Birth-cohort distribution + full change-type breakdown
## ===========================================================================
cat("\n=== [1a] Change-type breakdown by birth cohort (5-level) ===\n")
tab5 <- fig[, .(N = .N,
                pct_of_sample  = round(100 * .N / nrow(fig), 2),
                kept_unchanged = round(100 * mean(change_type == "no_change"), 1),
                ethnic_change  = round(100 * mean(change_type == "ethnicity_retaining"), 1),
                english_change = round(100 * mean(change_type == "ethnicity_hiding"), 2),
                pre_hidden     = round(100 * mean(change_type == "pre_hidden"), 1)),
            keyby = cohort]
print(tab5)

cat("\n=== [1b] Finer view of the small pre-1900 cells ===\n")
tabf <- fig[, .(N = .N,
                english_change = round(100 * mean(change_type == "ethnicity_hiding"), 2),
                ethnic_change  = round(100 * mean(change_type == "ethnicity_retaining"), 1)),
            keyby = cohort_fine]
print(tabf)

## ===========================================================================
## 2. English-changer rate by cohort: raw, adjusted, ratio to 1930+
## ===========================================================================
base_rate <- fig[cohort == "1930+", mean(hiding)]
rates <- fig[, .(N = .N,
                 eng_raw = round(100 * mean(hiding), 2),
                 eng_adj = round(100 * ADJ * mean(hiding), 2),
                 ratio_vs_1930plus = round(mean(hiding) / base_rate, 2)),
             keyby = cohort]
cat("\n=== [2] English-changer rate by cohort (raw, x1.5 adj, ratio) ===\n")
print(rates)

## ===========================================================================
## 3. "Great wave" (<=1909) vs "later" (>=1920) two-group contrast
## ===========================================================================
fig[, grp := fifelse(byear <= 1909, "great_wave_<=1909",
              fifelse(byear >= 1920, "later_>=1920", NA_character_))]
grp_tab <- fig[!is.na(grp),
               .(N = .N,
                 kept_unchanged     = round(100 * mean(change_type == "no_change"), 1),
                 did_not_anglicize  = round(100 * (1 - mean(hiding)), 1),
                 english_change_raw = round(100 * mean(hiding), 2),
                 english_change_adj = round(100 * ADJ * mean(hiding), 2)),
               keyby = grp]
cat("\n=== [3] Great-wave vs later immigrants ===\n")
print(grp_tab)
cat(sprintf("Great-wave / later ratio (raw English-changer) = %.2fx\n",
            fig[byear <= 1909, mean(hiding)] / fig[byear >= 1920, mean(hiding)]))

## ===========================================================================
## 4. Two-way regression: English-changer ~ cohort + origin FE
## ===========================================================================
fig[, origin := factor(origin)]
m_raw <- feols(hiding ~ i(cohort, ref = "1930+"),            data = fig, vcov = "hetero")
m_adj <- feols(hiding ~ i(cohort, ref = "1930+") | origin,   data = fig, vcov = "hetero")

cat("\n=== [4a] LPM coefficients (pp vs 1930+ cohort) ===\n")
print(etable(m_raw, m_adj,
             headers = c("No control", "+ Origin FE"),
             digits = "r4", fitstat = ~ n + r2))

cat("\n=== [4b] Joint Wald test: cohort dummies matter net of origin? ===\n")
print(wald(m_adj, "cohort"))

## linear per-decade birth-year trend, net of origin
fig[, byear_dec := (byear - 1920) / 10]   # centered at 1920, units = decades
m_lin <- feols(hiding ~ byear_dec | origin, data = fig, vcov = "hetero")
cat("\n=== [4c] Linear trend: change in English-changer prob per decade of birth (origin FE) ===\n")
print(coeftable(m_lin))
ci_lin <- confint(m_lin)
cat(sprintf("Per-decade effect = %.4f pp-units (%.2f pp), 95%% CI [%.2f, %.2f] pp\n",
            coef(m_lin)[["byear_dec"]], 100 * coef(m_lin)[["byear_dec"]],
            100 * ci_lin["byear_dec", 1], 100 * ci_lin["byear_dec", 2]))

## ===========================================================================
## 5. Origin-adjusted predicted rate by cohort
##    (predict every obs under each cohort, average -> standardized to the
##     full-sample origin composition)
## ===========================================================================
pred_rate <- sapply(lab5, function(cc) {
    nd <- copy(fig); nd[, cohort := factor(cc, levels = lab5)]
    100 * mean(predict(m_adj, newdata = nd))
})
raw_rate <- fig[, 100 * mean(hiding), keyby = cohort][lab5, V1]
pred_tab <- data.table(cohort = lab5,
                       N = fig[, .N, keyby = cohort][lab5, N],
                       raw_pct = round(raw_rate, 2),
                       origin_adj_pct = round(pred_rate, 2))
cat("\n=== [5] Origin-adjusted predicted English-changer rate by cohort ===\n")
print(pred_tab)

## ===========================================================================
## 6. FIGURE: cohort coefficients with 95% CIs (raw vs origin-adjusted)
## ===========================================================================
get_coefs <- function(m, model_label) {
    cf <- coef(m); se <- se(m)
    keep <- grep("^cohort::", names(cf))
    data.table(
        model  = model_label,
        cohort = sub("cohort::", "", names(cf)[keep]),
        est_pp = 100 * cf[keep],
        lo_pp  = 100 * (cf[keep] - 1.96 * se[keep]),
        hi_pp  = 100 * (cf[keep] + 1.96 * se[keep]))
}
co <- rbind(get_coefs(m_raw, "No control"),
            get_coefs(m_adj, "+ Origin FE"))
## add the reference cohort at 0 (no CI) so the x-axis is complete
co <- rbind(co,
            data.table(model = unique(co$model), cohort = "1930+",
                       est_pp = 0, lo_pp = NA, hi_pp = NA))
co[, cohort := factor(cohort, levels = lab5)]
setorder(co, model, cohort)

fwrite(rates,    "data/birth_cohort_rates.csv")
fwrite(co,       "data/birth_cohort_coefs.csv")

xpos <- as.integer(co$cohort)
dodge <- ifelse(co$model == "No control", -0.09, 0.09)
col_raw <- "#8C8C8C"; col_adj <- "#C0392B"
co[, col := ifelse(model == "No control", col_raw, col_adj)]

pdf("figures/fig_birth_cohort_coefs.pdf", width = 7, height = 4.8)
par(mar = c(4.5, 5, 3, 1), mgp = c(2.6, 0.7, 0))
ylim <- range(c(co$lo_pp, co$hi_pp, 0), na.rm = TRUE) + c(-0.3, 0.3)
plot(NA, xlim = c(0.6, length(lab5) + 0.4), ylim = ylim,
     xaxt = "n", xlab = "", ylab = "", bty = "l")
abline(h = 0, col = "grey70", lty = 2)
## error bars (only where CI is defined, i.e. non-reference cohorts) + points
co[, xp := xpos + dodge]
eb <- co[!is.na(lo_pp)]
arrows(eb$xp, eb$lo_pp, eb$xp, eb$hi_pp,
       length = 0.03, angle = 90, code = 3, col = eb$col, lwd = 1.6)
points(co$xp, co$est_pp, pch = 19, col = co$col, cex = 1.3)
## reference marker
points(which(lab5 == "1930+"), 0, pch = 4, col = "black", cex = 1.1)
axis(1, at = seq_along(lab5), labels = lab5)
mtext("Birth cohort", side = 1, line = 2.6)
mtext("English-changer rate vs. 1930+ cohort (percentage points)",
      side = 2, line = 2.8)
title("Surname Anglicization rises with earlier birth cohort\n(robust to national-origin composition)",
      cex.main = 0.95)
legend("topright", bty = "n", pch = 19, col = c(col_raw, col_adj),
       legend = c("No control", "+ Origin fixed effects"), cex = 0.9)
text(which(lab5 == "1930+"), 0.45, "reference (×)", adj = c(0.9, 0.5),
     cex = 0.7, col = "grey40")
dev.off()
cat("\nWrote figures/fig_birth_cohort_coefs.pdf\n")
cat("Wrote data/birth_cohort_rates.csv and data/birth_cohort_coefs.csv\n")
