## report_figures.R
## Generate comparison figures for the DJN specification error report

library(data.table)

dt <- fread("data/many_countries_classified.csv")
dt <- dt[origin != "Ireland" & change_type != "unclassified_change"]
dt[, origin_fac := relevel(factor(origin), ref = "Netherlands")]
dt[, hiding := as.integer(change_type %in% c("english_changer", "pre_changer"))]
dt[, year_bin := floor(year_first_application / 5) * 5]

## DJN names
djn_names <- c("BERMAN","CAPLAN","COHEN","EPSTEIN","FELDMAN","FREEDMAN","FRIEDMAN",
               "GOLDBERG","GOLDMAN","GOLDSTEIN","GOODMAN","GREENBERG","GROSS","GROSSMAN",
               "JACOBS","JAFFE","KAHN","KAPLAN","KATZ","KOHN","LEVIN","LEVINE","LEVINSON",
               "LEVY","LIEBERMAN","ROSEN","ROSENBERG","ROSENTHAL","RUBIN","SCHWARTZ",
               "SHAPIRO","SIEGEL","SILVERMAN","STERN","WEINSTEIN","WEISS")
dt[, djn := as.integer(father_lname %in% djn_names)]
dt[, djn_share := mean(djn), by = .(origin, year_bin)]

grand_mean <- 100 * mean(dt$hiding)

make_interval_label <- function(yr) sprintf("%d-%02d", yr + 1, (yr + 5) %% 100)

## --- Three-panel figure: origin+age only | wrong spec | right spec ---

## Panel 1: origin + age only (no DJN control) — the baseline
m_base <- lm(hiding ~ origin_fac + age_first_application, data = dt)
dt[, resid_base := residuals(m_base)]
trend_base <- dt[, .(hiding_rate = grand_mean + 100 * mean(resid_base),
                     se = 100 * sd(resid_base) / sqrt(.N), N = .N),
                 by = year_bin][order(year_bin)]
trend_base[, lo := hiding_rate - 1.96 * se]
trend_base[, hi := hiding_rate + 1.96 * se]

## Panel 2: wrong spec (individual binary)
m_wrong <- lm(hiding ~ origin_fac + age_first_application + djn, data = dt)
dt[, resid_wrong := residuals(m_wrong)]
trend_wrong <- dt[, .(hiding_rate = grand_mean + 100 * mean(resid_wrong),
                      se = 100 * sd(resid_wrong) / sqrt(.N), N = .N),
                  by = year_bin][order(year_bin)]
trend_wrong[, lo := hiding_rate - 1.96 * se]
trend_wrong[, hi := hiding_rate + 1.96 * se]

## Panel 3: right spec (group share)
m_right <- lm(hiding ~ origin_fac + age_first_application + djn_share, data = dt)
dt[, resid_right := residuals(m_right)]
trend_right <- dt[, .(hiding_rate = grand_mean + 100 * mean(resid_right),
                      se = 100 * sd(resid_right) / sqrt(.N), N = .N),
                  by = year_bin][order(year_bin)]
trend_right[, lo := hiding_rate - 1.96 * se]
trend_right[, hi := hiding_rate + 1.96 * se]

ylim <- c(0, max(c(trend_base$hi, trend_wrong$hi, trend_right$hi)) * 1.15)

plot_trend <- function(tr, main_title, show_n = TRUE) {
    xpos <- seq_along(tr$year_bin)
    plot(NA, xlim = range(xpos), ylim = ylim,
         xlab = "Year of first SS-5 application",
         ylab = "Ethnicity-hiding rate (%)",
         main = main_title, xaxt = "n", cex.main = 0.9)
    axis(1, at = xpos, labels = make_interval_label(tr$year_bin), cex.axis = 0.65)
    polygon(c(xpos, rev(xpos)), c(tr$lo, rev(tr$hi)),
            col = adjustcolor("steelblue", 0.25), border = NA)
    lines(xpos, tr$hiding_rate, type = "b", pch = 16, lwd = 2)
    if (show_n) {
        text(xpos, tr$hiding_rate,
             labels = sprintf("N=%dk", round(tr$N/1000)),
             pos = 3, cex = 0.6)
    }
}

pdf("figures/report_three_panels.pdf", width = 14, height = 4.5)
par(mfrow = c(1, 3), mar = c(4, 4, 3, 1))
plot_trend(trend_base, "(a) Adjusted: origin + age")
plot_trend(trend_wrong, "(b) Adjusted: origin + age + DJN (individual)")
plot_trend(trend_right, "(c) Adjusted: origin + age + DJN share (group)")
dev.off()
cat("Wrote report_three_panels.pdf\n")

## --- Two-panel: wrong vs right only ---
pdf("figures/report_wrong_vs_right.pdf", width = 10, height = 4.5)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
plot_trend(trend_base, "(a) Origin + age only (baseline)")
plot_trend(trend_right, "(b) Origin + age + DJN share (correct spec)")
dev.off()
cat("Wrote report_wrong_vs_right.pdf\n")

## print regression summaries for report
cat("\n=== WRONG SPEC ===\n")
cf_w <- coef(summary(m_wrong))
cat(sprintf("djn (individual): coef = %.4f, SE = %.4f, p = %.4f\n",
            cf_w["djn",1], cf_w["djn",2], cf_w["djn",4]))

cat("\n=== RIGHT SPEC ===\n")
cf_r <- coef(summary(m_right))
cat(sprintf("djn_share (group): coef = %.4f, SE = %.4f, p = %.4f\n",
            cf_r["djn_share",1], cf_r["djn_share",2], cf_r["djn_share",4]))
