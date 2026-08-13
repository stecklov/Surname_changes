## 05_zip3_and_trends.R
## (A) Zip3 analysis: does co-ethnic concentration predict hiding?
## (B) Time trends: hiding rate by year_first_application, controlling for origin

library(data.table)

dt <- fread("data/many_countries_classified.csv")

## exclude Ireland (no classification) and unclassified_change
dt <- dt[origin != "Ireland" & change_type != "unclassified_change"]

## ============================================================
## (A) Zip3 analysis
## ============================================================
cat("=== ZIP3 ANALYSIS ===\n\n")

## create zip3
dt[, zip3 := substr(zip_residence, 1, 3)]
dt <- dt[!is.na(suppressWarnings(as.numeric(zip3)))]
dt[, zip3 := as.numeric(zip3)]

## count total per zip3
dt[, n_zip3 := .N, by = zip3]

## compute proportion of own origin in zip3
dt[, n_own_origin_zip3 := .N, by = .(zip3, origin)]
dt[, origin_prop := n_own_origin_zip3 / n_zip3]

## hiding indicator (hiding + pre_hidden)
dt[, hiding := as.integer(change_type %in% c("ethnicity_hiding", "pre_hidden"))]

## pooled model
cat("--- Pooled model: hiding ~ origin + origin_prop ---\n")
dt[, origin_fac := relevel(factor(origin), ref = "Netherlands")]
m1 <- lm(hiding ~ origin_fac, data = dt)
m2 <- lm(hiding ~ origin_fac + origin_prop, data = dt)

cat(sprintf("%-30s %8s %8s %8s\n", "Term", "Estimate", "SE", "p"))
cat(strrep("-", 60), "\n")
cf <- coef(summary(m2))
for (v in c("(Intercept)", "origin_prop")) {
    i <- which(rownames(cf) == v)
    cat(sprintf("%-30s %8.4f %8.4f %8.4f\n", v, cf[i,1], cf[i,2], cf[i,4]))
}

## origin-specific models
cat("\n--- Origin-specific: hiding ~ origin_prop ---\n")
cat(sprintf("%-15s %6s %10s %8s %8s\n", "Origin", "N", "Coef", "SE", "p"))
cat(strrep("-", 55), "\n")
for (org in sort(unique(dt$origin))) {
    sub <- dt[origin == org]
    if (nrow(sub) < 100) next
    m <- lm(hiding ~ origin_prop, data = sub)
    cf <- coef(summary(m))
    if (nrow(cf) >= 2) {
        cat(sprintf("%-15s %6d %10.4f %8.4f %8.4f\n",
                    org, nrow(sub), cf[2,1], cf[2,2], cf[2,4]))
    }
}

## ============================================================
## (B) Time trends
## ============================================================
cat("\n\n=== TIME TRENDS ===\n\n")

## hiding rate by year_first_application
cat("--- Pooled: hiding ~ origin + year_first_application ---\n")
m_time <- lm(hiding ~ origin_fac + year_first_application, data = dt)
cf <- coef(summary(m_time))
i <- which(rownames(cf) == "year_first_application")
cat(sprintf("year_first_application: coef = %.5f, SE = %.5f, p = %.4f\n",
            cf[i,1], cf[i,2], cf[i,4]))
cat(sprintf("  (%.3f pp per decade)\n\n", cf[i,1] * 10 * 100))

## with origin interaction
cat("--- Interaction: hiding ~ origin * year_first_application ---\n")
m_time_int <- lm(hiding ~ origin_fac * year_first_application, data = dt)
cf <- coef(summary(m_time_int))
time_rows <- grep("year_first_application", rownames(cf))
cat(sprintf("%-45s %10s %8s %8s\n", "Term", "Coef", "SE", "p"))
cat(strrep("-", 75), "\n")
for (i in time_rows) {
    cat(sprintf("%-45s %10.5f %8.5f %8.4f\n",
                rownames(cf)[i], cf[i,1], cf[i,2], cf[i,4]))
}

## retaining rate trends
cat("\n--- Pooled: retaining ~ origin + year_first_application ---\n")
dt[, retaining := as.integer(change_type == "ethnicity_retaining")]
m_ret <- lm(retaining ~ origin_fac + year_first_application, data = dt)
cf <- coef(summary(m_ret))
i <- which(rownames(cf) == "year_first_application")
cat(sprintf("year_first_application: coef = %.5f, SE = %.5f, p = %.4f\n",
            cf[i,1], cf[i,2], cf[i,4]))
cat(sprintf("  (%.3f pp per decade)\n\n", cf[i,1] * 10 * 100))

## any mismatch trends
cat("--- Pooled: mismatch ~ origin + year_first_application ---\n")
m_mis <- lm(mismatch ~ origin_fac + year_first_application, data = dt)
cf <- coef(summary(m_mis))
i <- which(rownames(cf) == "year_first_application")
cat(sprintf("year_first_application: coef = %.5f, SE = %.5f, p = %.4f\n",
            cf[i,1], cf[i,2], cf[i,4]))
cat(sprintf("  (%.3f pp per decade)\n", cf[i,1] * 10 * 100))

## ============================================================
## (C) Time trend figure — two panels: raw and adjusted
## ============================================================
cat("\n=== TIME TREND FIGURE ===\n")

dt[, year_bin := floor(year_first_application / 5) * 5]

## --- Panel 1: raw (unadjusted) ---
trend_raw <- dt[, .(hiding_rate = 100 * mean(hiding),
                    se = 100 * sd(hiding) / sqrt(.N),
                    N = .N),
                by = year_bin][order(year_bin)]
trend_raw[, lo := hiding_rate - 1.96 * se]
trend_raw[, hi := hiding_rate + 1.96 * se]

## --- DJN (Distinctively Jewish Names) indicator ---
## Sheskin (1998), 36 names, as used by Chiswick
djn_names <- c("BERMAN", "CAPLAN", "COHEN", "EPSTEIN", "FELDMAN",
               "FREEDMAN", "FRIEDMAN", "GOLDBERG", "GOLDMAN", "GOLDSTEIN",
               "GOODMAN", "GREENBERG", "GROSS", "GROSSMAN", "JACOBS",
               "JAFFE", "KAHN", "KAPLAN", "KATZ", "KOHN",
               "LEVIN", "LEVINE", "LEVINSON", "LEVY", "LIEBERMAN",
               "ROSEN", "ROSENBERG", "ROSENTHAL", "RUBIN", "SCHWARTZ",
               "SHAPIRO", "SIEGEL", "SILVERMAN", "STERN", "WEINSTEIN",
               "WEISS")
dt[, djn := as.integer(father_lname %in% djn_names)]
cat(sprintf("DJN fathers: %d / %d (%.1f%%)\n",
            sum(dt$djn), nrow(dt), 100 * mean(dt$djn)))
cat("DJN by origin:\n")
print(dt[, .(N = .N, n_djn = sum(djn), pct_djn = round(100 * mean(djn), 1)),
         by = origin][order(-pct_djn)])

## --- DJN share at origin × year_bin level ---
dt[, djn_share := mean(djn), by = .(origin, year_bin)]
cat("\nDJN share range:", round(range(dt$djn_share), 4), "\n")

## --- Panel 2: adjusted for origin + age + DJN share ---
grand_mean <- 100 * mean(dt$hiding)
m_adj <- lm(hiding ~ origin_fac + age_first_application + djn_share, data = dt)
cat("\nDJN share coefficient in hiding regression:\n")
cf_djn <- coef(summary(m_adj))
i_djn <- which(rownames(cf_djn) == "djn_share")
cat(sprintf("  djn_share: coef = %.4f, SE = %.4f, p = %.4f\n",
            cf_djn[i_djn, 1], cf_djn[i_djn, 2], cf_djn[i_djn, 4]))

dt[, hiding_resid := residuals(m_adj)]
trend_adj <- dt[, .(hiding_rate = grand_mean + 100 * mean(hiding_resid),
                    se = 100 * sd(hiding_resid) / sqrt(.N),
                    N = .N),
                by = year_bin][order(year_bin)]
trend_adj[, lo := hiding_rate - 1.96 * se]
trend_adj[, hi := hiding_rate + 1.96 * se]

## common y-axis limits
ylim <- c(0, max(c(trend_raw$hi, trend_adj$hi)) * 1.2)

## interval labels (e.g., 1935 → "1936-40")
make_interval_label <- function(yr) {
    sprintf("%d-%02d", yr + 1, (yr + 5) %% 100)
}

## helper to draw ribbon + line
plot_trend <- function(tr, main_title) {
    xpos <- seq_along(tr$year_bin)
    plot(NA, xlim = range(xpos), ylim = ylim,
         xlab = "Year of first SS-5 application",
         ylab = "English changers rate (%)",
         main = main_title, xaxt = "n")
    axis(1, at = xpos, labels = make_interval_label(tr$year_bin), cex.axis = 0.8)
    polygon(c(xpos, rev(xpos)),
            c(tr$lo, rev(tr$hi)),
            col = adjustcolor("steelblue", 0.25), border = NA)
    lines(xpos, tr$hiding_rate, type = "b", pch = 16, lwd = 2)
    text(xpos, tr$hiding_rate,
         labels = sprintf("N=%dk", round(tr$N/1000)),
         pos = 3, cex = 0.7)
}

pdf("figures/many_countries_time_trend.pdf", width = 12, height = 5)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
plot_trend(trend_raw, "Unadjusted")
plot_trend(trend_adj, "Adjusted for origin + age + DJN share")
dev.off()
cat("Wrote many_countries_time_trend.pdf\n")

## ============================================================
## (D) DJN share by decade and origin (descriptive)
## ============================================================
cat("\n=== DJN BY DECADE AND ORIGIN ===\n")

## only origins with meaningful DJN presence
djn_origins <- c("Poland", "Russia", "Hungary", "Austria", "Germany", "Egypt")

djn_trend <- dt[origin %in% djn_origins,
                .(pct_djn = 100 * mean(djn), N = .N),
                by = .(origin, year_bin)][order(origin, year_bin)]

## also print the table
cat("\nDJN % by origin and period:\n")
print(dcast(djn_trend, origin ~ year_bin, value.var = "pct_djn"))

## colors for origins
origin_cols <- c(Poland = "#E41A1C", Russia = "#377EB8", Hungary = "#4DAF4A",
                 Austria = "#984EA3", Germany = "#FF7F00", Egypt = "#A65628")

pdf("figures/djn_by_decade.pdf", width = 8, height = 5)
par(mar = c(5, 4, 3, 8), xpd = TRUE)

xpos <- sort(unique(djn_trend$year_bin))
xlabs <- make_interval_label(xpos)
xi <- seq_along(xpos)

plot(NA, xlim = range(xi), ylim = c(0, max(djn_trend$pct_djn) * 1.2),
     xlab = "Year of first SS-5 application",
     ylab = "% with DJN father surname",
     main = "Distinctively Jewish Names by origin over time",
     xaxt = "n")
axis(1, at = xi, labels = xlabs, cex.axis = 0.8)

for (org in djn_origins) {
    sub <- djn_trend[origin == org]
    idx <- match(sub$year_bin, xpos)
    lines(idx, sub$pct_djn, type = "b", pch = 16, lwd = 2,
          col = origin_cols[org])
}

legend("topright", inset = c(-0.22, 0),
       legend = djn_origins, col = origin_cols[djn_origins],
       lwd = 2, pch = 16, cex = 0.8, bty = "n")

dev.off()
cat("Wrote djn_by_decade.pdf\n")

## ============================================================
## (E) Stacked bar time trend — multinomial adjusted
## ============================================================
cat("\n=== STACKED BAR TIME TREND (MULTINOMIAL) ===\n")

library(nnet)

## 4-category outcome
dt[, outcome := factor(change_type,
     levels = c("no_change", "ethnicity_retaining", "pre_hidden", "ethnicity_hiding"))]

## year_bin as factor
dt[, year_bin_fac := factor(year_bin)]

## --- Panel 1: unadjusted (just raw proportions by period) ---
raw_props <- dt[, .N, by = .(year_bin, outcome)]
raw_totals <- dt[, .(total = .N), by = year_bin]
raw_props <- merge(raw_props, raw_totals, by = "year_bin")
raw_props[, pct := 100 * N / total]

## --- Panel 2: multinomial adjusted ---
cat("Fitting multinomial model (may take a moment)...\n")
mn <- multinom(outcome ~ year_bin_fac + origin_fac + age_first_application + djn_share,
               data = dt, trace = FALSE, maxit = 300)
cat("Multinomial model fitted.\n")

## Predicted probabilities for each person, varying only year_bin
## For each period, set everyone's year_bin to that period, predict, average
periods <- sort(unique(dt$year_bin))
adj_list <- list()

for (yr in periods) {
    newdata <- copy(dt)
    newdata[, year_bin_fac := factor(yr, levels = levels(dt$year_bin_fac))]
    pred <- predict(mn, newdata = newdata, type = "probs")
    avg_probs <- 100 * colMeans(pred)
    adj_list[[as.character(yr)]] <- data.table(
        year_bin = yr,
        outcome = names(avg_probs),
        pct = as.numeric(avg_probs)
    )
}
adj_props <- rbindlist(adj_list)

## N per period for labels
n_per_period <- dt[, .(N = .N), by = year_bin][order(year_bin)]

## --- Plotting helper ---
plot_stacked_bar <- function(props_dt, n_dt, main_title) {
    cats <- c("no_change", "ethnicity_retaining", "pre_hidden", "ethnicity_hiding")
    cat_labels <- c("Ethnic keepers", "Ethnic changers",
                    "English (pre)changers", "English changers")
    cat_cols <- c("#2D6A2E", "#5CB85C", "#F0AD4E", "#D9534F")

    periods <- sort(unique(props_dt$year_bin))
    n_periods <- length(periods)

    ## build matrix: rows = categories, cols = periods
    mat <- matrix(0, nrow = length(cats), ncol = n_periods)
    for (j in seq_along(periods)) {
        for (i in seq_along(cats)) {
            val <- props_dt[year_bin == periods[j] & outcome == cats[i], pct]
            if (length(val) == 1) mat[i, j] <- val
        }
    }
    colnames(mat) <- sprintf("%d-%02d", periods + 1, (periods + 5) %% 100)

    bp <- barplot(mat, col = cat_cols, border = NA,
                  main = main_title,
                  ylab = "Percent of immigrants",
                  ylim = c(0, 105), las = 1)
    mtext("Year of first SS-5 application", side = 1, line = 3)

    ## N labels above bars
    n_vals <- n_dt[match(periods, n_dt$year_bin), N]
    text(bp, 102, labels = sprintf("N=%dk", round(n_vals / 1000)),
         cex = 0.65)

    ## legend
    legend("bottomleft", legend = rev(cat_labels), fill = rev(cat_cols),
           border = NA, cex = 0.7, bty = "n")
}

pdf("figures/many_countries_time_trend_bar.pdf", width = 12, height = 5.5)
par(mfrow = c(1, 2), mar = c(5, 4, 3, 1))
plot_stacked_bar(raw_props, n_per_period, "Unadjusted")
plot_stacked_bar(adj_props, n_per_period, "Adjusted (multinomial)")
dev.off()
cat("Wrote many_countries_time_trend_bar.pdf\n")
