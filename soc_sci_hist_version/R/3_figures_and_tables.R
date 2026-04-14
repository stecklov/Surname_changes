## 3_figures_and_tables.R
## Figure 1: horizontal bar chart (7 Euro origins, 3 categories, 1.5x adjusted)
## Figure 2: time trends (multi-panel: raw, multinomial-adjusted, DJN)
##
## Input:  data/classified.csv (from 2_name_classification.R)
## Output: figures/fig1_bar.pdf, figures/fig2_time_trends.pdf

sink("R/3_figures_and_tables.logfile", split = TRUE)
on.exit(sink())

library(data.table)
library(nnet)

dt <- fread("data/classified.csv")

## Euro origins only for main figures
euro_origins <- c("Italy", "Greece", "Germany", "Poland",
                  "Hungary", "Austria", "Russia")
dt <- dt[origin %in% euro_origins & !is.na(change_type)]

## ============================================================
## 1.5x adjustment: inflate English changers to account for
## hidden changers (pre-changers). Main text uses uniform 1.5x.
## ============================================================

## Compute raw rates
tab <- dt[, .(
    N = .N,
    pct_retaining = 100 * mean(change_type == "ethnicity_retaining"),
    pct_hiding_raw = 100 * mean(change_type == "ethnicity_hiding"),
    pct_prehidden  = 100 * mean(change_type == "pre_hidden")
), by = origin]

## Adjusted English-changer rate = raw hiding rate * 1.5
tab[, pct_hiding_adj := pct_hiding_raw * 1.5]

## Non-changers = remainder
tab[, pct_nonchangers := 100 - pct_retaining - pct_hiding_adj]

## Sort by adjusted hiding rate (ascending for horizontal bars)
tab <- tab[order(pct_hiding_adj)]

cat("\n=== Figure 1 data (1.5x adjusted) ===\n")
cat(sprintf("%-12s %7s %12s %12s %12s\n",
            "Origin", "N", "Non-changer%", "Eth-chg%", "Eng-chg%"))
cat(strrep("-", 55), "\n")
for (i in seq_len(nrow(tab))) {
    cat(sprintf("%-12s %7d %11.1f%% %11.1f%% %11.1f%%\n",
                tab[i, origin], tab[i, N],
                tab[i, pct_nonchangers],
                tab[i, pct_retaining],
                tab[i, pct_hiding_adj]))
}

## ============================================================
## FIGURE 1: Horizontal stacked bar chart
## ============================================================

col_nonchg  <- "#2C6B3F"  # dark green — non-changers
col_ethnic  <- "#5BA87A"  # light green — ethnic changers
col_english <- "#C0392B"  # red — English changers (adjusted)

mat <- as.matrix(tab[, .(pct_nonchangers, pct_retaining, pct_hiding_adj)])
rownames(mat) <- tab$origin

pdf("figures/fig1_bar.pdf", width = 9, height = 2.5 + 0.28 * nrow(mat))
par(mar = c(4, 11, 4, 6), mgp = c(2.5, 0.7, 0))
bp <- barplot(t(mat), horiz = TRUE,
              col = c(col_nonchg, col_ethnic, col_english),
              las = 1, border = NA,
              xlab = "Percent of immigrants",
              xlim = c(0, 108),
              names.arg = rownames(mat),
              cex.names = 0.85)

## Annotate adjusted English-changer % on right
eng_lab <- sprintf("%.1f%%", tab$pct_hiding_adj)
mtext(eng_lab, side = 4, at = bp, las = 1,
      line = 0.4, col = col_english, cex = 0.7, font = 2)

## N labels
n_lab <- sprintf("n=%s", formatC(tab$N, format = "d", big.mark = ","))
mtext(n_lab, side = 2, at = bp, las = 1,
      line = 9, col = "grey40", cex = 0.6, adj = 1)

legend(x = 0, y = max(bp) + 2.2, xpd = TRUE,
       legend = c("Non-changers", "Ethnic changers",
                  "English changers (1.5x adjusted)"),
       fill = c(col_nonchg, col_ethnic, col_english),
       border = NA, horiz = TRUE, bty = "n", cex = 0.7)

title("Last name changes among immigrants to the U.S., 1936-1970",
      cex.main = 0.95, line = 3.2)
dev.off()
cat("Wrote figures/fig1_bar.pdf\n")

## ============================================================
## FIGURE 2: Time trends (multi-panel)
## ============================================================

## 5-year bins
dt[, year_bin := floor(year_first_application / 5) * 5]
cls <- dt[year_bin <= 1965]  # drop 1970+ (thin)
dt[, year_bin_fac := factor(year_bin)]
dt[, origin_fac := relevel(factor(origin), ref = "Italy")]

## DJN: use djn column from classified.csv (built in script 2)
dt[, djn_share := mean(djn), by = .(origin, year_bin)]

## 3-category outcome for figures (combining pre_hidden into hiding)
dt[, outcome3 := change_type]
dt[outcome3 == "pre_hidden", outcome3 := "ethnicity_hiding"]
dt[, outcome3 := factor(outcome3,
     levels = c("no_change", "ethnicity_retaining", "ethnicity_hiding"))]

## Period labels
make_label <- function(yr) paste0(yr + 1, "-", sprintf("%02d", (yr + 5) %% 100))
periods <- sort(unique(cls$year_bin))

## --- Panel A: Raw proportions ---
raw <- dt[, .(
    nonchg = 100 * mean(outcome3 == "no_change"),
    ethnic = 100 * mean(outcome3 == "ethnicity_retaining"),
    english_raw = 100 * mean(outcome3 == "ethnicity_hiding")
), by = year_bin][order(year_bin)]
## Apply 1.5x adjustment to English changers
raw[, english := english_raw * 1.5]
raw[, nonchg := 100 - ethnic - english]

## --- Panel B: Multinomial adjusted ---
cat("Fitting multinomial model...\n")
mn <- multinom(outcome3 ~ year_bin_fac + origin_fac + age_first_application + djn_share,
               data = cls, trace = FALSE, maxit = 300)
cat("Done.\n")

adj_list <- list()
for (yr in periods) {
    nd <- copy(cls)
    nd[, year_bin_fac := factor(yr, levels = levels(cls$year_bin_fac))]
    pred <- predict(mn, newdata = nd, type = "probs")
    avg <- 100 * colMeans(pred)
    adj_list[[as.character(yr)]] <- data.table(
        year_bin = yr,
        nonchg = avg["no_change"],
        ethnic = avg["ethnicity_retaining"],
        english_raw = avg["ethnicity_hiding"])
}
adj <- rbindlist(adj_list)
adj[, english := english_raw * 1.5]
adj[, nonchg := 100 - ethnic - english]

## --- Panel C: DJN holders only (raw, 1.5x adjusted) ---
djn_dt <- dt[djn == TRUE]
djn_raw <- djn_dt[, .(
    nonchg = 100 * mean(outcome3 == "no_change"),
    ethnic = 100 * mean(outcome3 == "ethnicity_retaining"),
    english_raw = 100 * mean(outcome3 == "ethnicity_hiding"),
    N = .N
), by = year_bin][order(year_bin)]
djn_raw[, english := english_raw * 1.5]
djn_raw[, nonchg := 100 - ethnic - english]

## N per period (all origins)
n_all <- dt[, .(N = .N), by = year_bin][order(year_bin)]
n_djn <- djn_dt[, .(N = .N), by = year_bin][order(year_bin)]

## --- Plotting helper ---
plot_stacked <- function(pdata, n_dt, main_title, show_n = TRUE) {
    cats <- c("nonchg", "ethnic", "english")
    cat_cols <- c(col_nonchg, col_ethnic, col_english)

    n_p <- nrow(pdata)
    mat <- t(as.matrix(pdata[, ..cats]))
    colnames(mat) <- make_label(pdata$year_bin)

    bp <- barplot(mat, col = cat_cols, border = NA,
                  main = main_title, ylab = "Percent",
                  ylim = c(0, 108), las = 1, cex.names = 0.75)

    if (show_n) {
        n_vals <- n_dt[match(pdata$year_bin, n_dt$year_bin), N]
        n_labels <- ifelse(n_vals >= 1000,
                           sprintf("n=%dk", round(n_vals / 1000)),
                           sprintf("n=%d", n_vals))
        text(bp, 104, labels = n_labels, cex = 0.55, col = "grey40")
    }
}

## --- Draw 2x2 layout (3 panels used, 4th blank or legend) ---
pdf("figures/fig2_time_trends.pdf", width = 12, height = 9)
par(mfrow = c(2, 2), mar = c(5, 4, 3, 1))

plot_stacked(raw, n_all, "(a) All origins -- unadjusted")
mtext("Year of first SS-5 application", side = 1, line = 3, cex = 0.8)

plot_stacked(adj, n_all, "(b) All origins -- adjusted (multinomial)")
mtext("Year of first SS-5 application", side = 1, line = 3, cex = 0.8)

plot_stacked(djn_raw, n_djn, "(c) DJN holders only -- unadjusted")
mtext("Year of first SS-5 application", side = 1, line = 3, cex = 0.8)

## Panel (d): legend / blank
plot.new()
legend("center",
       legend = c("Non-changers", "Ethnic changers",
                  "English changers (1.5x adjusted)"),
       fill = c(col_nonchg, col_ethnic, col_english),
       border = NA, cex = 1.2, bty = "n")

dev.off()
cat("Wrote figures/fig2_time_trends.pdf\n")
