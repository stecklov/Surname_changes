## 03_figure.R
## Stacked bar chart for many_countries (11 origins, no Ireland/Netherlands)
## 3-category scheme with 1.5x adjustment for English changers
## (adapted from soc_sci_hist_version/R/3_figures_and_tables.R)
##
## Input:  data/many_countries_classified.csv
## Output: figures/many_countries_bar.pdf

library(data.table)

dt <- fread("data/many_countries_classified.csv")

## exclude Ireland (discussed in text only) and Netherlands (dropped from analysis)
cls <- dt[!origin %in% c("Ireland", "Netherlands") & !is.na(change_type)]

## Compute raw rates
tab <- cls[, .(
    N = .N,
    pct_retaining  = 100 * mean(change_type == "ethnicity_retaining"),
    pct_hiding_raw = 100 * mean(change_type == "ethnicity_hiding"),
    pct_prehidden  = 100 * mean(change_type == "pre_hidden")
), by = origin]

## Adjusted English-changer rate = raw hiding rate * 1.5
tab[, pct_hiding_adj := pct_hiding_raw * 1.5]

## Non-changers = remainder
tab[, pct_nonchangers := 100 - pct_retaining - pct_hiding_adj]

## Sort by adjusted hiding rate (descending so highest retention is at top)
tab <- tab[order(-pct_hiding_adj)]

cat("\n=== Figure 1 data (1.5x adjusted) ===\n")
cat(sprintf("%-14s %7s %12s %12s %12s\n",
            "Origin", "N", "Non-changer%", "Eth-chg%", "Eng-chg%"))
cat(strrep("-", 60), "\n")
for (i in seq_len(nrow(tab))) {
    cat(sprintf("%-14s %7d %11.1f%% %11.1f%% %11.1f%%\n",
                tab[i, origin], tab[i, N],
                tab[i, pct_nonchangers],
                tab[i, pct_retaining],
                tab[i, pct_hiding_adj]))
}

## Colors (same palette as soc_sci_hist)
col_nonchg  <- "#2C6B3F"  # dark green — non-changers
col_ethnic  <- "#5BA87A"  # light green — ethnic changers
col_english <- "#C0392B"  # red — English changers (adjusted)

mat <- as.matrix(tab[, .(pct_nonchangers, pct_retaining, pct_hiding_adj)])
rownames(mat) <- tab$origin

## Format N as compact label: "54.0k", "1.8k", etc.
fmt_n <- ifelse(tab$N >= 1000,
                sprintf("%.1fk", tab$N / 1000),
                as.character(tab$N))
bar_labels <- paste0(tab$origin, "  (N=", fmt_n, ")")

n_origins <- nrow(mat)
pdf("figures/many_countries_bar.pdf", width = 9, height = 2.5 + 0.28 * n_origins)
par(mar = c(4, 11, 4, 6), mgp = c(2.5, 0.7, 0))
bp <- barplot(t(mat), horiz = TRUE,
              col = c(col_nonchg, col_ethnic, col_english),
              las = 1, border = NA,
              xlab = "Percent of immigrants",
              xlim = c(0, 108),
              names.arg = rep("", n_origins))

## Two-part y-axis labels: origin in black, sample size in grey
mtext(tab$origin, side = 2, at = bp, las = 1,
      line = 6, col = "black", cex = 0.9, adj = 0, font = 1)
n_part <- paste0("(", fmt_n, ")")
mtext(n_part, side = 2, at = bp, las = 1,
      line = 0.5, col = "grey40", cex = 0.68, adj = 1, font = 1)
## Column header "N" above the sample sizes
mtext("N", side = 2, at = max(bp) + 1.4, las = 1,
      line = 0.5, col = "grey40", cex = 0.68, adj = 1, font = 2)

## In-bar labels: non-changers (right-aligned at fixed x position)
nonchg_lab <- sprintf("%.1f%%", tab$pct_nonchangers)
text(50, bp, labels = nonchg_lab, cex = 0.6, col = "white", font = 2, adj = 1)

## In-bar labels: ethnic changers (centered in light green segment)
ethnic_x <- tab$pct_nonchangers + tab$pct_retaining / 2
ethnic_lab <- sprintf("%.1f%%", tab$pct_retaining)
## Only label if segment is wide enough to fit text
ethnic_show <- tab$pct_retaining >= 4
text(ethnic_x[ethnic_show], bp[ethnic_show],
     labels = ethnic_lab[ethnic_show], cex = 0.6, col = "white", font = 2)

## Annotate adjusted English-changer % on right
eng_lab <- sprintf("%.1f%%", tab$pct_hiding_adj)
mtext(eng_lab, side = 4, at = bp, las = 1,
      line = -0.3, col = col_english, cex = 0.7, font = 2)


legend(x = 0, y = max(bp) + 2.2, xpd = TRUE,
       legend = c("Non-changers", "Ethnic changers",
                  "English changers (1.5x adjusted)"),
       fill = c(col_nonchg, col_ethnic, col_english),
       border = NA, horiz = TRUE, bty = "n", cex = 0.68)

title("Last name changes among immigrants to the U.S., 1936-1970",
      cex.main = 0.95, line = 3.2)
dev.off()
cat("Wrote figures/many_countries_bar.pdf\n")
