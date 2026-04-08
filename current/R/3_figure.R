## 3_figure.R
## Stacked bar chart for many_countries (12 origins, no Ireland)
## Netherlands included as Germanic-language control
## Reads many_countries_classified.csv from 2_process_many_names.R

library(data.table)

dt <- fread("data/many_countries_classified.csv")

## exclude Ireland (discussed in text only)
classify_origins <- dt[origin != "Ireland" & !is.na(origin), unique(origin)]
cls <- dt[origin %in% classify_origins]

## summary by origin
tab <- cls[, .(
    N = .N,
    pct_unchanged = 100 * mean(change_type == "no_change"),
    pct_prehidden = 100 * mean(change_type == "pre_hidden"),
    pct_retaining = 100 * mean(change_type == "ethnicity_retaining"),
    pct_hiding    = 100 * mean(change_type == "ethnicity_hiding"),
    pct_hiding_total = 100 * mean(change_type %in% c("ethnicity_hiding", "pre_hidden")),
    pct_changed   = 100 * mean(mismatch)
), by = origin][order(pct_hiding_total)]

## label Netherlands as control
tab[, label := origin]
tab[origin == "Netherlands", label := "Netherlands (control)"]

## colors
col_unchanged <- "#2C6B3F"   # dark green
col_retaining <- "#5BA87A"   # light green
col_prehidden <- "#E8A07A"   # light orange
col_hiding    <- "#C0392B"   # red

## stacked bar: unchanged | retaining | pre_hidden | hiding
mat <- as.matrix(tab[, .(pct_unchanged, pct_retaining, pct_prehidden, pct_hiding)])
rownames(mat) <- tab$label

n_origins <- nrow(mat)
pdf("figures/many_countries_bar.pdf", width = 9, height = 2.5 + 0.28 * n_origins)
par(mar = c(4, 12, 4, 5.5), mgp = c(2.5, 0.7, 0))
bp <- barplot(t(mat), horiz = TRUE,
              col = c(col_unchanged, col_retaining, col_prehidden, col_hiding),
              las = 1, border = NA,
              xlab = "Percent of immigrants",
              xlim = c(0, 108),
              names.arg = rownames(mat),
              cex.names = 0.78)

## raw mismatch rate as tick mark
points(tab$pct_changed, bp, pch = "|", cex = 0.8, col = "black")

## annotate hiding total % on right
hiding_lab <- sprintf("%.1f%%", tab$pct_hiding_total)
mtext(hiding_lab, side = 4, at = bp, las = 1,
      line = 0.4, col = col_hiding, cex = 0.7, font = 2)

## legend
legend(x = 0, y = max(bp) + 2.5, xpd = TRUE,
       legend = c("Ethnic keepers", "Ethnic changers",
                  "English (pre)changers", "English changers", "Raw mismatch rate"),
       fill = c(col_unchanged, col_retaining, col_prehidden, col_hiding, NA),
       border = NA, pch = c(NA, NA, NA, NA, 124),
       col = c(NA, NA, NA, NA, "black"),
       horiz = TRUE, bty = "n", cex = 0.68)

title("Last name changes among immigrants to the U.S., 1936-1970",
      cex.main = 0.95, line = 3.5)
dev.off()
cat("Wrote many_countries_bar.pdf\n")
