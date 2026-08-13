## 10d_method_comparison_scatter.R
## Scatter of the two independent justifications for the uniform 1.5x
## unobserved-changer multiplier, by origin:
##   x = age-at-immigration method  -> implied multiplier 1/(1-c),
##       c = share arriving before age 16          (data/age_at_immigration.csv)
##   y = ROSS-ratio method          -> implied multiplier 1 + RATIO_adj,
##       RATIO_adj = maternal-adjusted ratio        (data/ross_ratios.csv)
## Both are computed on the 7 European origins the ROSS lists cover.
## Question: are low estimates from one method low in the other?

library(data.table)

ross <- fread("data/ross_ratios.csv")
age  <- fread("data/age_at_immigration.csv")

## implied multipliers
ross[, mult_ross := 1 + ratio_adj]
age[,  mult_age  := 1 / (1 - pct_u16 / 100)]

d <- merge(ross[, .(origin, mult_ross, ratio_adj)],
           age[,  .(origin, mult_age, pct_u16)],
           by = "origin")
setorder(d, origin)

cat("\n=== Implied 1.5x multipliers by origin ===\n")
print(d[, .(origin,
            age_pct_u16 = round(pct_u16, 1),
            mult_age    = round(mult_age, 3),
            ross_ratio  = round(ratio_adj, 3),
            mult_ross   = round(mult_ross, 3))])

r_pear <- cor(d$mult_age, d$mult_ross, method = "pearson")
r_spear <- cor(d$mult_age, d$mult_ross, method = "spearman")
cat(sprintf("\nPearson  r = %.2f\nSpearman r = %.2f  (n = %d origins)\n",
            r_pear, r_spear, nrow(d)))

## ---- plot ----
pdf("figures/method_comparison_scatter.pdf", width = 6.5, height = 6)
par(mar = c(4.5, 4.5, 3, 1.5))

xlim <- c(1.28, 1.66)
ylim <- c(1.00, 1.60)

plot(d$mult_age, d$mult_ross, type = "n",
     xlim = xlim, ylim = ylim,
     xlab = "Age-at-immigration method:  implied multiplier  1/(1 - c)",
     ylab = "ROSS-ratio method:  implied multiplier  1 + RATIO (adj.)",
     main = "Two justifications for the 1.5x adjustment, by origin")

## reference: uniform 1.5x used in the main text
abline(h = 1.5, lty = 3, col = "grey60")
abline(v = 1.5, lty = 3, col = "grey60")
## 45-degree agreement line
abline(0, 1, lty = 2, col = "grey75")
text(xlim[2], 1.5, "1.5x", pos = 3, col = "grey50", cex = 0.8, offset = 0.2)

points(d$mult_age, d$mult_ross, pch = 19, col = "#2c6fbb", cex = 1.4)

## per-origin label positions chosen to avoid collisions
pos_map <- c(Austria = 1, Germany = 2, Greece = 4, Hungary = 3,
             Italy = 1, Poland = 2, Russia = 2)
text(d$mult_age, d$mult_ross, labels = d$origin,
     pos = pos_map[d$origin], cex = 0.85, offset = 0.5)

legend("topleft", bty = "n", cex = 0.8,
       legend = c(sprintf("Pearson r = %.2f", r_pear),
                  sprintf("Spearman r = %.2f", r_spear)))

dev.off()
cat("\nWrote figures/method_comparison_scatter.pdf\n")
