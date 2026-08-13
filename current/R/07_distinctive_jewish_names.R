## 07_distinctive_jewish_names.R
## Stacked bar chart of name-change categories for DJN holders over time
## Uses same color scheme / category labels as main figures

library(data.table)

dt <- fread("data/many_countries_classified.csv")
dt <- dt[!origin %in% c("Ireland", "Netherlands") & change_type != "unclassified_change"]

## DJN list (36 names, per Chiswick 2009 / Sheskin 1998)
djn_names <- c("BERMAN", "CAPLAN", "COHEN", "EPSTEIN", "FELDMAN",
               "FREEDMAN", "FRIEDMAN", "GOLDBERG", "GOLDMAN", "GOLDSTEIN",
               "GOODMAN", "GREENBERG", "GROSS", "GROSSMAN", "JACOBS",
               "JAFFE", "KAHN", "KAPLAN", "KATZ", "KOHN",
               "LEVIN", "LEVINE", "LEVINSON", "LEVY", "LIEBERMAN",
               "ROSEN", "ROSENBERG", "ROSENTHAL", "RUBIN", "SCHWARTZ",
               "SHAPIRO", "SIEGEL", "SILVERMAN", "STERN", "WEINSTEIN",
               "WEISS")
dt[, djn := as.integer(father_lname %in% djn_names)]
djn_dt <- dt[djn == TRUE]

## 5-year bins, drop 1970 (N=14)
djn_dt[, year_bin := floor(year_first_application / 5) * 5]
djn_dt <- djn_dt[year_bin <= 1965]

## Compute proportions by period
djn_dt[, outcome := factor(change_type,
    levels = c("no_change", "ethnicity_retaining", "pre_hidden", "ethnicity_hiding"))]
tab <- djn_dt[, .N, by = .(year_bin, outcome)]
tot <- djn_dt[, .(total = .N), by = year_bin]
tab <- merge(tab, tot, by = "year_bin")
tab[, pct := 100 * N / total]

## Reshape to matrix for barplot (categories x periods)
mat <- dcast(tab, outcome ~ year_bin, value.var = "pct", fill = 0)
rn <- as.character(mat$outcome)
mat <- as.matrix(mat[, -1])
rownames(mat) <- rn

## Period labels
period_labels <- paste0(as.integer(colnames(mat)) + 1, "-",
                        sprintf("%02d", (as.integer(colnames(mat)) + 5) %% 100))

## Colors matching main figures
col_unchanged <- "#2C6B3F"   # dark green  — Ethnic keepers
col_retaining <- "#5BA87A"   # light green — Ethnic changers
col_prehidden <- "#E8A07A"   # light orange — English (pre)changers
col_hiding    <- "#C0392B"   # red         — English changers
my_cols <- c(no_change = col_unchanged, ethnicity_retaining = col_retaining,
             pre_hidden = col_prehidden, ethnicity_hiding = col_hiding)

## Sample sizes per period for axis annotation
ns <- tot[order(year_bin)]

## --- Plot ---
pdf("figures/djn_time_trend.pdf", width = 8, height = 5)
par(mar = c(5.5, 4.5, 3.5, 1), mgp = c(3, 0.7, 0))
bp <- barplot(mat[c("no_change", "ethnicity_retaining", "pre_hidden", "ethnicity_hiding"), ],
              col = my_cols[c("no_change", "ethnicity_retaining", "pre_hidden", "ethnicity_hiding")],
              border = NA, las = 1,
              ylab = "Percent of DJN immigrants",
              ylim = c(0, 105),
              names.arg = period_labels,
              cex.names = 0.8)
mtext("Year of first SS-5 application", side = 1, line = 4, cex = 0.9)

## N labels below bars
mtext(paste0("(n=", ns$total, ")"), side = 1, at = bp, line = 2, cex = 0.65, col = "grey40")

title("Name changes among Distinctive Jewish Name holders, 1936-1970",
      cex.main = 0.95, line = 2)

legend("topright",
       legend = c("Ethnic keepers", "Ethnic changers",
                  "English (pre)changers", "English changers"),
       fill = c(col_unchanged, col_retaining, col_prehidden, col_hiding),
       border = NA, bty = "n", cex = 0.8)

dev.off()
cat("Wrote figures/djn_time_trend.pdf\n")
