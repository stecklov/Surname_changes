## fig2_time_trend_bar.R
## Stacked bar chart of name change categories over time
## Two panels: unadjusted and multinomial-adjusted

library(tinyplot)
library(data.table)
library(nnet)

dt <- fread("data/many_countries_classified.csv")
dt <- dt[origin != "Ireland" & change_type != "unclassified_change"]
dt[, origin_fac := relevel(factor(origin), ref = "Netherlands")]
dt[, year_bin := floor(year_first_application / 5) * 5]

## Drop 1971-75 (paper covers 1936-1970, and N=3k is thin)
dt <- dt[year_bin <= 1965]
dt[, year_bin_fac := factor(year_bin)]

## DJN indicator
djn_names <- c("BERMAN","CAPLAN","COHEN","EPSTEIN","FELDMAN",
               "FREEDMAN","FRIEDMAN","GOLDBERG","GOLDMAN","GOLDSTEIN",
               "GOODMAN","GREENBERG","GROSS","GROSSMAN","JACOBS",
               "JAFFE","KAHN","KAPLAN","KATZ","KOHN",
               "LEVIN","LEVINE","LEVINSON","LEVY","LIEBERMAN",
               "ROSEN","ROSENBERG","ROSENTHAL","RUBIN","SCHWARTZ",
               "SHAPIRO","SIEGEL","SILVERMAN","STERN","WEINSTEIN","WEISS")
dt[, djn := as.integer(father_lname %in% djn_names)]
dt[, djn_share := mean(djn), by = .(origin, year_bin)]

dt[, outcome := factor(change_type,
     levels = c("no_change", "ethnicity_retaining", "pre_hidden", "ethnicity_hiding"))]

## --- Raw proportions ---
raw <- dt[, .N, by = .(year_bin, outcome)]
raw_tot <- dt[, .(total = .N), by = year_bin]
raw <- merge(raw, raw_tot, by = "year_bin")
raw[, pct := 100 * N / total]

## Two-line period labels
make_label <- function(yr) {
    paste0(yr + 1, "\n-", sprintf("%02d", (yr + 5) %% 100))
}

## --- Multinomial adjusted ---
cat("Fitting multinomial model...\n")
mn <- multinom(outcome ~ year_bin_fac + origin_fac + age_first_application + djn_share,
               data = dt, trace = FALSE, maxit = 300)
cat("Done.\n")

periods <- sort(unique(dt$year_bin))
adj_list <- list()
for (yr in periods) {
    nd <- copy(dt)
    nd[, year_bin_fac := factor(yr, levels = levels(dt$year_bin_fac))]
    pred <- predict(mn, newdata = nd, type = "probs")
    avg <- 100 * colMeans(pred)
    adj_list[[as.character(yr)]] <- data.table(
        year_bin = yr, outcome = names(avg), pct = as.numeric(avg))
}
adj <- rbindlist(adj_list)

## Combine into one dataset with panel indicator
raw[, panel := "Unadjusted"]
adj[, panel := "Adjusted (multinomial)"]
both <- rbind(raw[, .(year_bin, outcome, pct, panel)],
              adj[, .(year_bin, outcome, pct, panel)])

both[, period := make_label(year_bin)]
both[, period := factor(period, levels = make_label(sort(unique(year_bin))))]
both[, panel := factor(panel, levels = c("Unadjusted", "Adjusted (multinomial)"))]

## Category labels
cat_map <- c(no_change = "Ethnic keepers",
             ethnicity_retaining = "Ethnic changers",
             pre_hidden = "English (pre)changers",
             ethnicity_hiding = "English changers")
both[, category := factor(cat_map[as.character(outcome)],
      levels = c("Ethnic keepers", "Ethnic changers",
                 "English (pre)changers", "English changers"))]

## Colors matching Figure 1
my_cols <- c("Ethnic keepers" = "#2D6A2E",
             "Ethnic changers" = "#5CB85C",
             "English (pre)changers" = "#F0AD4E",
             "English changers" = "#D9534F")

## --- Plot ---
pdf("figures/many_countries_time_trend_bar.pdf", width = 11, height = 5)
tinyplot(pct ~ period | category, facet = ~panel, data = both,
         type = "barplot", palette = my_cols, fill = "by",
         ylab = "Percent of immigrants",
         xlab = "Year of first SS-5 application",
         ylim = c(0, 100),
         legend = "right!",
         main = "Last name changes over time, 1936-1970",
         cex.axis = 0.75)
dev.off()
cat("Wrote figures/many_countries_time_trend_bar.pdf\n")
