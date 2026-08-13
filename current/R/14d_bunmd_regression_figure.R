## 14d_bunmd_regression_figure.R
##
## Figure 3 of the main text: the regression estimates shown graphically
## rather than as a table.
##
## Input:   data/bunmd_regression_ready.csv
## Output:  figures/fig_bunmd_regression_v2.pdf (the published figure)
##          figures/fig_bunmd_regression.pdf    (earlier single-panel variant)
##
## Two panels:
##   (a) dot-and-whisker of origin effects (Italy reference)
##   (b) scenario / IQR effects for continuous + cohort variables
## All effects on pp scale; 95% CIs as thin bars, 50% as thick bars.

library(data.table)
library(fixest)
library(ggplot2)
library(patchwork)

dt <- fread("data/bunmd_regression_ready.csv")
dt[, origin := factor(origin,
     levels = c("Italy", "Greece", "Germany", "Poland", "Hungary",
                "Austria", "Russia", "Japan", "China", "Egypt", "Iran"))]
dt[, app_bin5 := factor(app_bin5,
     levels = c("1936-40", "1941-45", "1946-50", "1951-55",
                "1956-60", "1961-65", "1966-70"))]
dt[, age_decade := age_first_application / 10]

m <- feols(english_changer ~
             i(origin, ref = "Italy") +
             i(app_bin5, ref = "1936-40") +
             age_decade +
             father_lname_scrabble +
             own_share_pctl +
             zip_ben_pctl |
             census_division,
           cluster = ~zip3,
           data = dt)

co <- coef(m)
se <- se(m)

## ============================================================
## Panel A: origin effects (Italy = 0)
## ============================================================

origin_levels <- c("Italy", "Greece", "Germany", "Poland", "Hungary",
                   "Austria", "Russia", "Japan", "China", "Egypt", "Iran")

framework_group <- c(
    Italy = "reference",
    Greece = "European",  Germany = "European", Poland = "European",
    Hungary = "European", Austria = "European", Russia = "European",
    Egypt  = "European",  Iran    = "European",
    Japan  = "Asian (low p)", China = "Asian (low p)")

origin_rows <- data.table(
    origin = origin_levels,
    coef   = ifelse(origin_levels == "Italy", 0,
                    co[paste0("origin::", origin_levels)]),
    se     = ifelse(origin_levels == "Italy", NA_real_,
                    se[paste0("origin::", origin_levels)]))
origin_rows[, lo95 := coef - 1.96 * se]
origin_rows[, hi95 := coef + 1.96 * se]
origin_rows[, lo50 := coef - 0.674 * se]
origin_rows[, hi50 := coef + 0.674 * se]
origin_rows[, group := framework_group[origin]]

## Sort within European group by coef; keep Asian group together at bottom
origin_rows[, ord := fifelse(group == "Asian (low p)", -Inf,
                     fifelse(group == "reference", -1e6, coef))]
origin_rows <- origin_rows[order(ord)]
origin_rows[, origin := factor(origin, levels = origin)]

p_origin <- ggplot(origin_rows, aes(x = coef, y = origin, color = group)) +
    geom_vline(xintercept = 0, color = "grey60", linewidth = 0.3) +
    geom_errorbarh(aes(xmin = lo95, xmax = hi95), height = 0, linewidth = 0.4) +
    geom_errorbarh(aes(xmin = lo50, xmax = hi50), height = 0, linewidth = 1.2) +
    geom_point(size = 2) +
    scale_x_continuous(
        labels = function(x) sprintf("%+.1f", x * 100),
        name   = "Percentage-point difference from Italy") +
    scale_color_manual(values = c("reference" = "grey30",
                                   "European" = "#2C6B3F",
                                   "Asian (low p)" = "#C0392B"),
                        name = NULL) +
    labs(title = "(A) Origin effects",
         subtitle = "Net of age, cohort, geography, name features",
         y = NULL) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "bottom",
          plot.title = element_text(face = "bold"),
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank())

## ============================================================
## Panel B: scenario / IQR effects for continuous + cohort
## ============================================================

scrabble_q <- quantile(dt$father_lname_scrabble, c(0.25, 0.75), na.rm = TRUE)
scrabble_iqr <- as.numeric(scrabble_q[2] - scrabble_q[1])

scenarios <- data.table(
    name = c(
        sprintf("Scrabble score (Q1=%g \u2192 Q3=%g)", scrabble_q[1], scrabble_q[2]),
        "Co-ethnic share (25 \u2192 75 %-ile)",
        "Zip benefit (25 \u2192 75 %-ile)",
        "Cohort (1936\u201340 \u2192 1966\u201370)",
        "Age at SS-5 (20 \u2192 30 yrs)"),
    group = c("c (cost)", "B (belonging)", "w\u2032\u2212w (payoff)",
              "cohort", "controls"),
    coef = c(
        co["father_lname_scrabble"] * scrabble_iqr,
        co["own_share_pctl"]        * 0.50,
        co["zip_ben_pctl"]          * 0.50,
        co["app_bin5::1966-70"],
        co["age_decade"]),
    se = c(
        se["father_lname_scrabble"] * scrabble_iqr,
        se["own_share_pctl"]        * 0.50,
        se["zip_ben_pctl"]          * 0.50,
        se["app_bin5::1966-70"],
        se["age_decade"]))
scenarios[, lo95 := coef - 1.96 * se]
scenarios[, hi95 := coef + 1.96 * se]
scenarios[, lo50 := coef - 0.674 * se]
scenarios[, hi50 := coef + 0.674 * se]
scenarios[, name := factor(name, levels = rev(name))]  # top-to-bottom as listed

## Label each row with its framework term in parentheses in the y-axis text
scenarios[, name := c(
    sprintf("Scrabble score  (c)\nQ1=%g \u2192 Q3=%g", scrabble_q[1], scrabble_q[2]),
    "Co-ethnic share  (B)\n25 \u2192 75 %-ile",
    "Zip benefit  (w\u2032\u2212w)\n25 \u2192 75 %-ile",
    "Cohort\n1936\u201340 \u2192 1966\u201370",
    "Age at SS-5\n20 \u2192 30 yrs")]
scenarios[, name := factor(name, levels = rev(name))]

p_scenario <- ggplot(scenarios, aes(x = coef, y = name, color = group)) +
    geom_vline(xintercept = 0, color = "grey60", linewidth = 0.3) +
    geom_errorbarh(aes(xmin = lo95, xmax = hi95), height = 0, linewidth = 0.4) +
    geom_errorbarh(aes(xmin = lo50, xmax = hi50), height = 0, linewidth = 1.2) +
    geom_point(size = 2) +
    scale_x_continuous(
        labels = function(x) sprintf("%+.1f", x * 100),
        name   = "Percentage-point change in English-changer rate") +
    scale_color_manual(values = c(
        "c (cost)"                              = "#8E44AD",
        "B (belonging)"                         = "#2980B9",
        "w\u2032\u2212w (payoff)"        = "#D35400",
        "cohort"                                = "grey40",
        "controls"                              = "grey70"),
        guide = "none") +
    labs(title = "(B) Scenario effects",
         subtitle = "Interquartile / endpoint changes, other vars held fixed",
         y = NULL) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "none",
          plot.title = element_text(face = "bold"),
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank(),
          axis.text.y = element_text(lineheight = 0.9))

## Separate x-axis limits so each panel uses its space efficiently.
xlim_origin   <- c(-0.01, max(origin_rows$hi95, na.rm = TRUE))
xlim_scenario <- c(-0.01, 0.025)
p_origin   <- p_origin   + coord_cartesian(xlim = xlim_origin)
p_scenario <- p_scenario + coord_cartesian(xlim = xlim_scenario)

fig <- p_origin + p_scenario + plot_layout(widths = c(1, 1.15))

dir.create("figures", showWarnings = FALSE)
ggsave("figures/fig_bunmd_regression.pdf", fig,
       width = 9, height = 4.5, device = cairo_pdf)

cat("Wrote figures/fig_bunmd_regression.pdf\n")
cat(sprintf("Scrabble Q1=%g, Q3=%g, IQR=%g; IQR effect = %.3f pp\n",
            scrabble_q[1], scrabble_q[2], scrabble_iqr,
            100 * scenarios[1, coef]))

## ============================================================
## Version 2: drop cohort and age (framework-only scenario panel)
## ============================================================

scenarios_v2 <- scenarios[!grepl("Cohort|Age at SS-5", name)]
scenarios_v2[, name := factor(as.character(name),
                              levels = rev(as.character(name)))]

p_scenario_v2 <- ggplot(scenarios_v2, aes(x = coef, y = name, color = group)) +
    geom_vline(xintercept = 0, color = "grey60", linewidth = 0.3) +
    geom_errorbarh(aes(xmin = lo95, xmax = hi95), height = 0, linewidth = 0.4) +
    geom_errorbarh(aes(xmin = lo50, xmax = hi50), height = 0, linewidth = 1.2) +
    geom_point(size = 2) +
    scale_x_continuous(
        labels = function(x) sprintf("%+.1f", x * 100),
        name   = "Percentage-point change in English-changer rate") +
    scale_color_manual(values = c(
        "c (cost)"                       = "#8E44AD",
        "B (belonging)"                  = "#2980B9",
        "w\u2032\u2212w (payoff)" = "#D35400"),
        guide = "none") +
    labs(title = "(B) Scenario effects",
         subtitle = "Interquartile changes, other vars held fixed",
         y = NULL) +
    coord_cartesian(xlim = xlim_scenario) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "none",
          plot.title = element_text(face = "bold"),
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank(),
          axis.text.y = element_text(lineheight = 0.9))

fig_v2 <- p_origin + p_scenario_v2 + plot_layout(widths = c(1, 1.15))

ggsave("figures/fig_bunmd_regression_v2.pdf", fig_v2,
       width = 9, height = 4.5, device = cairo_pdf)

cat("Wrote figures/fig_bunmd_regression_v2.pdf\n")
