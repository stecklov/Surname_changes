## 03_main_analysis.R -- the figures and tables of the main paper.
##
## Reads   data/derived/classified_sample.csv
## Writes  output/figures/fig1_change_type_by_origin.pdf
##         output/figures/fig2_map_by_division.pdf
##         output/figures/fig3_regression.pdf
##         output/tables/tab_regression.tex
##         output/tables/numbers.tex          macros for the prose
##
## Everything here is descriptive or one regression. If a step feels
## complicated, it probably belongs in the SI instead.
##
## UNOBSERVED CHANGE. No applicant is labelled a concealed changer --
## change_type has three values and every one is an observed fact (02). The
## correction for changes made before the father's name was first recorded is a
## single constant, MULTIPLIER, applied to aggregate rates. It is set close to
## the highest origin-specific ROSS ratio (Germany, 1.55x) rather than the mean
## (~1.30x); see resubmission/response_to_editor.tex and 06_si_unobserved_change.R.
##
## The multiplier scales Figure 1 and Figure 2 alike, so the two report the same
## quantity. It never touches the regression: a ROSS ratio is a property of an
## origin, not of a person, so there is nothing to inflate on the left-hand side.

library(data.table)
library(fixest)
library(ggplot2)
library(patchwork)
library(usmap)
library(sf)
library(dplyr)

source("code/functions.R")   ## ORIGINS, division_of, DJN_NAMES

MULTIPLIER <- 1.5

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables",  recursive = TRUE, showWarnings = FALSE)

d <- fread("data/derived/classified_sample.csv")

## The outcome. An observed zero where father and son share a surname, so every
## applicant has a value and nobody leaves the sample.
d[, english_changer := as.integer(change_type == "english_changer")]

## Collect numbers quoted in the prose as we go, and write them out at the end
## as LaTeX macros. Every stale figure in the last draft was a hand-typed number
## the pipeline had since moved.
quoted <- list()
quote_number <- function(name, value) quoted[[name]] <<- value


## ============================================================
## Figure 1 -- change type by origin, stacked bars
## ============================================================
## Three segments summing to 100: non-changers, ethnic changers, and English
## changers with the multiplier applied. Non-changers are taken as the remainder
## so the bars close exactly.

fig1 <- d[, .(N              = .N,
              pct_ethnic     = 100 * mean(change_type == "ethnic_changer"),
              pct_english    = 100 * mean(english_changer) * MULTIPLIER),
          by = origin]
fig1[, pct_nonchanger := 100 - pct_ethnic - pct_english]
fig1 <- fig1[order(-pct_english)]

print(fig1[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 1) else x)])

COL_NONCHANGER <- "#2C6B3F"   # dark green
COL_ETHNIC     <- "#5BA87A"   # light green
COL_ENGLISH    <- "#C0392B"   # red

## barplot() stacks the ROWS of its matrix, so the segments have to be the rows
## and the origins the columns -- hence the transpose.
bars <- t(as.matrix(fig1[, .(pct_nonchanger, pct_ethnic, pct_english)]))
label_n <- ifelse(fig1$N >= 1000, sprintf("%.1fk", fig1$N / 1000),
                  as.character(fig1$N))

pdf("output/figures/fig1_change_type_by_origin.pdf",
    width = 9, height = 2.5 + 0.28 * nrow(fig1))
par(mar = c(4, 11, 4, 6), mgp = c(2.5, 0.7, 0))

at_y <- barplot(bars, horiz = TRUE, las = 1, border = NA,
                col = c(COL_NONCHANGER, COL_ETHNIC, COL_ENGLISH),
                xlab = "Percent of immigrants", xlim = c(0, 108),
                names.arg = rep("", ncol(bars)))

## Origin name and sample size as two separate left-margin labels, so the
## origin can be black and the N grey.
mtext(fig1$origin, side = 2, at = at_y, las = 1, line = 6, adj = 0, cex = 0.9)
mtext(paste0("(", label_n, ")"), side = 2, at = at_y, las = 1, line = 0.5,
      adj = 1, cex = 0.68, col = "grey40")
mtext("N", side = 2, at = max(at_y) + 1.4, las = 1, line = 0.5,
      adj = 1, cex = 0.68, col = "grey40", font = 2)

## Segment labels. The non-changer segment is always wide enough to hold text;
## the ethnic segment is not, so it is labelled only where it fits.
text(50, at_y, sprintf("%.1f%%", fig1$pct_nonchanger),
     cex = 0.6, col = "white", font = 2, adj = 1)
wide_enough <- fig1$pct_ethnic >= 4
text((fig1$pct_nonchanger + fig1$pct_ethnic / 2)[wide_enough], at_y[wide_enough],
     sprintf("%.1f%%", fig1$pct_ethnic[wide_enough]),
     cex = 0.6, col = "white", font = 2)

## The English-changer segment is too narrow for an inside label, so it goes in
## the right margin -- it is the number readers came for.
mtext(sprintf("%.1f%%", fig1$pct_english), side = 4, at = at_y, las = 1,
      line = -0.3, cex = 0.7, col = COL_ENGLISH, font = 2)

legend(x = 0, y = max(at_y) + 2.2, xpd = TRUE, horiz = TRUE, bty = "n",
       cex = 0.68, border = NA,
       legend = c("Non-changers", "Ethnic changers",
                  sprintf("English changers (%.1fx adjusted)", MULTIPLIER)),
       fill = c(COL_NONCHANGER, COL_ETHNIC, COL_ENGLISH))
title("Last name changes among immigrants to the U.S., 1936-1970",
      cex.main = 0.95, line = 3.2)
dev.off()
cat("Wrote output/figures/fig1_change_type_by_origin.pdf\n")


## ============================================================
## Figure 2 -- English-changing rate by census division, map
## ============================================================
## Same quantity as Figure 1's red segment, aggregated by division instead of
## origin. Because MULTIPLIER is one constant it rescales every division
## equally: it cannot reorder them, it only sets the level the labels print.

div_rate <- d[, .(N = .N, rate = 100 * mean(english_changer) * MULTIPLIER),
              by = census_division]
print(div_rate[order(-rate)])

## State polygons in the Albers projection that usmap returns. Contiguous
## states only -- the sample has no territories, and AK/HI wreck the layout.
states <- us_map(regions = "states",
                 exclude = c("AK", "HI", "PR", "GU", "VI", "AS"))

## us_map() calls its geometry column `geom`. Rename it up front so the code
## below can say `geometry` -- otherwise it only works by accident, because
## merge() on an sf object renames the column as a side effect.
names(states)[names(states) == "geom"] <- "geometry"
st_geometry(states) <- "geometry"

## us_map() gives one row per state and no division, so attach ours. `full` is
## its state-name column, matching socstate_string.
states$census_division <- division_of[states$full]
states$census_division[states$census_division == "Middle Atlantic"] <- "Mid-Atlantic"
states <- merge(states, div_rate[, .(census_division, rate)],
                by = "census_division", all.x = TRUE)

## Dissolve state borders within each division, leaving only division outlines.
division_outlines <- states |>
    group_by(census_division) |>
    summarise(geometry = st_union(geometry), .groups = "drop")

## One label per division, at its centroid.
labels <- merge(st_centroid(division_outlines), div_rate, by = "census_division")
label_xy <- st_coordinates(labels)
labels$x <- label_xy[, 1]
labels$y <- label_xy[, 2]

## Hand nudges in projected metres, to keep each label off its division's
## borders. Applied to centroids, so 0 means "the centroid is fine".
##
## New England is the awkward one. Its states are small and its centroid sits
## near the coast, so an inland label runs into a border whichever way it is
## pushed -- Maine is too narrow to hold four characters at its centroid, and
## west lands on the Vermont-Quebec line. It goes offshore instead, which needs
## the plot widened (see OCEAN_MARGIN below) or the label falls off the edge.
nudge <- data.table(
    census_division = c("New England", "Mid-Atlantic", "East North Central",
                        "West North Central", "South Atlantic",
                        "East South Central", "West South Central",
                        "Mountain", "Pacific"),
    dx = c( 250000, 0,       0, 0, 0,       0,       0,       0, -100000),
    dy = c(-100000, 0, -200000, 0, 0, -100000, -100000, 0,  200000))
labels <- merge(labels, nudge, by = "census_division", all.x = TRUE)
labels$x <- labels$x + labels$dx
labels$y <- labels$y + labels$dy

## Fill colour: linear interpolation of each division's rate onto a 256-step
## ramp, pale for low rates and dark red for high.
ramp <- colorRampPalette(c("#FFFFCC", "#FEB24C", "#F03B20", "#BD0026"))(256)
span <- range(states$rate, na.rm = TRUE)
states$fill <- ramp[round(255 * (states$rate - span[1]) / diff(span)) + 1]

## New England's label sits in the Atlantic, so the canvas has to reach past the
## coastline. Without this the label is drawn at x = 2,528,626 on a plot that
## ends at 2,523,581, and the "%" is cut off.
OCEAN_MARGIN <- 350000   # projected metres of sea room on the right
map_x <- st_bbox(states)[c("xmin", "xmax")] + c(0, OCEAN_MARGIN)

cairo_pdf("output/figures/fig2_map_by_division.pdf", width = 10, height = 6.5)
par(mar = c(1, 1, 1, 1))
plot(st_geometry(states), col = states$fill, border = "grey70", lwd = 0.3,
     xlim = map_x)
plot(st_geometry(division_outlines), add = TRUE, col = NA,
     border = "black", lwd = 2)
text(labels$x, labels$y, sprintf("%.1f%%", labels$rate), cex = 1.2, font = 2)
dev.off()
cat("Wrote output/figures/fig2_map_by_division.pdf\n")


## ============================================================
## The regression
## ============================================================
## A linear probability model on the OBSERVED English-changer indicator. Each
## covariate stands for one term of the framework:
##
##   zip benefit percentile    w' - w   material gain from passing
##   Japan / China dummies     low p    visible minorities
##   co-ethnic share pctl      B        value of belonging
##   father's Scrabble score   c        day-to-day cost of the old name

## Percentile-rank the ZIP benefit here rather than in 01, on the rows the model
## actually uses. own_share_percentile already exists from 01: it ranks
## neighbourhoods rather than people, so dropping rows does not move it.
d[!is.na(zip_ben),
  zip_ben_percentile := rank(zip_ben, ties.method = "average") / .N]

d[, age_decade := age_first_application / 10]
d[, origin := factor(origin, levels = ORIGINS)]

model <- feols(english_changer ~
                   i(origin, ref = "Italy") +
                   i(app_bin5, ref = "1936-40") +
                   age_decade +
                   father_lname_scrabble +
                   own_share_percentile +
                   zip_ben_percentile |
                   census_division,
               cluster = ~zip3, data = d)

cat("\n=== Main regression ===\n")
print(summary(model))

estimate <- coef(model)
std_err  <- se(model)


## ============================================================
## Figure 3 -- the regression, plotted
## ============================================================
## Panel A: one row per origin, as a difference from Italy. Panel B: what an
## interquartile move in each continuous covariate does. Both in percentage
## points, because a coefficient on a 0-1 indicator is not readable as-is.
##
## Two intervals per row: a thin 95% line and a thick 50% line. The thick bar
## shows where the estimate most likely sits without implying the thin one is a
## hard boundary.

## Italy is the reference, so it has an estimate of exactly 0 and no standard
## error. It is kept as a visible row rather than dropped, so a reader can see
## what the others are differences from.
panel_a <- data.table(
    origin   = ORIGINS,
    estimate = ifelse(ORIGINS == "Italy", 0, estimate[paste0("origin::", ORIGINS)]),
    std_err  = ifelse(ORIGINS == "Italy", NA_real_, std_err[paste0("origin::", ORIGINS)]))

## Japan and China are the visible minorities -- low p in the framework -- so
## they are coloured and grouped apart from the European origins.
panel_a[, group := fcase(origin == "Italy",                 "reference",
                         origin %in% c("Japan", "China"),   "Asian (low p)",
                         default =                          "European")]

## Sort Europeans by effect size and hold Japan and China together below Italy,
## so the grouping reads as deliberate rather than as two origins that happen to
## be small. Note this puts them below the reference even though both estimates
## are positive -- the grouping is by framework role, not by magnitude.
## Every European effect is positive, so Italy lands just above the Asian pair.
panel_a[, sort_key := fcase(group == "reference",     -1e6,
                            group == "Asian (low p)", -Inf,
                            default = estimate)]
panel_a <- panel_a[order(sort_key)]
panel_a[, origin := factor(origin, levels = origin)]

## An interquartile move is 0.50 for a percentile rank by construction; for the
## Scrabble score it has to be measured.
scrabble_q  <- quantile(d$father_lname_scrabble, c(0.25, 0.75), na.rm = TRUE)
scrabble_iqr <- as.numeric(diff(scrabble_q))

panel_b <- data.table(
    label = c(sprintf("Scrabble score  (c)\nQ1=%g → Q3=%g",
                      scrabble_q[1], scrabble_q[2]),
              "Co-ethnic share  (B)\n25 → 75 %-ile",
              "Zip benefit  (w′−w)\n25 → 75 %-ile"),
    group = c("c (cost)", "B (belonging)", "w′−w (payoff)"),
    scale = c(scrabble_iqr, 0.50, 0.50),
    term  = c("father_lname_scrabble", "own_share_percentile", "zip_ben_percentile"))
panel_b[, estimate := estimate[term] * scale]
panel_b[, std_err  := std_err[term]  * scale]
panel_b[, label := factor(label, levels = rev(label))]

## Both panels draw the same three layers, so build them once.
add_intervals <- function(p) {
    p + geom_vline(xintercept = 0, colour = "grey60", linewidth = 0.3) +
        geom_errorbarh(aes(xmin = estimate - 1.960 * std_err,
                           xmax = estimate + 1.960 * std_err),
                       height = 0, linewidth = 0.4) +
        geom_errorbarh(aes(xmin = estimate - 0.674 * std_err,
                           xmax = estimate + 0.674 * std_err),
                       height = 0, linewidth = 1.2) +
        geom_point(size = 2) +
        theme_minimal(base_size = 10) +
        theme(plot.title = element_text(face = "bold"),
              panel.grid.minor = element_blank(),
              panel.grid.major.y = element_blank())
}

as_pp <- function(x) sprintf("%+.1f", 100 * x)   # proportions -> percentage points

plot_a <- add_intervals(
        ggplot(panel_a, aes(x = estimate, y = origin, colour = group))) +
    scale_x_continuous(labels = as_pp,
                       name = "Percentage-point difference from Italy") +
    scale_colour_manual(name = NULL,
                        values = c(reference = "grey30",
                                   European = "#2C6B3F",
                                   `Asian (low p)` = "#C0392B")) +
    labs(title = "(A) Origin effects",
         subtitle = "Net of age, cohort, geography, name features", y = NULL) +
    coord_cartesian(xlim = c(-0.01, max(panel_a$estimate +
                                        1.96 * panel_a$std_err, na.rm = TRUE))) +
    theme(legend.position = "bottom")

plot_b <- add_intervals(
        ggplot(panel_b, aes(x = estimate, y = label, colour = group))) +
    scale_x_continuous(labels = as_pp,
                       name = "Percentage-point change in English-changer rate") +
    scale_colour_manual(guide = "none",
                        values = c(`c (cost)` = "#8E44AD",
                                   `B (belonging)` = "#2980B9",
                                   `w′−w (payoff)` = "#D35400")) +
    labs(title = "(B) Scenario effects",
         subtitle = "Interquartile changes, other variables held fixed", y = NULL) +
    coord_cartesian(xlim = c(-0.01, 0.025)) +
    theme(legend.position = "none",
          axis.text.y = element_text(lineheight = 0.9))

ggsave("output/figures/fig3_regression.pdf",
       plot_a + plot_b + plot_layout(widths = c(1, 1.15)),
       width = 9, height = 4.5, device = cairo_pdf)
cat("Wrote output/figures/fig3_regression.pdf\n")


## ============================================================
## Regression table
## ============================================================
## Written directly rather than by post-processing etable() output. etable gives
## one column of "estimate (se)" strings, which then has to be split with regular
## expressions to align on the decimal point and to add the reference rows it
## omits. Building the rows here is longer but it is readable, and the reference
## rows are explicit.

stars <- function(estimate, std_err) {
    p <- 2 * pnorm(-abs(estimate / std_err))
    fcase(p < 0.001, "^{***}", p < 0.01, "^{**}", p < 0.05, "^{*}",
          default = "")
}

## One LaTeX row: label, estimate with stars, clustered SE in parentheses.
coef_row <- function(label, term) {
    b <- estimate[term]; s <- std_err[term]
    sprintf("%-34s & %.3f%s & (%.3f) \\\\", label, b, stars(b, s), s)
}
ref_row <- function(label) {
    sprintf("%-34s & \\multicolumn{2}{c}{---} \\\\", label)
}

origin_terms <- setdiff(ORIGINS, "Italy")
cohort_terms <- c("1941-45", "1946-50", "1951-55", "1956-60", "1961-65", "1966-70")

tex <- c(
"\\begin{table}[H]",
"\\centering",
"\\caption{Effects on the probability of an English surname change.}",
"\\label{tab:regression}",
"\\begin{tabular}{l D{.}{.}{-1} @{\\hspace{0.4em}} D{.}{.}{-1}}",
"\\toprule",
" & \\multicolumn{2}{c}{English changer} \\\\",
"\\midrule",
ref_row("Italy (ref.)"),
vapply(origin_terms, function(o) coef_row(o, paste0("origin::", o)), character(1)),
"\\addlinespace",
ref_row("Application 1936--40 (ref.)"),
vapply(cohort_terms,
       function(b) coef_row(paste("Application", sub("-", "--", b)),
                            paste0("app_bin5::", b)), character(1)),
"\\addlinespace",
coef_row("Age at application (decades)", "age_decade"),
coef_row("Father's name Scrabble score", "father_lname_scrabble"),
coef_row("Co-ethnic share (\\%-ile)",    "own_share_percentile"),
coef_row("Zip benefit (\\%-ile)",        "zip_ben_percentile"),
"\\midrule",
"Census-division FE            & \\multicolumn{2}{c}{$\\checkmark$} \\\\",
sprintf("Mean of outcome               & \\multicolumn{2}{c}{%.3f} \\\\",
        mean(d$english_changer)),
sprintf("R$^2$                         & \\multicolumn{2}{c}{%.3f} \\\\",
        r2(model, "r2")),
sprintf("Observations                  & \\multicolumn{2}{c}{%s} \\\\",
        formatC(model$nobs, format = "d", big.mark = "{,}")),
"\\bottomrule",
"\\end{tabular}",
"\\begin{minipage}{\\linewidth}\\footnotesize",
"\\textit{Notes:} Reference origin Italy; reference cohort 1936--40.",
"Zip benefit is the pooled percentile rank of the 2005 OASDI retirement",
"benefit in the applicant's 5-digit ZIP. Co-ethnic share is the",
"within-origin percentile rank of own-origin concentration in the",
"applicant's 3-digit ZIP. Standard errors clustered by 3-digit ZIP.",
"$^{*}p<0.05$, $^{**}p<0.01$, $^{***}p<0.001$.",
"\\end{minipage}",
"\\end{table}")

writeLines(tex, "output/tables/tab_regression.tex")
cat("Wrote output/tables/tab_regression.tex\n")


## ============================================================
## Numbers quoted in the main text
## ============================================================
## Written as \newcommand macros so the prose cites them and cannot go stale.

quote_number("SampleN",   formatC(nrow(d), format = "d", big.mark = "{,}"))
quote_number("Multiplier", sprintf("%.1f", MULTIPLIER))

## Division rates named in the text. A \newcommand name may contain letters
## only, so strip spaces AND the hyphen in "Mid-Atlantic".
for (div in c("New England", "Mid-Atlantic", "East South Central")) {
    quote_number(paste0("Rate", gsub("[^A-Za-z]", "", div)),
                 sprintf("%.1f", div_rate[census_division == div, rate]))
}

## Distinctive Jewish Names. Fathers holding one of the 36 DJN surnames; a
## matching father-son pair (GOODMAN -> GOODMAN) is a retainer.
djn <- d[father_lname %in% DJN_NAMES]
quote_number("DjnN", formatC(nrow(djn), format = "d", big.mark = "{,}"))
quote_number("DjnRetain",  sprintf("%.1f", 100 * mean(djn$change_type == "no_change")))
quote_number("DjnEthnic",  sprintf("%.1f", 100 * mean(djn$change_type == "ethnic_changer")))
quote_number("DjnEnglish", sprintf("%.1f", 100 * mean(djn$english_changer)))

## The Scrabble interquartile effect, in percentage points.
quote_number("ScrabbleIqrEffect",
             sprintf("%.2f", 100 * panel_b[group == "c (cost)", estimate]))

writeLines(sprintf("\\newcommand{\\%s}{%s}", names(quoted), unlist(quoted)),
           "output/tables/numbers.tex")
cat("\nWrote output/tables/numbers.tex\n")
print(data.table(macro = names(quoted), value = unlist(quoted)))
