## 03_analysis.R
##
## Stage 3: the paper's results.
##
##   Figure 1  stacked bars of change type by origin
##   Figure 2  English-changing rate by census division
##   Figure 3  regression estimates, plotted
##   Table S11 the main regression
##   Table S12 the same regression fit within each origin
##   plus the console figures for the Distinctive Jewish Name passage
##
## Reads:  data/derived/many_countries_classified.csv, reg_sample_base.csv,
##         zip3_shares.csv, zip3_own_counts.csv, data/raw/oasdi_*.csv
## Writes: data/derived/bunmd_regression_ready.csv, djn_xyz_summary.csv,
##         bunmd_by_origin_summary.csv
##         output/figures/many_countries_bar.pdf
##         output/figures/usa_map_of_english_changing.pdf
##         output/figures/fig_bunmd_regression_v2.pdf
##         output/tables/tab_bunmd_regression.tex, tab_bunmd_by_origin.tex,
##         tab_djn_by_origin.tex

library(data.table)
library(fixest)
library(ggplot2)
library(patchwork)
library(usmap)
library(sf)
library(dplyr)

source("code/functions.R")

cls <- fread("data/derived/many_countries_classified.csv")
## Rows with no change type are those the classifier could not place.
cls <- cls[!is.na(change_type)]

## ============================================================
## Figure 1: change type by origin
## ============================================================
## The English-changer bar carries the 1.5x adjustment for changes that
## predate the father's record (see SI Section S2); non-changers are the
## remainder, so the bars sum to 100.

tab <- cls[, .(N = .N,
               pct_retaining  = 100 * mean(change_type == "ethnic_changer"),
               pct_hiding_raw = 100 * mean(change_type == "english_changer"),
               pct_prehidden  = 100 * mean(change_type == "pre_changer")),
           by = origin]
tab[, pct_hiding_adj := pct_hiding_raw * 1.5]
tab[, pct_nonchangers := 100 - pct_retaining - pct_hiding_adj]
tab <- tab[order(-pct_hiding_adj)]

cat("\n=== Figure 1 data (1.5x adjusted) ===\n")
print(tab[, .(origin, N, pct_nonchangers = round(pct_nonchangers, 1),
              pct_retaining = round(pct_retaining, 1),
              pct_hiding_adj = round(pct_hiding_adj, 1))])

col_nonchg  <- "#2C6B3F"  # dark green  -- non-changers
col_ethnic  <- "#5BA87A"  # light green -- ethnic changers
col_english <- "#C0392B"  # red         -- English changers (adjusted)

mat <- as.matrix(tab[, .(pct_nonchangers, pct_retaining, pct_hiding_adj)])
rownames(mat) <- tab$origin
fmt_n <- ifelse(tab$N >= 1000, sprintf("%.1fk", tab$N / 1000),
                as.character(tab$N))

pdf("output/figures/many_countries_bar.pdf",
    width = 9, height = 2.5 + 0.28 * nrow(mat))
par(mar = c(4, 11, 4, 6), mgp = c(2.5, 0.7, 0))
bp <- barplot(t(mat), horiz = TRUE,
              col = c(col_nonchg, col_ethnic, col_english),
              las = 1, border = NA,
              xlab = "Percent of immigrants", xlim = c(0, 108),
              names.arg = rep("", nrow(mat)))

## Two-part y-axis labels: origin in black, sample size in grey.
mtext(tab$origin, side = 2, at = bp, las = 1, line = 6,
      col = "black", cex = 0.9, adj = 0)
mtext(paste0("(", fmt_n, ")"), side = 2, at = bp, las = 1, line = 0.5,
      col = "grey40", cex = 0.68, adj = 1)
mtext("N", side = 2, at = max(bp) + 1.4, las = 1, line = 0.5,
      col = "grey40", cex = 0.68, adj = 1, font = 2)

text(50, bp, labels = sprintf("%.1f%%", tab$pct_nonchangers),
     cex = 0.6, col = "white", font = 2, adj = 1)
## Label the ethnic-changer segment only where the text fits.
show <- tab$pct_retaining >= 4
text((tab$pct_nonchangers + tab$pct_retaining / 2)[show], bp[show],
     labels = sprintf("%.1f%%", tab$pct_retaining)[show],
     cex = 0.6, col = "white", font = 2)
mtext(sprintf("%.1f%%", tab$pct_hiding_adj), side = 4, at = bp, las = 1,
      line = -0.3, col = col_english, cex = 0.7, font = 2)

legend(x = 0, y = max(bp) + 2.2, xpd = TRUE,
       legend = c("Non-changers", "Ethnic changers",
                  "English changers (1.5x adjusted)"),
       fill = c(col_nonchg, col_ethnic, col_english),
       border = NA, horiz = TRUE, bty = "n", cex = 0.68)
title("Last name changes among immigrants to the U.S., 1936-1970",
      cex.main = 0.95, line = 3.2)
dev.off()
cat("Wrote output/figures/many_countries_bar.pdf\n")

## ============================================================
## Figure 2: English-changing rate by census division
## ============================================================
## "Hiding" here counts English changers plus the pre-changers, since both
## end with an English surname.

geo <- merge(cls, DIVISION_LOOKUP, by.x = "socstate_string", by.y = "state",
             all.x = TRUE)
geo[, hiding := as.integer(change_type %in% c("english_changer", "pre_changer"))]
div_rates <- geo[, .(rate = 100 * mean(hiding), N = .N), by = census_division]
setnames(div_rates, "census_division", "division")

## State polygons, Albers projection, contiguous states only.
states_sf <- us_map(regions = "states",
                    exclude = c("AK", "HI", "PR", "GU", "VI", "AS"))
states_sf <- merge(states_sf, DIVISION_LOOKUP, by.x = "full", by.y = "state",
                   all.x = TRUE)
setnames(states_sf, "census_division", "division")
states_sf <- merge(states_sf, div_rates[, .(division, rate)], by = "division",
                   all.x = TRUE)

div_borders <- states_sf |>
    group_by(division) |>
    summarise(geometry = st_union(geometry), .groups = "drop")

div_centroids <- merge(st_centroid(div_borders), div_rates, by = "division")
coords <- st_coordinates(div_centroids)
div_centroids$x <- coords[, 1]
div_centroids$y <- coords[, 2]

## Manual label nudges, in projected Albers metres, to keep the division
## percentages off the borders.
nudge <- data.frame(
    division = c("New England", "Mid-Atlantic", "East North Central",
                 "West North Central", "South Atlantic",
                 "East South Central", "West South Central",
                 "Mountain", "Pacific"),
    dx = c(250000, 0, 0, 0, 0, 0, 0, 0, -100000),
    dy = c(-1e5, 0, -200000, 0, 0, -1e5, -1e5, 0, 200000))
div_centroids <- merge(div_centroids, nudge, by = "division", all.x = TRUE)
div_centroids$x <- div_centroids$x + div_centroids$dx
div_centroids$y <- div_centroids$y + div_centroids$dy

pal <- colorRampPalette(c("#FFFFCC", "#FEB24C", "#F03B20", "#BD0026"))(256)
rng <- range(states_sf$rate, na.rm = TRUE)
states_sf$fill_col <- pal[round((states_sf$rate - rng[1]) /
                                (rng[2] - rng[1]) * 255) + 1]

cairo_pdf("output/figures/usa_map_of_english_changing.pdf",
          width = 10, height = 6.5)
par(mar = c(1, 1, 1, 1))
plot(st_geometry(states_sf), col = states_sf$fill_col,
     border = "grey70", lwd = 0.3, main = "")
plot(st_geometry(div_borders), add = TRUE, col = NA, border = "black", lwd = 2)
text(div_centroids$x, div_centroids$y,
     labels = sprintf("%.1f%%", div_centroids$rate), cex = 1.2, font = 2)
dev.off()
cat("Wrote output/figures/usa_map_of_english_changing.pdf\n")

print(div_rates[order(-rate)])

## ============================================================
## Distinctive Jewish Names
## ============================================================
## Console figures for the DJN passage in the main text and SI Table S10.
##
## For this subsample we do NOT apply the pre_changer heuristic used for the
## full population. Inspection of the pre_changer cases among DJN holders
## shows they are all matching father-son pairs (GOODMAN->GOODMAN, LEVY->LEVY)
## whose name merely overlaps the English distribution: retention, not covert
## change. They are counted as retainers.

djn <- cls[father_lname %in% DJN_NAMES]
djn[, category := fcase(
    change_type %in% c("no_change", "pre_changer"), "retain",
    change_type == "ethnic_changer",  "ethnic_change",
    change_type == "english_changer", "english_change")]

shares <- djn[, .(n = .N), by = category][order(-n)]
shares[, pct := 100 * n / nrow(djn)]
cat(sprintf("\n=== DJN-father applicants (N = %d) ===\n", nrow(djn)))
print(shares)

get_pct <- function(g) { s <- shares[category == g, pct]; if (!length(s)) 0 else s }
X <- get_pct("retain"); Y <- get_pct("ethnic_change"); Z <- get_pct("english_change")
cat(sprintf("X (retain) = %.1f%%   Y (ethnic change) = %.1f%%   Z (English change) = %.1f%%\n",
            X, Y, Z))

djn_by_origin <- djn[, .(N = .N,
                         pct_retain  = 100 * mean(category == "retain"),
                         pct_ethnic  = 100 * mean(category == "ethnic_change"),
                         pct_english = 100 * mean(category == "english_change")),
                     by = origin][order(-N)]
cat("\n--- DJN holders by origin ---\n")
print(djn_by_origin)

## ---- Table S10 -------------------------------------------------------
## Origins with fewer than 20 DJN-father applicants are too small to report a
## breakdown for, so they are omitted from the rows but kept in the pooled
## total. The caption names whichever origins that turns out to be.
MIN_DJN_N <- 20
shown   <- djn_by_origin[N >= MIN_DJN_N]
omitted <- djn_by_origin[N < MIN_DJN_N]$origin

writeLines(c(
"\\begin{table}[!htbp]",
"\\centering",
"\\small",
paste0("\\caption{Outcome breakdown for immigrants with a DJN father, by ",
       "country of birth. ``Retain'' includes a small number of father--son ",
       "pairs where the son's surname happens to overlap with the English ",
       "name distribution but the surname itself is unchanged (e.g., ",
       "GOODMAN$\\to$GOODMAN); these are father-name retainers, not covert ",
       sprintf("changers. Rows below $N = %d$ (%s) are omitted from the table ",
               MIN_DJN_N, paste(omitted, collapse = ", ")),
       "but are included in the pooled total.}"),
"\\label{tab:djn_by_origin}",
"\\begin{tabular}{lrrrr}",
"\\toprule",
"Country of birth & $N$ & \\% retain & \\% ethnic change & \\% English change \\\\",
"\\midrule",
sprintf("%-8s & %3s & %4.1f & %4.1f & %4.1f \\\\",
        shown$origin, fmt_int(shown$N), shown$pct_retain,
        shown$pct_ethnic, shown$pct_english),
"\\midrule",
sprintf("Pooled total & %s & %.1f & %.1f & %.1f \\\\",
        fmt_int_tex(nrow(djn)), X, Y, Z),
"\\bottomrule",
"\\end{tabular}",
"\\end{table}"), "output/tables/tab_djn_by_origin.tex")
cat("Wrote output/tables/tab_djn_by_origin.tex\n")

cat("\n--- Top destination names among DJN changers ---\n")
print(djn[category == "ethnic_change",  .N, by = lname][order(-N)][1:15])
print(djn[category == "english_change", .N, by = lname][order(-N)][1:15])

fwrite(data.table(
    statistic = c("N_djn_fathers", "pct_retain_X", "pct_ethnic_change_Y",
                  "pct_english_change_Z"),
    value = c(nrow(djn), X, Y, Z)),
    "data/derived/djn_xyz_summary.csv")

## ============================================================
## Regression sample
## ============================================================
## 01_build.R produced the sample and the zip3 covariates. The percentile
## ranks are defined on the estimation sample, so they are computed here,
## after the classification merge and the pre_changer drop.

reg <- fread("data/derived/reg_sample_base.csv")
cat(sprintf("\nRegression base: %d rows\n", nrow(reg)))

reg <- merge(reg, unique(cls[, .(ssn, change_type, origin_tilde)], by = "ssn"),
             by = "ssn", all.x = TRUE)
cat(sprintf("Unmatched to classification: %d (%.1f%%)\n",
            sum(is.na(reg$change_type)), 100 * mean(is.na(reg$change_type))))
reg <- reg[!is.na(change_type)]

## Drop pre_changer: father and son names match, so the change is not
## observed and the outcome is undefined for them.
reg <- reg[change_type != "pre_changer"]
reg[, english_changer := as.integer(change_type == "english_changer")]
cat(sprintf("Estimation sample: %d rows\n", nrow(reg)))

reg <- merge(reg, fread("data/derived/zip3_own_counts.csv"),
             by = c("zip3", "origin"), all.x = TRUE)
reg <- merge(reg, fread("data/derived/zip3_shares.csv"),
             by = "zip3", all.x = TRUE)
reg[is.na(n_own), n_own := 0L]
reg[, own_share := n_own / n_zip3]

## own_share is ranked within origin, so an Italian's co-ethnic exposure is
## ranked against other Italians; the other shares are pooled.
reg[, own_share_pctl := rank(own_share, ties.method = "average") / .N, by = origin]
reg[, foreign_share_pctl := rank(foreign_share, ties.method = "average") / .N]
reg[, black_share_pctl   := rank(black_share,   ties.method = "average") / .N]

## Local benefit level: 2005 OASDI retirement benefits by zip5. zip_ben is a
## per-retiree average, so ZIPs with no retired beneficiaries must arrive as
## NA rather than Inf -- is.na(Inf) is FALSE, so an Inf would survive into
## the percentile rank as the highest benefit in the country. See README.
oasdi <- fread(OASDI_CSV, select = c("zip", "zip_ben"))[!is.na(zip)]
setnames(oasdi, "zip", "zip5")
stopifnot(all(is.na(oasdi$zip_ben) | is.finite(oasdi$zip_ben)))

reg <- merge(reg, oasdi, by = "zip5", all.x = TRUE)
cat(sprintf("Unmatched zip_ben: %d (%.1f%%)\n",
            sum(is.na(reg$zip_ben)), 100 * mean(is.na(reg$zip_ben))))
reg[zip_ben > 0, log_zip_ben := log(zip_ben)]
reg[!is.na(zip_ben), zip_ben_pctl := rank(zip_ben, ties.method = "average") / .N]

reg[, app_bin5 := cut(year_first_application,
                      breaks = seq(1935, 1970, by = 5),
                      labels = c("1936-40", "1941-45", "1946-50", "1951-55",
                                 "1956-60", "1961-65", "1966-70"),
                      right = TRUE, include.lowest = TRUE)]
reg <- merge(reg, DIVISION_LOOKUP, by.x = "socstate_string", by.y = "state",
             all.x = TRUE)

## Name features. A longer or more letter-rare surname carries a higher daily
## retention cost, which lowers the net cost of changing it -- the c term in
## the framework. Scrabble points are the standard English letter set.
scrabble_points <- c(A=1, B=3, C=3, D=2, E=1, F=4, G=2, H=4, I=1, J=8,
                     K=5, L=1, M=3, N=1, O=1, P=3, Q=10, R=1, S=1, T=1,
                     U=1, V=4, W=4, X=8, Y=4, Z=10)
reg[, father_lname_len := nchar(father_lname)]
reg[, father_lname_scrabble := vapply(father_lname, function(s)
        sum(scrabble_points[strsplit(toupper(s), "")[[1]]], na.rm = TRUE),
        numeric(1))]
reg[, is_djn := as.integer(toupper(father_lname) %in% DJN_NAMES)]

fwrite(reg[, .(ssn, origin, english_changer, change_type,
               zip3, zip5, socstate, socstate_string, census_division,
               own_share, own_share_pctl, foreign_share, foreign_share_pctl,
               black_share, black_share_pctl, n_own, n_zip3,
               zip_ben, log_zip_ben, zip_ben_pctl,
               age_first_application, year_first_application, app_bin5,
               byear, race_first, father_lname_len, father_lname_scrabble,
               is_djn)],
       "data/derived/bunmd_regression_ready.csv")

cat("\n=== English-changer rate by origin ===\n")
print(reg[, .(N = .N, pct_english = round(100 * mean(english_changer), 1)),
          by = origin][order(pct_english)])

## ============================================================
## Table S11 and Figure 3: the main regression
## ============================================================
## A linear probability model with census-division fixed effects and standard
## errors clustered by zip3. Each covariate maps onto one term of the
## identity-choice framework:
##   Zip benefit (%-ile)     ~ w' - w   material gain from passing
##   Japan / China dummies   ~ low p    visible minorities
##   Co-ethnic share (%-ile) ~ B        identity value of belonging
##   Father's name Scrabble  ~ c        net transaction cost

## Every applicant has a census division: 01_build.R restricted the sample to
## the 50 states and DC.
stopifnot(!anyNA(reg$census_division))

reg[, origin := factor(origin, levels = ORIGINS_11)]
reg[, app_bin5 := factor(as.character(app_bin5),
    levels = c("1936-40", "1941-45", "1946-50", "1951-55",
               "1956-60", "1961-65", "1966-70"))]
reg[, age_decade := age_first_application / 10]

m <- feols(english_changer ~
             i(origin, ref = "Italy") +
             i(app_bin5, ref = "1936-40") +
             age_decade +
             father_lname_scrabble +
             own_share_pctl +
             zip_ben_pctl |
             census_division,
           cluster = ~zip3, data = reg)

## fixest 0.12 has no extralines, so the mean of the outcome is registered
## as a fitstat instead.
fitstat_register("ymean",
                 function(x) mean(x$fitted.values + resid(x), na.rm = TRUE),
                 "Mean of outcome")

cat("\n=== Main regression ===\n")
etable(m, fitstat = c("ymean", "r2", "n"), digits = "r3", digits.stats = "r3")
cat(sprintf("\nFather's-name length: mean = %.2f, sd = %.2f\n",
            mean(reg$father_lname_len), sd(reg$father_lname_len)))

setFixest_dict(c(
    english_changer        = "English changer",
    "origin::Greece"       = "Greece",
    "origin::Germany"      = "Germany",
    "origin::Poland"       = "Poland",
    "origin::Hungary"      = "Hungary",
    "origin::Austria"      = "Austria",
    "origin::Russia"       = "Russia",
    "origin::Japan"        = "Japan",
    "origin::China"        = "China",
    "origin::Egypt"        = "Egypt",
    "origin::Iran"         = "Iran",
    "app_bin5::1941-45"    = "Application 1941-45",
    "app_bin5::1946-50"    = "Application 1946-50",
    "app_bin5::1951-55"    = "Application 1951-55",
    "app_bin5::1956-60"    = "Application 1956-60",
    "app_bin5::1961-65"    = "Application 1961-65",
    "app_bin5::1966-70"    = "Application 1966-70",
    age_decade             = "Age at SS-5 (decades)",
    father_lname_len       = "Father's name length (letters)",
    father_lname_scrabble  = "Father's name Scrabble score",
    own_share_pctl         = "Co-ethnic share (\\%-ile)",
    zip_ben_pctl           = "Zip benefit (\\%-ile)",
    census_division        = "Census division"))

tex_path <- "output/tables/tab_bunmd_regression.tex"
etable(m,
       cluster = ~zip3,
       fitstat = c("ymean", "r2", "n"),
       digits = "r3", digits.stats = "r3",
       se.below = FALSE,
       style.tex = style.tex("aer"),
       tex = TRUE, file = tex_path, replace = TRUE,
       title = "Effects on probability of English surname changes in BUNMD: All Covariates",
       label = "tab:bunmd_regression",
       notes = c("Reference origin: Italy. Reference cohort: 1936--40.",
                 "Zip benefit: 2005 OASDI retirement benefit, pooled percentile rank (0--1).",
                 "Co-ethnic share (\\%-ile): within-origin percentile rank (0--1) of own-origin zip3 concentration.",
                 "Standard errors clustered by zip3."))

## Post-process: split each cell into decimal-aligned coefficient and SE
## columns, add the reference rows etable omits, and keep the table in place
## so the notes are not truncated.
tex <- readLines(tex_path)
tex <- gsub("(& -?\\d[.\\d]*\\$?\\^?\\{?\\*?\\*?\\*?\\}?\\$?) \\((\\d[.\\d]*)\\)",
            "\\1 & (\\2)", tex, perl = TRUE)

insert_ref <- function(tex, before, row) {
    i <- grep(before, tex)[1]
    if (is.na(i)) return(tex)
    c(tex[1:(i - 1)], row, tex[i:length(tex)])
}
tex <- insert_ref(tex, "^\\s*Greece\\s*&",
    "      Italy (ref.)                  & \\multicolumn{2}{c}{---} \\\\")
tex <- insert_ref(tex, "Application 1941-45",
    "      Application 1936-40 (ref.) & \\multicolumn{2}{c}{---} \\\\")

tex <- sub("\\\\begin\\{tabular\\}\\{lc\\}",
           "\\\\begin{tabular}{l D{.}{.}{-1} @{\\\\hspace{0.4em}} D{.}{.}{-1}}", tex)
## Header, FE and fitstat rows carry one value across both d columns.
tex <- sub("& English changer\\\\\\\\",
           "& \\\\multicolumn{2}{c}{English changer}\\\\\\\\", tex)
tex <- sub("& \\(1\\)\\\\\\\\", "& \\\\multicolumn{2}{c}{(1)}\\\\\\\\", tex)
tex <- sub("& \\$\\\\checkmark\\$", "& \\\\multicolumn{2}{c}{$\\\\checkmark$}", tex)
tex <- sub("(Observations[^&]*)& ([0-9,]+)", "\\1& \\\\multicolumn{2}{c}{\\2}", tex)
tex <- sub("(Mean of outcome[^&]*)& (0\\.\\d+)", "\\1& \\\\multicolumn{2}{c}{\\2}", tex)
tex <- sub("(R\\$\\^2\\$[^&]*)& (0\\.\\d+)", "\\1& \\\\multicolumn{2}{c}{\\2}", tex)
## dcolumn cells are already in math mode, so the stars lose their $...$.
tex <- gsub("\\$\\^\\{(\\*+)\\}\\$", "^{\\1}", tex)
tex <- sub("\\\\begin\\{table\\}\\[htbp\\]", "\\\\begin{table}[H]", tex)
writeLines(tex, tex_path)
cat(sprintf("Wrote %s\n", tex_path))

## ---- Figure 3 --------------------------------------------------------
co <- coef(m)
se <- se(m)

## Panel A: origin effects, Italy = 0. Japan and China are separated out as
## the visible minorities -- low p in the framework.
framework_group <- c(
    Italy = "reference",
    Greece = "European", Germany = "European", Poland = "European",
    Hungary = "European", Austria = "European", Russia = "European",
    Egypt = "European", Iran = "European",
    Japan = "Asian (low p)", China = "Asian (low p)")

origin_rows <- data.table(
    origin = ORIGINS_11,
    coef = ifelse(ORIGINS_11 == "Italy", 0, co[paste0("origin::", ORIGINS_11)]),
    se   = ifelse(ORIGINS_11 == "Italy", NA_real_,
                  se[paste0("origin::", ORIGINS_11)]))
origin_rows[, `:=`(lo95 = coef - 1.96 * se, hi95 = coef + 1.96 * se,
                   lo50 = coef - 0.674 * se, hi50 = coef + 0.674 * se,
                   group = framework_group[origin])]
## Sort within the European group by effect size; keep the Asian group
## together at the bottom and the reference at the top.
origin_rows[, ord := fifelse(group == "Asian (low p)", -Inf,
                     fifelse(group == "reference", -1e6, coef))]
origin_rows <- origin_rows[order(ord)]
origin_rows[, origin := factor(origin, levels = origin)]

p_origin <- ggplot(origin_rows, aes(x = coef, y = origin, color = group)) +
    geom_vline(xintercept = 0, color = "grey60", linewidth = 0.3) +
    geom_errorbarh(aes(xmin = lo95, xmax = hi95), height = 0, linewidth = 0.4) +
    geom_errorbarh(aes(xmin = lo50, xmax = hi50), height = 0, linewidth = 1.2) +
    geom_point(size = 2) +
    scale_x_continuous(labels = function(x) sprintf("%+.1f", x * 100),
                       name = "Percentage-point difference from Italy") +
    scale_color_manual(values = c("reference" = "grey30",
                                  "European" = "#2C6B3F",
                                  "Asian (low p)" = "#C0392B"), name = NULL) +
    labs(title = "(A) Origin effects",
         subtitle = "Net of age, cohort, geography, name features", y = NULL) +
    coord_cartesian(xlim = c(-0.01, max(origin_rows$hi95, na.rm = TRUE))) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "bottom",
          plot.title = element_text(face = "bold"),
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank())

## Panel B: interquartile and endpoint changes, each labelled with its
## framework term.
scrabble_q <- quantile(reg$father_lname_scrabble, c(0.25, 0.75), na.rm = TRUE)
scrabble_iqr <- as.numeric(scrabble_q[2] - scrabble_q[1])

scenarios <- data.table(
    name = c(sprintf("Scrabble score  (c)\nQ1=%g \u2192 Q3=%g",
                     scrabble_q[1], scrabble_q[2]),
             "Co-ethnic share  (B)\n25 \u2192 75 %-ile",
             "Zip benefit  (w\u2032\u2212w)\n25 \u2192 75 %-ile"),
    group = c("c (cost)", "B (belonging)", "w\u2032\u2212w (payoff)"),
    coef = c(co["father_lname_scrabble"] * scrabble_iqr,
             co["own_share_pctl"] * 0.50,
             co["zip_ben_pctl"]   * 0.50),
    se   = c(se["father_lname_scrabble"] * scrabble_iqr,
             se["own_share_pctl"] * 0.50,
             se["zip_ben_pctl"]   * 0.50))
scenarios[, `:=`(lo95 = coef - 1.96 * se, hi95 = coef + 1.96 * se,
                 lo50 = coef - 0.674 * se, hi50 = coef + 0.674 * se)]
scenarios[, name := factor(name, levels = rev(name))]

p_scenario <- ggplot(scenarios, aes(x = coef, y = name, color = group)) +
    geom_vline(xintercept = 0, color = "grey60", linewidth = 0.3) +
    geom_errorbarh(aes(xmin = lo95, xmax = hi95), height = 0, linewidth = 0.4) +
    geom_errorbarh(aes(xmin = lo50, xmax = hi50), height = 0, linewidth = 1.2) +
    geom_point(size = 2) +
    scale_x_continuous(labels = function(x) sprintf("%+.1f", x * 100),
                       name = "Percentage-point change in English-changer rate") +
    scale_color_manual(values = c("c (cost)" = "#8E44AD",
                                  "B (belonging)" = "#2980B9",
                                  "w\u2032\u2212w (payoff)" = "#D35400"),
                       guide = "none") +
    labs(title = "(B) Scenario effects",
         subtitle = "Interquartile changes, other vars held fixed", y = NULL) +
    coord_cartesian(xlim = c(-0.01, 0.025)) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "none",
          plot.title = element_text(face = "bold"),
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank(),
          axis.text.y = element_text(lineheight = 0.9))

ggsave("output/figures/fig_bunmd_regression_v2.pdf",
       p_origin + p_scenario + plot_layout(widths = c(1, 1.15)),
       width = 9, height = 4.5, device = cairo_pdf)
cat("Wrote output/figures/fig_bunmd_regression_v2.pdf\n")
cat(sprintf("Scrabble Q1=%g, Q3=%g, IQR=%g; IQR effect = %.3f pp\n",
            scrabble_q[1], scrabble_q[2], scrabble_iqr,
            100 * scenarios[1, coef]))

## ============================================================
## Table S12: the same regression within each origin
## ============================================================
## etable() lays models out as columns, which would be eleven columns wide,
## so the rows are assembled by hand. Cohort and geography are absorbed as
## fixed effects rather than estimated.

fits <- lapply(ORIGINS_11, function(o)
    feols(english_changer ~ age_decade + own_share_pctl + zip_ben_pctl |
              app_bin5 + census_division,
          cluster = ~zip3, data = reg[origin == o]))
names(fits) <- ORIGINS_11

by_origin <- rbindlist(lapply(ORIGINS_11, function(o) {
    ct <- coeftable(fits[[o]])
    p  <- ct[, "Pr(>|t|)"]
    stars <- ifelse(p < 0.001, "***", ifelse(p < 0.01, "**",
             ifelse(p < 0.05, "*", ifelse(p < 0.1, ".", ""))))
    est <- sprintf("%.3f%s", ct[, "Estimate"], stars)
    ses <- sprintf("(%.3f)", ct[, "Std. Error"])
    data.table(origin = o, N = fits[[o]]$nobs,
               mean_y = mean(reg[origin == o, english_changer], na.rm = TRUE),
               age = est[1], age_se = ses[1],
               own_share = est[2], own_share_se = ses[2],
               zip_ben = est[3], zip_ben_se = ses[3])
}))

cat("\n=== Per-origin regressions (FE: app_bin5 + census_division) ===\n")
print(by_origin)
etable(fits, digits = "r3", digits.stats = "r3", fitstat = c("n", "r2"))
fwrite(by_origin, "data/derived/bunmd_by_origin_summary.csv")

## Stars become LaTeX superscripts. dcolumn has already opened math mode, so
## they are written bare; p < 0.10 is shown as a dagger.
star_tex <- function(s) switch(s, "***" = "^{***}", "**" = "^{**}",
                              "*" = "^{*}", "." = "^{\\dagger}", "")
coef_tex <- function(x) {
    num <- sub("[*.]+$", "", x)
    paste0(num, star_tex(substring(x, nchar(num) + 1L)))
}

writeLines(c(
"\\begin{table}[H]",
"\\caption{\\label{tab:bunmd_by_origin} English-changer regression, estimated separately within each origin.}",
"\\bigskip",
"\\centering",
"\\small",
paste0("\\begin{tabular}{l r D{.}{.}{-1} D{.}{.}{-1} @{\\hspace{0.4em}} ",
       "D{.}{.}{-1} D{.}{.}{-1} @{\\hspace{0.4em}} D{.}{.}{-1} D{.}{.}{-1} ",
       "@{\\hspace{0.4em}} D{.}{.}{-1}}"),
"\\toprule",
paste0("         &         & \\multicolumn{1}{c}{Mean}  & \\multicolumn{2}{c}{Age}",
       "        & \\multicolumn{2}{c}{Own-origin share} & \\multicolumn{2}{c}{Zip benefit} \\\\"),
paste0("Origin   & \\multicolumn{1}{c}{$N$} & \\multicolumn{1}{c}{outcome} & ",
       "\\multicolumn{2}{c}{(per decade)} & \\multicolumn{2}{c}{(\\%-ile)} & ",
       "\\multicolumn{2}{c}{(\\%-ile)} \\\\"),
"\\midrule",
vapply(seq_len(nrow(by_origin)), function(i) {
    r <- by_origin[i]
    sprintf("%-8s & %8s & %.3f & %-16s & %-8s & %-16s & %-8s & %-16s & %-8s \\\\",
            r$origin, fmt_int_tex(r$N), r$mean_y,
            coef_tex(r$age), r$age_se,
            coef_tex(r$own_share), r$own_share_se,
            coef_tex(r$zip_ben), r$zip_ben_se)
}, character(1)),
"\\bottomrule",
"\\end{tabular}",
"",
"\\par \\raggedright",
"\\footnotesize",
paste0("Separate linear probability models within each origin. Outcome: ",
       "indicator for English-changer (father-son surname mismatch where son's ",
       "surname classified as English; pre-hidden dropped)."),
"Each regression controls for 5-year application cohort and census division via fixed effects.",
"Standard errors in parentheses, clustered by zip-3.",
paste0("Own-origin share is the within-origin percentile rank of co-ethnic ",
       "concentration in the applicant's zip-3; zip benefit is the pooled ",
       "percentile rank of 2005 OASDI retirement benefit by zip-5."),
"Significance: $^{\\dagger}\\!p<0.10$, $^{*}\\!p<0.05$, $^{**}\\!p<0.01$, $^{***}\\!p<0.001$.",
"\\end{table}"), "output/tables/tab_bunmd_by_origin.tex")
cat("Wrote output/tables/tab_bunmd_by_origin.tex\n")
