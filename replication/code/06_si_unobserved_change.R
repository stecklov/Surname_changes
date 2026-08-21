## 06_si_unobserved_change.R
## PURPOSE: SI. Bound the number of changers the data cannot see, because the
##          change predates the father's record and leaves no mismatch. Two
##          independent routes to the multiplier used in the main figures, plus
##          its sensitivity.
## IN:      data/derived/classified_sample.csv, bsi_by_origin.rds,
##          ngram_profiles.rds, data/raw/usa_*.xml
## OUT:     output/tables/tab_si_ross.tex
##          output/tables/tab_si_ross_bounds.tex
##          output/tables/tab_si_bsi_cutoff.tex
## NOTE:    ~20s, most of it reading the 1930 census extract.
##
## The main figures apply a single uniform 1.5x, chosen close to the highest
## origin-specific ROSS ratio rather than the mean. Section 3 gives the range the
## data supports. This correction raises the rate; the misclassification
## correction in 05 lowers it. Two distinct biases, partly offsetting.

library(data.table)
library(textcat)
library(ipumsr)

source("code/functions.R")   ## classify_surnames(), ORIGINS

MULTIPLIER    <- 1.5   ## the one used in the main figures
CHILD_ARRIVAL <- 16    ## "came with a parent" cutoff, see section 1

dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

d <- fread("data/derived/classified_sample.csv")
d[, english_changer := as.integer(change_type == "english_changer")]


## ============================================================
## 1. Age at immigration -- an independent ceiling on the multiplier
## ============================================================
## A child arrival's father's name was recorded in the US, so any change is
## visible as a mismatch; an adult arrival's may have been recorded abroad. The
## child-arrival share c therefore bounds the multiplier at 1 / (1 - c).
##
## Under 16 is the era-appropriate line: the Immigration Act of 1907 barred
## unaccompanied children under 16, so an under-16 arrival came with a parent.
##
## Not conditioned on age in 1930 or on sex. c is a property of the
## age-at-arrival distribution, and an "adult in 1930" filter would drop
## currently-young child arrivals while keeping currently-young adult arrivals.

us_xml <- Sys.glob("data/raw/usa_*.xml")[1]
census <- as.data.table(read_ipums_micro(read_ipums_ddi(us_xml), verbose = FALSE))

## IPUMS serves either YRIMMIG (asked in 1930) or YRSUSA1 (years in the US).
## YRIMMIG == 0 codes "not applicable", i.e. native-born.
if (!"YRSUSA1" %in% names(census)) {
    census[, YRSUSA1 := YEAR - YRIMMIG]
    census[YRIMMIG == 0, YRSUSA1 := 0]
}

## BPL >= 100 is the foreign-born cutoff in the 3-digit IPUMS USA coding (states
## are 1-99). Not the same coding as BUNMD's 5-digit BPLD in 01.
foreign_born <- census[BPL >= 100 & YRSUSA1 > 0]
foreign_born[, age_at_arrival := AGE - YRSUSA1]
foreign_born <- foreign_born[age_at_arrival >= 0 & age_at_arrival <= 80]

## PERWT weights the 5% sample up to population counts.
share_child_arrival <- function(dt)
    sum(dt$PERWT * (dt$age_at_arrival < CHILD_ARRIVAL)) / sum(dt$PERWT)

## IPUMS BPL codes for the 11 origins.
BPL_TO_ORIGIN <- c("434" = "Italy",  "453" = "Germany", "455" = "Poland",
                   "465" = "Russia", "450" = "Austria", "454" = "Hungary",
                   "433" = "Greece", "501" = "Japan",   "500" = "China",
                   "600" = "Egypt",  "522" = "Iran")
foreign_born[, origin := BPL_TO_ORIGIN[as.character(BPL)]]

c_all <- share_child_arrival(foreign_born)
c_11  <- share_child_arrival(foreign_born[!is.na(origin)])

cat(sprintf("\n=== Age at immigration, 1930 census (%.1fM weighted) ===\n",
            sum(foreign_born$PERWT) / 1e6))
cat(sprintf("Arrived under %d: all foreign-born %.1f%%, the 11 origins %.1f%%\n",
            CHILD_ARRIVAL, 100 * c_all, 100 * c_11))
cat(sprintf("Implied multiplier ceiling 1/(1-c): %.2fx and %.2fx\n",
            1 / (1 - c_all), 1 / (1 - c_11)))

## Sensitivity to where the childhood line is drawn.
cat("\nSensitivity to the cutoff:\n")
for (cut in 14:18) {
    share <- sum(foreign_born$PERWT * (foreign_born$age_at_arrival < cut)) /
             sum(foreign_born$PERWT)
    cat(sprintf("  under %d: %.1f%%  ->  %.2fx\n", cut, 100 * share, 1 / (1 - share)))
}

rm(census); invisible(gc())


## ============================================================
## 2. ROSS ratios -- the direct estimate
## ============================================================
## Among applicants holding a surname from a hand-curated list of unambiguously
## English destination names:
##
##   N_obs   = father != son   an observed changer
##   N_unobs = father == son   a concealed-change candidate
##
## N_unobs / N_obs estimates how much the observed rate understates. The surname
## list is fixed outside the data, so the estimate is not circular, and the
## output is a rate rather than a label on any applicant.
##
## The maternal-adjusted version also drops candidates whose mother's maiden name
## reads English: a family with two English names is likelier never to have been
## ethnically named. These are the ratios the paper quotes.
##
## Reads mismatch and lname, not change_type.
##
## Seven European origins. The lists are built from names observed changers moved
## to, and the remaining four origins have too few changers to support one.

ROSS_ORIGINS <- c("Austria", "Germany", "Greece", "Hungary",
                  "Italy", "Poland", "Russia")

english_destinations <- list(
    Austria = c("BAKER", "CHESTER", "CURTIS", "DAVIS", "DODGE", "FIELD", "FOX",
                "GORDON", "GOULD", "GRANT", "HARRIS", "KAYNE", "KENT",
                "KINGSLEY", "LEEDS", "MORGAN", "NORTON", "PARKER", "PERRY",
                "ROGERS", "SCOTT", "SHERIDAN", "STEVENS", "STONE"),
    Germany = c("BAKER", "BLACK", "BROOKS", "COLLINS", "COOK", "CURTIS",
                "DALTON", "FIELD", "FORESTER", "FOX", "GORDON", "GRANT",
                "GRAY", "GREEN", "HALL", "HARRIS", "HARVEY", "HASTINGS",
                "HENDERSON", "HILL", "HILTON", "HOWARD", "HUNTER", "JACKSON",
                "KAY", "KENT", "LANE", "LAWRENCE", "LEE", "LEEDS", "LEWIS",
                "LIPTON", "LORD", "LYNTON", "MARSHALL", "MASON", "MORRIS",
                "NELSON", "PARKER", "PERRY", "PHILLIPS", "REED", "REYNOLDS",
                "ROBINS", "SANDERS", "SCOTT", "SHELDON", "SHELTON", "SMITH",
                "STANFORD", "STEVENS", "STEWART", "STUART", "TAYLOR",
                "THOMPSON", "TURNER", "WALTON", "WARTON", "WHITE", "WILLIAMS",
                "WINSTON", "YOUNG"),
    Greece  = c("ALEX", "ALEXANDER", "ANDREWS", "ANTHONY", "DIAMOND", "HARRIS",
                "JAMES", "MARTIN", "MICHAELS", "MITCHELL", "NICHOLS", "PALMER",
                "PHILLIPS", "STEVENS", "THOMAS", "ZACHARY"),
    Hungary = c("BELL", "BENNETT", "BLACK", "BROWN", "COOPER", "DAVIS",
                "FIELD", "FONTAINE", "FOSTER", "GORDON", "GREY", "HALL",
                "HARRIS", "HUNTER", "KENT", "LAWRENCE", "MARSHALL", "NELSON",
                "PARKER", "PETERS", "ROBERTS", "ROGERS", "SAUNDERS", "SCOTT",
                "SHAW", "SMITH", "STERLING", "STEVENS", "TAYLOR"),
    Italy   = c("ALLEN", "ANTHONY", "BENNETT", "CAMP", "CARR", "GANNETT",
                "MARS", "NOLAN", "ROSS"),
    Poland  = c("ADAMS", "CARTER", "BROWN", "DAVIS", "FIELD", "GALE", "GOULD",
                "GORDON", "PARKER", "SHELDON", "SMITH", "STUART", "TAYLOR",
                "THOMAS"),
    Russia  = c("ADAMS", "ALLEN", "BAKER", "COLTON", "DAVIS", "LIPTON",
                "PARKER", "STEVENS", "NELSON", "SCOTT", "TAYLOR"))

ross_for <- function(this_origin) {
    holders <- d[origin == this_origin &
                 lname %in% english_destinations[[this_origin]]]
    n_obs       <- sum(holders$mismatch)
    n_unobs_raw <- sum(!holders$mismatch)
    n_unobs_adj <- sum(!holders$mismatch & holders$mother_english == 0)
    data.table(origin = this_origin,
               n_obs = n_obs,
               n_unobs_raw = n_unobs_raw, ratio_raw = n_unobs_raw / n_obs,
               n_unobs_adj = n_unobs_adj, ratio_adj = n_unobs_adj / n_obs)
}

ross <- rbindlist(lapply(ROSS_ORIGINS, ross_for))[order(-ratio_adj)]

cat("\n=== ROSS ratios ===\n")
print(ross[, .(origin, n_obs, n_unobs_raw, ratio_raw = round(ratio_raw, 3),
               n_unobs_adj, ratio_adj = round(ratio_adj, 3),
               multiplier = round(1 + ratio_adj, 2))])
cat(sprintf("\nadjusted ratio: median %.3f (%.2fx), mean %.3f (%.2fx)\n",
            median(ross$ratio_adj), 1 + median(ross$ratio_adj),
            mean(ross$ratio_adj),  1 + mean(ross$ratio_adj)))
cat(sprintf("main figures use %.2fx, versus the highest origin at %.2fx\n",
            MULTIPLIER, 1 + max(ross$ratio_adj)))

writeLines(c(
"\\begin{table}[H]",
"\\centering",
paste("\\caption{ROSS ratios. Among applicants holding a curated",
      "unambiguously-English surname, the number whose surname matches their",
      "father's (a concealed-change candidate) relative to the number whose",
      "does not (an observed changer). The adjusted columns drop candidates",
      "whose mother's maiden name also classifies as English.}"),
"\\label{tab:si_ross}",
"\\begin{tabular}{l r r r r r}",
"\\toprule",
" & & \\multicolumn{2}{c}{Unadjusted} & \\multicolumn{2}{c}{Maternal-adjusted} \\\\",
"\\cmidrule(lr){3-4}\\cmidrule(lr){5-6}",
"Origin & $N_{\\mathrm{obs}}$ & $N_{\\mathrm{unobs}}$ & ratio &",
"  $N_{\\mathrm{unobs}}$ & ratio \\\\",
"\\midrule",
sprintf("%-8s & %d & %d & %.2f & %d & %.2f \\\\",
        ross$origin, ross$n_obs, ross$n_unobs_raw, ross$ratio_raw,
        ross$n_unobs_adj, ross$ratio_adj),
"\\bottomrule",
"\\end{tabular}",
"\\end{table}"), "output/tables/tab_si_ross.tex")
cat("Wrote output/tables/tab_si_ross.tex\n")


## ============================================================
## 3. Bounds from the observed range of ratios
## ============================================================
## The lowest and highest origin-specific multipliers applied uniformly to every
## origin, alongside the central 1.5x, giving the range the data supports.

mult_low  <- 1 + min(ross$ratio_adj)
mult_high <- 1 + max(ross$ratio_adj)

bounds <- d[, .(N = .N, observed = 100 * mean(english_changer)), by = origin]
bounds[, `:=`(low  = observed * mult_low,
              main = observed * MULTIPLIER,
              high = observed * mult_high)]
bounds <- bounds[order(-main)]

cat(sprintf("\n=== Bounds: low %.2fx (%s), main %.2fx, high %.2fx (%s) ===\n",
            mult_low,  ross$origin[which.min(ross$ratio_adj)], MULTIPLIER,
            mult_high, ross$origin[which.max(ross$ratio_adj)]))
print(bounds[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 2) else x)])

writeLines(c(
"\\begin{table}[H]",
"\\centering",
paste0("\\caption{English-changer rate under the range of multipliers implied by",
       " the origin-specific ROSS ratios: the lowest (",
       sprintf("%s, $%.2f\\times$", ross$origin[which.min(ross$ratio_adj)], mult_low),
       ") and the highest (",
       sprintf("%s, $%.2f\\times$", ross$origin[which.max(ross$ratio_adj)], mult_high),
       ") applied uniformly to every origin, alongside the ",
       sprintf("$%.1f\\times$ used in the main text.}", MULTIPLIER)),
"\\label{tab:si_ross_bounds}",
"\\begin{tabular}{l r r r r}",
"\\toprule",
"Origin & $N$ &",
sprintf("  Low ($%.2f\\times$) & Main ($%.1f\\times$) & High ($%.2f\\times$) \\\\",
        mult_low, MULTIPLIER, mult_high),
"\\midrule",
sprintf("%-8s & %s & %.1f & %.1f & %.1f \\\\",
        bounds$origin, formatC(bounds$N, format = "d", big.mark = "{,}"),
        bounds$low, bounds$main, bounds$high),
"\\bottomrule",
"\\end{tabular}",
"\\end{table}"), "output/tables/tab_si_ross_bounds.tex")
cat("Wrote output/tables/tab_si_ross_bounds.tex\n")


## ============================================================
## 4. Sensitivity to the BSI cutoff
## ============================================================
## Change types re-derived at BSI cutoffs of 0.25 and 0.75. The profiles are not
## refitted, so this tests the cutoff rather than the whole classifier.

bsi_by_origin  <- readRDS("data/derived/bsi_by_origin.rds")
ngram_profiles <- readRDS("data/derived/ngram_profiles.rds")

rate_at_cutoff <- function(cutoff) {
    changers <- d[mismatch == TRUE, .(origin, lname)]
    changers[, is_english := classify_surnames(lname, .BY$origin,
                                               ngram_profiles, bsi_by_origin,
                                               bsi_cutoff = cutoff) == "english",
             by = origin]
    ## Denominator is every applicant of the origin, matching the main rate.
    counts <- changers[, .(n_english = sum(is_english)), by = origin]
    totals <- d[, .(N = .N), by = origin]
    merge(counts, totals, by = "origin")[, .(origin, rate = 100 * n_english / N)]
}

cutoffs <- c(0.25, 0.50, 0.75)
sens <- Reduce(function(a, b) merge(a, b, by = "origin"),
               lapply(cutoffs, function(cut) {
                   out <- rate_at_cutoff(cut)
                   setnames(out, "rate", sprintf("cut_%.2f", cut))
               }))
sens <- sens[order(-cut_0.50)]

cat("\n=== English-changer rate (% of all applicants) by BSI cutoff ===\n")
print(sens[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 2) else x)])

writeLines(c(
"\\begin{table}[H]",
"\\centering",
paste("\\caption{English-changer rate under alternative BSI cutoffs, as a",
      "percent of all applicants and before any unobserved-change multiplier.",
      "The language profiles are held fixed; only the cutoff moves.}"),
"\\label{tab:si_bsi_cutoff}",
"\\begin{tabular}{l r r r}",
"\\toprule",
"Origin & $0.25$ & $0.50$ & $0.75$ \\\\",
"\\midrule",
sprintf("%-8s & %.2f & %.2f & %.2f \\\\",
        sens$origin, sens$cut_0.25, sens$cut_0.50, sens$cut_0.75),
"\\bottomrule",
"\\end{tabular}",
"\\end{table}"), "output/tables/tab_si_bsi_cutoff.tex")
cat("Wrote output/tables/tab_si_bsi_cutoff.tex\n")
