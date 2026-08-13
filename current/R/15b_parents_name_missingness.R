## 15b_parents_name_missingness.R
## Who do we lose by requiring non-missing parental surnames?
##
## Decomposes the n2 -> n3 drop in 15_bunmd_funnel_counts.R to isolate
## the share attributable specifically to missing father_lname / mother_lname,
## and profiles those losses by birthplace, death year, and application year.

library(data.table)

## Input locations (BUNMD_CSV, OASDI_CSV) -- see R/config.R
source("R/config.R")

myvars <- c("ssn", "lname", "byear", "dyear",
            "socstate", "sex", "bpl", "bpl_string",
            "father_lname", "father_fname",
            "mother_lname", "mother_fname",
            "race_first", "zip_residence",
            "age_first_application")

cat("Loading BUNMD v2...\n")
bunmd <- fread(BUNMD_CSV, select = myvars)

## Restrict to n2: male, first SS-5 application in 1936-1970
bunmd <- bunmd[sex == 1]
bunmd[, year_first_application := byear + age_first_application]
bunmd <- bunmd[year_first_application %in% 1936:1970]
cat(sprintf("n2 (male, app 1936-70): %s\n",
            format(nrow(bunmd), big.mark = ",")))

## Flag each individual filter in isolation
bunmd[, miss_bpl     := is.na(bpl)]
bunmd[, miss_race    := is.na(race_first)]
bunmd[, miss_socst   := is.na(socstate)]
bunmd[, miss_age     := is.na(age_first_application)]
bunmd[, miss_zip     := is.na(zip_residence) | zip_residence == ""]
bunmd[, miss_lname   := nchar(lname) <= 1 | is.na(lname)]
bunmd[, miss_father  := nchar(father_lname) <= 1 | is.na(father_lname)]
bunmd[, miss_mother  := nchar(mother_lname) <= 1 | is.na(mother_lname)]
bunmd[, miss_parent  := miss_father | miss_mother]

## ============================================================
## Marginal and joint contribution of each filter
## ============================================================

cat("\n=== Marginal missingness within n2 ===\n")
marg <- data.table(
    filter = c("bpl", "race", "socstate", "age",
               "zip", "lname", "father_lname", "mother_lname",
               "any parent"),
    n_missing = c(sum(bunmd$miss_bpl), sum(bunmd$miss_race),
                  sum(bunmd$miss_socst), sum(bunmd$miss_age),
                  sum(bunmd$miss_zip), sum(bunmd$miss_lname),
                  sum(bunmd$miss_father), sum(bunmd$miss_mother),
                  sum(bunmd$miss_parent)))
marg[, pct := round(100 * n_missing / nrow(bunmd), 2)]
print(marg)

## What share of the n2 -> n3 drop is ONLY due to parent names?
## i.e. how many records would pass if we removed the parent-name filter
## but kept all the other filters in place?

other_ok <- bunmd[!miss_bpl & !miss_race & !miss_socst &
                  !miss_age & !miss_zip & !miss_lname]

cat(sprintf("\nn3_other_only (pass all non-parent filters): %s\n",
            format(nrow(other_ok), big.mark = ",")))

n3_both <- nrow(other_ok[miss_parent == FALSE])
cat(sprintf("n3 (pass all incl. parents):                  %s\n",
            format(n3_both, big.mark = ",")))

lost_to_parents <- nrow(other_ok) - n3_both
cat(sprintf("Lost ONLY to missing parent names:            %s (%.1f%% of n2)\n",
            format(lost_to_parents, big.mark = ","),
            100 * lost_to_parents / nrow(bunmd)))

## ============================================================
## Who are the parent-name-missing individuals?
## (Among those who pass all OTHER filters)
## ============================================================

lost <- other_ok[miss_parent == TRUE]
kept <- other_ok[miss_parent == FALSE]

cat("\n=== Death-year distribution: lost vs kept ===\n")
dcmp <- rbind(
    data.table(group = "lost", year = lost$dyear),
    data.table(group = "kept", year = kept$dyear))
dcmp <- dcmp[!is.na(year)]
dcmp[, bucket := cut(year,
                     breaks = c(-Inf, 1970, 1980, 1988, 1995, 2000, 2005, Inf),
                     labels = c("<=1970", "1971-80", "1981-87",
                                "1988-94", "1995-99", "2000-04", ">=2005"))]
tab <- dcast(dcmp[, .N, by = .(group, bucket)], bucket ~ group,
             value.var = "N", fill = 0)
tab[, pct_lost := round(100 * lost / (lost + kept), 1)]
print(tab)

cat("\n=== Application-year distribution: lost vs kept ===\n")
acmp <- rbind(
    data.table(group = "lost", year = lost$year_first_application),
    data.table(group = "kept", year = kept$year_first_application))
acmp[, bucket := cut(year,
                     breaks = c(1935, 1940, 1945, 1950, 1955,
                                1960, 1965, 1970),
                     labels = c("1936-40", "1941-45", "1946-50",
                                "1951-55", "1956-60", "1961-65", "1966-70"))]
tab_app <- dcast(acmp[, .N, by = .(group, bucket)], bucket ~ group,
                 value.var = "N", fill = 0)
tab_app[, pct_lost := round(100 * lost / (lost + kept), 1)]
print(tab_app)

cat("\n=== Foreign-born status: lost vs kept ===\n")
lost[, foreign := bpl >= 15000]
kept[, foreign := bpl >= 15000]
fb_tab <- data.table(
    group = c("lost", "kept"),
    n_total    = c(nrow(lost), nrow(kept)),
    n_foreign  = c(sum(lost$foreign, na.rm = TRUE),
                    sum(kept$foreign, na.rm = TRUE)))
fb_tab[, pct_foreign := round(100 * n_foreign / n_total, 1)]
print(fb_tab)

## ============================================================
## Among foreign-born only: who do we lose?
## ============================================================

cat("\n=== Lost foreign-born, by origin ===\n")
lost_fb <- lost[foreign == TRUE]
kept_fb <- kept[foreign == TRUE]

orig <- function(dt) {
    dt[, origin := NA_character_]
    dt[bpl_string == "Italy",                 origin := "Italy"]
    dt[bpl_string == "Greece",                origin := "Greece"]
    dt[bpl_string == "Turkey Greece",         origin := "Greece"]
    dt[grepl("Germany", bpl_string),           origin := "Germany"]
    dt[bpl_string == "Poland",                origin := "Poland"]
    dt[bpl_string == "Austria-Hungary",        origin := "Hungary"]
    dt[bpl_string == "Austria",               origin := "Austria"]
    dt[grepl("Russia", bpl_string),            origin := "Russia"]
    dt[bpl_string == "Japan",                 origin := "Japan"]
    dt[bpl_string == "China",                 origin := "China"]
    dt[bpl_string == "Egypt/United Arab Rep.", origin := "Egypt"]
    dt[bpl_string == "Iran",                  origin := "Iran"]
    dt[bpl_string == "Ireland",               origin := "Ireland"]
    dt[bpl_string == "Mexico",                origin := "Mexico"]
    dt[bpl_string == "Canada",                origin := "Canada"]
    dt[bpl_string == "England",               origin := "England"]
    dt[bpl_string == "Cuba",                  origin := "Cuba"]
    dt[bpl_string == "Philippines",           origin := "Philippines"]
    dt
}
orig(lost_fb); orig(kept_fb)

origin_cmp <- merge(
    lost_fb[!is.na(origin), .(lost = .N), by = origin],
    kept_fb[!is.na(origin), .(kept = .N), by = origin],
    by = "origin", all = TRUE)
origin_cmp[is.na(lost), lost := 0][is.na(kept), kept := 0]
origin_cmp[, total := lost + kept]
origin_cmp[, pct_lost := round(100 * lost / total, 1)]
origin_cmp <- origin_cmp[order(-total)]
print(origin_cmp)

## ============================================================
## Death-year distribution among LOST foreign-born (11 origins)
## ============================================================

selected_11 <- c("Italy","Greece","Germany","Poland","Hungary",
                 "Austria","Russia","Japan","China","Egypt","Iran")

cat("\n=== Lost vs kept in the 11 analysis origins, by dyear bucket ===\n")
sub_lost <- lost_fb[origin %in% selected_11]
sub_kept <- kept_fb[origin %in% selected_11]
sub_lost[, bucket := cut(dyear,
                          breaks = c(-Inf, 1970, 1980, 1988, 1995, 2000, 2005, Inf),
                          labels = c("<=1970","1971-80","1981-87",
                                     "1988-94","1995-99","2000-04",">=2005"))]
sub_kept[, bucket := cut(dyear,
                          breaks = c(-Inf, 1970, 1980, 1988, 1995, 2000, 2005, Inf),
                          labels = c("<=1970","1971-80","1981-87",
                                     "1988-94","1995-99","2000-04",">=2005"))]
bt <- merge(sub_lost[, .(lost = .N), by = bucket],
            sub_kept[, .(kept = .N), by = bucket],
            by = "bucket", all = TRUE)
bt[is.na(lost), lost := 0][is.na(kept), kept := 0]
bt[, pct_lost := round(100 * lost / (lost + kept), 1)]
print(bt[order(bucket)])

## Save headline numbers
out <- data.table(
    metric = c("n2_male_app_36_70",
               "n2_missing_father", "n2_missing_mother",
               "n2_missing_any_parent",
               "pass_all_other_filters",
               "lost_ONLY_to_missing_parents",
               "lost_to_parents_foreign_born",
               "lost_to_parents_11_origins"),
    N = c(nrow(bunmd),
          sum(bunmd$miss_father), sum(bunmd$miss_mother),
          sum(bunmd$miss_parent),
          nrow(other_ok),
          lost_to_parents,
          nrow(lost_fb),
          nrow(lost_fb[origin %in% selected_11])))
fwrite(out, "data/bunmd_parents_missingness.csv")
cat("\nSaved data/bunmd_parents_missingness.csv\n")
