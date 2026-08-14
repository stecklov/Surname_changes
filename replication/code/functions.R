## functions.R
##
## Shared constants and helpers, sourced by every script in code/.
## Everything here was previously duplicated across the pipeline: the name
## cleaner appeared in five scripts and the birthplace-to-origin map in seven,
## which is how they drifted apart.

library(data.table)

## ------------------------------------------------------------
## External inputs
## ------------------------------------------------------------
## Both are too large or too restricted to ship. See README.md for how to
## obtain them. Point these elsewhere if you keep them outside the package.
BUNMD_CSV <- "data/raw/bunmd_v2.csv"
OASDI_CSV <- "data/raw/oasdi_zip05_combined_new.csv"

## Columns read from the BUNMD. The full file is 7 GB and 49M rows, so
## restricting the read is what makes a single pass affordable.
BUNMD_VARS <- c("ssn", "zip_residence", "lname", "fname", "byear",
                "socstate", "socstate_string", "sex",
                "bpl", "bpl_string",
                "father_lname", "father_fname", "mother_lname",
                "race_first", "number_apps",
                "age_first_application", "death_age", "ccweight")

## ------------------------------------------------------------
## The 11 analysis origins
## ------------------------------------------------------------
## Chosen as the origin groups large enough to support origin-specific
## estimates. Ireland and the Netherlands are labelled by assign_origin()
## but excluded here: Irish surnames are English-language and Dutch ones
## overlap heavily with German and English, so the English/ethnic
## distinction the classifier draws is not meaningful for either. Table S1
## reports both alongside the other excluded origins.
ORIGINS_11 <- c("Italy", "Greece", "Germany", "Poland", "Hungary",
                "Austria", "Russia", "Japan", "China", "Egypt", "Iran")

## Figure 1 / robustness-table ordering (highest English-changer rate first).
ORIGIN_ORDER <- c("Austria", "China", "Poland", "Russia", "Hungary",
                  "Egypt", "Iran", "Germany", "Greece", "Japan", "Italy")

## Foreign-born cutoff. The BUNMD codes birthplace with the detailed 5-digit
## IPUMS BPLD scheme rather than the condensed 3-digit BPL: US states run to
## about 09900 and US territories occupy 10000-14999, so everything at 15000
## and above is foreign-born.
FOREIGN_BPL_MIN <- 15000

## Collapse BUNMD birthplace strings onto the paper's origin categories.
## Several strings collapse: the various German and Russian codes are matched
## by pattern, Austria-Hungary is assigned to Hungary, and Turkey Greece
## joins Greece.
##
## One map, used everywhere. An earlier version of the pipeline built the
## regression sample from a variant that omitted the Turkey Greece string,
## so 2,336 Greek applicants were in Figure 1 but not in Tables S10-S11 or
## Figure 3.
assign_origin <- function(dt) {
    dt[bpl_string == "Iran", origin := "Iran"]
    dt[bpl_string == "Egypt/United Arab Rep.", origin := "Egypt"]
    dt[bpl_string == "Italy", origin := "Italy"]
    dt[bpl_string == "Greece", origin := "Greece"]
    dt[grepl("Germany", bpl_string), origin := "Germany"]
    dt[bpl_string == "Poland", origin := "Poland"]
    dt[bpl_string == "Austria-Hungary", origin := "Hungary"]
    dt[bpl_string == "Austria", origin := "Austria"]
    dt[grepl("Russia", bpl_string), origin := "Russia"]
    dt[bpl_string == "Japan", origin := "Japan"]
    dt[bpl_string == "China", origin := "China"]
    dt[bpl_string == "Ireland", origin := "Ireland"]
    dt[bpl_string == "Netherlands", origin := "Netherlands"]
    dt[bpl_string == "Turkey Greece", origin := "Greece"]
    invisible(dt)
}

## Applicants must be placeable in a census division, which is a covariate in
## the regression and the unit of Figure 2. This keeps the 50 states and DC and
## drops the handful who applied from Puerto Rico, Guam, American Samoa or the
## US Virgin Islands. Applied wherever the analysis sample is defined, so every
## downstream sample covers one universe.
in_census_division <- function(dt) dt[socstate_string %in% DIVISION_LOOKUP$state]

## Race-based exclusions. These records are often American expatriates,
## missionaries and servicemen abroad rather than immigrants; their English
## surnames would inflate the origin's change rate. race_first: 1 = White,
## 2 = Black.
drop_on_race <- function(dt) {
    dt[!(race_first == 2 |
         (origin %in% c("Japan", "China") & race_first == 1))]
}

## ------------------------------------------------------------
## Surname cleaning
## ------------------------------------------------------------
## Strips generational suffixes, punctuation and IPUMS transcriber marks,
## and drops anything under three characters. Applied identically to own,
## father's and mother's surnames, and to the England-1851 corpus.
clean_last_names <- function(w) {
    w[w == "" | w == "UNK" | w == "UNKNOWN"] <- NA
    w <- gsub(" (JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("(JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("[-'/*%]", "", w)   # dash, apostrophe, slash, asterisk, percent
    w <- gsub("\\?+", "", w)      # ? marks (IPUMS transcriber uncertainty)
    w <- gsub(" ", "", w)         # remove spaces
    w[!is.na(w) & nchar(w) < 3] <- NA
    w
}

## ------------------------------------------------------------
## Classifier pieces
## ------------------------------------------------------------
## English Name Index: pooling the England-1851 corpus with one origin's own
## father surnames, the share of bearers of a surname who are English. Only
## defined for surnames seen at least five times in the pooled corpus; the
## n-gram classifier covers the rest.
##
## Overlap cleaning is deliberately NOT applied here, unlike the n-gram
## profiles. The ENI's whole purpose is p_eng / (p_eng + p_origin) per
## surname; dropping the overlap names would force that ratio to 0 or 1 and
## degrade the classifier to a binary "is the name in the 1851 list".
eni_vector <- function(eng_names_dt, father_names, org, min_cell = 5) {
    pool <- rbind(eng_names_dt,
                  data.table(origin = org,
                             lname = father_names[!is.na(father_names)]))
    pool[, english := origin == "england_1851"]
    tt <- pool[, table(lname, english)]
    ptt <- prop.table(tt, 2)
    vec <- ptt[, "TRUE"] / (ptt[, "TRUE"] + ptt[, "FALSE"])
    vec[rowSums(tt) >= min_cell]
}

## Assign the four change types the paper names (main text, Estimation):
##   no_change        father and son share a surname that reads as ethnic
##   ethnic_changer   surname changed, but still reads as ethnic
##   english_changer  surname changed to one that reads as English
##   pre_changer      father and son share a surname that already reads as
##                    English, so any change predates the father's record
##
## `tilde` and `eni_hat` name the columns holding the hybrid classification
## and the ENI-only classification, so 04_robustness.R can re-run this on
## alternative-threshold columns without copying the logic.
assign_change_type <- function(dt, origins, out = "change_type",
                               tilde = "origin_tilde",
                               eni_hat = "eni_origin_hat") {
    dt[, (out) := NA_character_]
    for (org in origins) {
        this    <- dt$origin == org
        changed <- dt$mismatch
        eng     <- dt[[tilde]] == "england_1851"
        own     <- dt[[tilde]] == org

        dt[which(this & !changed & own), (out) := "no_change"]
        dt[which(this &  changed & own), (out) := "ethnic_changer"]
        dt[which(this &  changed & eng), (out) := "english_changer"]

        ## Unchanged but English-looking: a pre_changer only if the surname
        ## is one that observed changers actually moved to, or the ENI
        ## itself calls it English.
        dest_names <- dt$lname[which(this & changed & eng)]
        pre_rows <- which(this & !changed & eng)
        if (length(pre_rows) > 0) {
            is_pre <- dt$lname[pre_rows] %in% dest_names |
                      (!is.na(dt[[eni_hat]][pre_rows]) &
                       dt[[eni_hat]][pre_rows] == "england_1851")
            dt[pre_rows[is_pre],  (out) := "pre_changer"]
            dt[pre_rows[!is_pre], (out) := "no_change"]
        }
    }
    invisible(dt)
}

## ------------------------------------------------------------
## Lookups used by both the map (Figure 2) and the regression
## ------------------------------------------------------------
DIVISION_LOOKUP <- data.table(
    state = c(
        "Connecticut", "Maine", "Massachusetts", "New Hampshire",
        "Rhode Island", "Vermont",
        "New Jersey", "New York", "Pennsylvania",
        "Illinois", "Indiana", "Michigan", "Ohio", "Wisconsin",
        "Iowa", "Kansas", "Minnesota", "Missouri", "Nebraska",
        "North Dakota", "South Dakota",
        "Delaware", "District of Columbia", "Florida", "Georgia",
        "Maryland", "North Carolina", "South Carolina", "Virginia",
        "West Virginia",
        "Alabama", "Kentucky", "Mississippi", "Tennessee",
        "Arkansas", "Louisiana", "Oklahoma", "Texas",
        "Arizona", "Colorado", "Idaho", "Montana", "Nevada",
        "New Mexico", "Utah", "Wyoming",
        "Alaska", "California", "Hawaii", "Oregon", "Washington"),
    census_division = c(
        rep("New England", 6), rep("Mid-Atlantic", 3),
        rep("East North Central", 5), rep("West North Central", 7),
        rep("South Atlantic", 9), rep("East South Central", 4),
        rep("West South Central", 4), rep("Mountain", 8),
        rep("Pacific", 5)))

## Distinctive Jewish Names, 36 surnames per Chiswick (2009) / Sheskin (1998).
DJN_NAMES <- c("BERMAN", "CAPLAN", "COHEN", "EPSTEIN", "FELDMAN",
               "FREEDMAN", "FRIEDMAN", "GOLDBERG", "GOLDMAN", "GOLDSTEIN",
               "GOODMAN", "GREENBERG", "GROSS", "GROSSMAN", "JACOBS",
               "JAFFE", "KAHN", "KAPLAN", "KATZ", "KOHN",
               "LEVIN", "LEVINE", "LEVINSON", "LEVY", "LIEBERMAN",
               "ROSEN", "ROSENBERG", "ROSENTHAL", "RUBIN", "SCHWARTZ",
               "SHAPIRO", "SIEGEL", "SILVERMAN", "STERN", "WEINSTEIN",
               "WEISS")

## ------------------------------------------------------------
## Formatting helpers for the LaTeX tables
## ------------------------------------------------------------
fmt_int <- function(x) formatC(x, format = "d", big.mark = ",")
fmt_int_tex <- function(x) formatC(x, format = "d", big.mark = "{,}")
fmt_pct <- function(x, d = 1) formatC(100 * x, digits = d, format = "f")
