## functions.R -- shared constants and helpers, sourced by 01, 02 and 03.
##
## Only things more than one script needs live here. Everything else stays in the
## script that uses it.
##
##   clean_last_names()  01 (sample) and 02 (England corpus)
##   assign_origin()     01 (the 11 origins) and 04 (who was excluded)
##   ORIGINS             01, 02, 03
##   division_of         01 (assigns divisions) and 03 (colours the map)
##   DJN_NAMES           03 (main text) and the SI


## Surname cleaning. Strips generational suffixes, punctuation, spaces and the
## "?" marks that flag transcriber uncertainty, then drops anything shorter than
## three characters to NA.
##
## Applied to the applicant's, his father's and his mother's surnames in 01, and
## to the England-1851 corpus in 02. It has to be the same function in both
## places: the corpus and the sample are compared name against name, so a rule
## applied to one and not the other creates corpus entries that no sample name
## can ever match.
clean_last_names <- function(w) {
    w[w == "" | w == "UNK" | w == "UNKNOWN"] <- NA
    w <- gsub(" (JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("(JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("[-'/*%]", "", w)   # dash, apostrophe, slash, asterisk, percent
    w <- gsub("\\?+", "", w)      # ? marks (transcriber uncertainty)
    w <- gsub(" ", "", w)         # remove spaces
    w[!is.na(w) & nchar(w) < 3] <- NA
    w
}


## The 11 birthplaces analysed. Sorted, so any loop over them runs in a fixed
## order regardless of how the rows happen to be arranged.
ORIGINS <- c("Austria", "China", "Egypt", "Germany", "Greece", "Hungary",
             "Iran", "Italy", "Japan", "Poland", "Russia")


## State name -> census division. Base R carries the 9-division mapping for the
## 50 states in state.division; DC is absent from it and belongs to South
## Atlantic. Base R calls the New York / New Jersey / Pennsylvania division
## "Middle Atlantic" and the paper calls it "Mid-Atlantic", so rename on use.
##
## Shared because 01 assigns each applicant a division and 03 colours the map by
## the same divisions -- two mappings that disagreed would put an applicant in
## one division and his state in another.
division_of <- c(as.character(state.division), "South Atlantic")
names(division_of) <- c(state.name, "District of Columbia")


## origin: the 11 birthplaces analysed, from BUNMD's bpl_string. Germany and
## Russia need pattern matches (several codes each); Austria-Hungary is coded to
## Hungary and "Turkey Greece" to Greece. This is the ONLY place origin is
## defined -- a second, slightly different version of this map is how an earlier
## draft ended up with more Greeks in Figure 1 than in the regression.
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
    dt[bpl_string == "Turkey Greece", origin := "Greece"]
    invisible(dt)   ## modifies by reference; invisible so a bare
                    ## assign_origin(d) call does not print the whole table
}


## ------------------------------------------------------------
## The classifier
## ------------------------------------------------------------
## Classify a vector of surnames as "english" or "ethnic", for one origin.
##
##   surnames       a character VECTOR, any length
##   this_origin    a single origin, e.g. "Italy" -- both instruments are built
##                  per origin, so the origin has to be passed in
##   ngram_profiles textcat profile db, from 02
##   bsi_by_origin  list of named BSI vectors, from 02
##
## Returns a character vector the same length as `surnames`, aligned with it
## position by position, so it assigns straight back into a column.
##
## The instruments are arguments rather than globals because 02 builds them and
## 04 reloads them from disk to score the zip-missing records with the SAME
## classifier, unrefitted. A second copy of this logic is how a pipeline ends up
## with two classifiers that quietly disagree.
##
## The three assignments are a precedence ladder, weakest first: each overwrites
## the one above wherever it has something to say.
classify_surnames <- function(surnames, this_origin,
                              ngram_profiles, bsi_by_origin,
                              bsi_cutoff = 0.5) {

    ## (1) Default. Anything neither instrument resolves stays ethnic, which is
    ##     what makes the English-changer rate a lower bound.
    classification <- rep("ethnic", length(surnames))

    ## (2) The n-gram model scores each name's letter patterns against two
    ##     profiles, England and this origin, and returns whichever fits better
    ##     (or NA if it cannot tell). It has an opinion about every name,
    ##     including ones far too rare for BSI.
    ngram_class <- textcat::textcat(
        surnames, p = ngram_profiles[c("england_1851", this_origin)])
    classification[!is.na(ngram_class) & ngram_class == "england_1851"] <- "english"

    ## (3) BSI overrules the n-gram wherever it has a value. Looking up a named
    ##     vector by name returns NA for anything absent, so `has_bsi` marks the
    ##     names common enough to have been scored.
    ##
    ##     Counting actual bearers beats inferring from spelling, so BSI goes
    ##     last and wins. LUCAS is the case in point: the n-gram reads it as
    ##     Italian, BSI finds every bearer in the English corpus (1.00), and it
    ##     classifies as english.
    bsi     <- bsi_by_origin[[this_origin]][surnames]
    has_bsi <- !is.na(bsi)
    classification[has_bsi] <- ifelse(bsi[has_bsi] > bsi_cutoff,
                                      "english", "ethnic")

    ## (4) A missing surname has no classification. Without this it would keep
    ##     the "ethnic" from line 1 and be counted as a real result.
    classification[is.na(surnames)] <- NA_character_

    classification
}


## Distinctive Jewish Names: 36 surnames, per Chiswick (2009) / Sheskin (1998).
## Used for the DJN passage in the main text and its SI table.
DJN_NAMES <- c("BERMAN", "CAPLAN", "COHEN", "EPSTEIN", "FELDMAN",
               "FREEDMAN", "FRIEDMAN", "GOLDBERG", "GOLDMAN", "GOLDSTEIN",
               "GOODMAN", "GREENBERG", "GROSS", "GROSSMAN", "JACOBS",
               "JAFFE", "KAHN", "KAPLAN", "KATZ", "KOHN",
               "LEVIN", "LEVINE", "LEVINSON", "LEVY", "LIEBERMAN",
               "ROSEN", "ROSENBERG", "ROSENTHAL", "RUBIN", "SCHWARTZ",
               "SHAPIRO", "SIEGEL", "SILVERMAN", "STERN", "WEINSTEIN",
               "WEISS")
