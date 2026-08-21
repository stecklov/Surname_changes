## functions.R
## PURPOSE: definitions used by more than one script. Sourced, never run.
##
##   clean_last_names()   01, 02
##   assign_origin()      01, 04
##   classify_surnames()  02, 04
##   ORIGINS              01, 02, 03, 05, 06
##   division_of          01, 03
##   DJN_NAMES            03


## Surname cleaning: strip generational suffixes, punctuation, spaces and the
## "?" that marks transcriber uncertainty; NA below three characters.
## Applied to sample surnames in 01 and to the England corpus in 02. It must be
## the same rule in both: names are compared across the two, so a rule applied
## to one side only leaves corpus entries no sample name can match.
clean_last_names <- function(w) {
    w[w == "" | w == "UNK" | w == "UNKNOWN"] <- NA
    w <- gsub(" (JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("(JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("[-'/*%]", "", w)   # dash, apostrophe, slash, asterisk, percent
    w <- gsub("\\?+", "", w)      # transcriber uncertainty
    w <- gsub(" ", "", w)
    w[!is.na(w) & nchar(w) < 3] <- NA
    w
}


## The 11 birthplaces analysed, sorted so loops run in a fixed order.
ORIGINS <- c("Austria", "China", "Egypt", "Germany", "Greece", "Hungary",
             "Iran", "Italy", "Japan", "Poland", "Russia")


## State name to census division. state.division covers the 50 states; DC is
## absent and belongs to South Atlantic. Base R's "Middle Atlantic" is renamed
## "Mid-Atlantic" on use, to match the paper.
division_of <- c(as.character(state.division), "South Atlantic")
names(division_of) <- c(state.name, "District of Columbia")


## Map BUNMD bpl_string to the 11 origins. Germany and Russia need pattern
## matches (several codes each); Austria-Hungary is coded Hungary, and
## "Turkey Greece" Greece. The only place origin is defined.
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
    invisible(dt)   # modifies by reference; invisible so a bare call is silent
}


## Classify surnames as "english" or "ethnic" for one origin.
##
##   surnames        character vector of any length
##   this_origin     one origin; both instruments are fitted per origin
##   ngram_profiles  textcat profile db, written by 02
##   bsi_by_origin   list of named BSI vectors, written by 02
##
## Returns a vector the same length as `surnames`, aligned position by position.
## The instruments are arguments, not globals, so 04 can score held-back records
## with the same fitted classifier.
##
##   surname
##     |
##     |  scored by BSI?  (>= BSI_MIN_BEARERS pooled bearers)
##     |
##     +-- yes --> BSI > bsi_cutoff ? --+-- yes --> "english"
##     |  ~1/3                          |
##     |                                +-- no  --> "ethnic"
##     |
##     +-- no  --> n-gram: which profile fits better?
##        ~2/3     |
##                 +-- england_1851 ------------> "english"
##                 +-- this_origin  ------------> "ethnic"
##                 +-- exact tie, textcat gives
##                     NA ---------------------> "ethnic"   <- the default
##
##   NA surname -----------------------------------> NA
##
## BSI reaches about a third of changers, not all of them: a surname needs five
## pooled bearers to be scored, so the n-gram carries the rest. The n-gram in
## turn returns NA when a name is exactly equidistant from the two profiles,
## which happens for a handful of names and is why the default matters.
##
## Read top-down. The code below runs in the opposite order, assigning the
## default first and letting the n-gram and then BSI overwrite it, so the last
## assignment wins. Same rule, expressed as a ladder.
classify_surnames <- function(surnames, this_origin,
                              ngram_profiles, bsi_by_origin,
                              bsi_cutoff = 0.5) {

    ## Default. Unresolved names stay ethnic, making the rate a lower bound.
    classification <- rep("ethnic", length(surnames))

    ## n-gram: scores letter patterns against the England and origin profiles,
    ## returns the better fit or NA. Covers names too rare for BSI.
    ngram_class <- textcat::textcat(
        surnames, p = ngram_profiles[c("england_1851", this_origin)])
    classification[!is.na(ngram_class) & ngram_class == "england_1851"] <- "english"

    ## BSI overrules the n-gram where it has a value; counted bearers beat
    ## inferred spelling. Lookup returns NA for names absent from the index.
    bsi     <- bsi_by_origin[[this_origin]][surnames]
    has_bsi <- !is.na(bsi)
    classification[has_bsi] <- ifelse(bsi[has_bsi] > bsi_cutoff,
                                      "english", "ethnic")

    ## Missing surname, no classification. Without this it keeps the default.
    classification[is.na(surnames)] <- NA_character_

    classification
}


## Distinctive Jewish Names, 36 surnames, Chiswick (2009) / Sheskin (1998).
DJN_NAMES <- c("BERMAN", "CAPLAN", "COHEN", "EPSTEIN", "FELDMAN",
               "FREEDMAN", "FRIEDMAN", "GOLDBERG", "GOLDMAN", "GOLDSTEIN",
               "GOODMAN", "GREENBERG", "GROSS", "GROSSMAN", "JACOBS",
               "JAFFE", "KAHN", "KAPLAN", "KATZ", "KOHN",
               "LEVIN", "LEVINE", "LEVINSON", "LEVY", "LIEBERMAN",
               "ROSEN", "ROSENBERG", "ROSENTHAL", "RUBIN", "SCHWARTZ",
               "SHAPIRO", "SIEGEL", "SILVERMAN", "STERN", "WEINSTEIN",
               "WEISS")
