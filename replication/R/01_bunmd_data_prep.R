## 01_bunmd_data_prep.R
##
## Step 1 of the pipeline. Reduces the full BUNMD to the analytic population:
## foreign-born men who applied for a Social Security number between 1936 and
## 1970, from the 11 origin countries studied in the paper, with the parental
## name fields the analysis depends on.
##
## Birthplace strings are collapsed into the paper's origin categories here
## (Austria-Hungary counts as Hungary, the several German and Russian codes
## are combined, Turkey Greece joins Greece), and race-based exclusions are
## applied so that each origin group is comparable with the census.
##
## Input:   BUNMD v2 (location resolved by R/config.R)
## Output:  data/bunmd_foreign.csv -- one row per applicant, carrying own and
##          parental names, birthplace, origin, ZIP and application year, plus
##          a mismatch flag marking father-son surname differences.
## Runtime: a few minutes; the source file is several GB.

library(data.table)

## Input locations (BUNMD_CSV, OASDI_CSV) -- see R/config.R
source("R/config.R")

## Columns read from the BUNMD. Restricting the read matters: the full file
## is several GB and only these fields are used downstream.
myvars <- c("ssn",
            "zip_residence", "lname", "fname",
            "byear",
            "socstate",
            "sex",
            "bpl", "bpl_string", "socstate_string",
            "father_lname", "father_fname",
            "race_first",
            "mother_lname",
            "number_apps",
            "ccweight",
            "age_first_application",
            "death_age")

if(!exists("bunmd_orig"))
    bunmd_orig <- fread(BUNMD_CSV,
                        select = myvars)





## The sample funnel. n0..n5 track how many records survive each restriction;
## 15_bunmd_funnel_counts.R reports the same sequence as SI Table S1.

bunmd <- bunmd_orig
n0 = nrow(bunmd) ## full BUNMD

## Men only. The analysis follows father-son surname transmission, and
## women's surnames change at marriage for reasons unrelated to ethnicity.
bunmd <- bunmd[sex == 1]
n1 = nrow(bunmd)

## Applications between 1936, when Social Security began, and 1970. The
## application year is not recorded directly and is reconstructed from birth
## year plus age at first application.
bunmd[, year_first_application := byear + age_first_application]
bunmd <- bunmd[year_first_application %in% 1936:1970]
n2 = nrow(bunmd)

## Require the fields the analysis depends on: birthplace, race, state,
## residence ZIP, and own, father's and mother's surnames. The ZIP
## requirement is much the largest of these; 15c_zip_missing_changers.R
## checks whether dropping those records biases the change rate.
bunmd <- bunmd[!is.na(bpl) &
               !is.na(race_first) &
               !is.na(socstate) &
               !is.na(age_first_application) &
               !is.na(zip_residence) &
               zip_residence != "" &
               nchar(lname) > 1 &
               nchar(father_lname) > 1 &
               nchar(mother_lname) > 1]
n3 = nrow(bunmd)

## Foreign-born selection. The BUNMD codes birthplace with the detailed
## 5-digit IPUMS BPLD scheme rather than the condensed 3-digit BPL, so the
## cutoff is 15000: US states run to about 09900 and US territories occupy
## 10000-14999, leaving everything at 15000 and above foreign-born.

bunmd <- bunmd[bpl >= 15000]
n4 <- nrow(bunmd) ## restricting to foreign

cbind(c(n1, n2, n3, n4))

tt = table(bunmd$bpl_string)

## Origin groups. Birthplace strings are mapped onto the 11 origins analysed
## in the paper, chosen as the groups large enough to support origin-specific
## estimates. Several strings collapse: the various German and Russian codes
## are matched by pattern, Austria-Hungary is assigned to Hungary, and Turkey
## Greece joins Greece.
##
## Ireland and Netherlands are labelled here but excluded from the analysis
## downstream -- Ireland because English-language surnames make the
## English/ethnic distinction meaningless, Netherlands for the same reason to
## a lesser degree. Keeping them labelled at this stage lets the later scripts
## drop them explicitly rather than silently.
bunmd[bpl_string == "Iran", origin := "Iran"]
bunmd[bpl_string == "Egypt/United Arab Rep.", origin := "Egypt"]
bunmd[bpl_string == "Italy", origin := "Italy"]
bunmd[bpl_string == "Greece", origin := "Greece"]
bunmd[grepl("Germany", bpl_string), origin := "Germany"]
bunmd[bpl_string == "Poland", origin := "Poland"]
bunmd[bpl_string == "Austria-Hungary", origin := "Hungary"]
bunmd[bpl_string == "Austria", origin := "Austria"]
bunmd[grepl("Russia", bpl_string), origin := "Russia"]
bunmd[bpl_string == "Netherlands", origin := "Netherlands"]
## bunmd[bpl_string == "Mexico", origin := "Mexico"], dropped because too complicated
bunmd[bpl_string == "Japan", origin := "Japan"]
bunmd[bpl_string == "China", origin := "China"]
bunmd[bpl_string == "Ireland", origin := "Ireland"]
bunmd[bpl_string %in% c("Greece", "Turkey Greece"), origin := "Greece"]

n5 = nrow(bunmd[!is.na(origin) & origin != "Ireland"])

## Race-based exclusions. Both drops remove the same kind of person: someone
## born abroad to American parents rather than an immigrant from that origin.
## Being born in Germany or Japan makes you foreign-born in these records
## whether your parents were German, or American servicemen and expatriates
## stationed there.
##
## Black applicants are dropped from every origin, and White applicants from
## Japan and China, because in each case they are largely the children of
## American military personnel, expatriates and missionaries abroad. Their
## surnames are already English, so leaving them in would count them as
## members of the origin group and inflate its apparent English-changer rate.
##
## race_first codes: 1 = White, 2 = Black, 3 = Asian, 4/5/6 = other.

bunmd[, todrop := FALSE]
bunmd[race_first == 2, todrop := TRUE]
bunmd[origin %in% c("Japan", "China") & race_first == 1, todrop := TRUE]

bunmd <- bunmd[todrop == FALSE]

bunmd_foreign <- bunmd[!is.na(origin)]

fwrite(bunmd_foreign, "data/bunmd_foreign.csv")
cat(sprintf("Wrote data/bunmd_foreign.csv: %d applicants across %d origins\n",
            nrow(bunmd_foreign), uniqueN(bunmd_foreign$origin)))
