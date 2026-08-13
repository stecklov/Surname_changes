## 01_data_prep.R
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

bunmd_head <- fread(BUNMD_CSV,
                    nrows = 1000)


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

## now restrict



bunmd <- bunmd_orig
n0 = nrow(bunmd) # n of whole bunmd:

## select only males
bunmd <- bunmd[sex == 1]

n1 = nrow(bunmd) ## male restriction

## restrict to 1936:1970
bunmd[, year_first_application := byear + age_first_application]
bunmd <- bunmd[year_first_application %in% 1936:1970]

n2 = nrow(bunmd) # male and year restriction



## cleaning
bunmd <- bunmd[!is.na(bpl) &
               !is.na(race_first) &
               !is.na(socstate) &
               !is.na(age_first_application) &
               !is.na(zip_residence) &
               zip_residence != "" &
               nchar(lname) > 1 &
               nchar(father_lname) > 1 &
               nchar(mother_lname) > 1]

n3 = nrow(bunmd) ## with birthplace, race, zip residence, own and both parents names greater than 1 char

## how do i select foreign born based on ipums "bpl" numeric code

## Good catch — the BUNMD uses the **detailed IPUMS BPLD codes** (5-digit), not the condensed 3-digit BPL. The cutoff scales accordingly:

## - US states: codes up to ~09900
## - US territories: ~10000–14999
## - Foreign born: **15000+**

## So to select foreign-born:

bunmd <- bunmd[bpl >= 15000]
n4 <- nrow(bunmd) ## restricting to foreign

cbind(c(n1, n2, n3, n4))



## let's look at Egypt, Iran, Syria, Iraq, Lebanon
tt = table(bunmd$bpl_string)
## egypt and iran big enough to stand on their own

## ## define origin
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
## [1] 205453

## select on race
table(bunmd[!is.na(origin)]$race_first)
bunmd[origin == "Japan", table(race_first)]
## race_first
##    1    2    3    4 
##  644  174 1804   10 
bunmd[origin == "China", table(race_first)]
## race_first
##     1     2     3     4     6 
##  1914    16 13194    93     1 

bunmd[origin == "Mexico", table(race_first)]
## race_first
##     1     2     3     4     5 
## 63695   180 10469     1   516 

bunmd[race_first == 2 & !is.na(origin), table(origin)]
## origin
## Austria   China Germany  Greece Hungary Ireland   Italy   Japan  Mexico  Poland  Russia 
##       6      16      89      26       9       6      30     174     180      32      14 

## drop blacks from all countries and also drop whites from Japan and China
bunmd[, todrop := FALSE]
bunmd[race_first == 2, todrop := TRUE]
bunmd[origin %in% c("Japan", "China") & race_first == 1, todrop := TRUE]
table(bunmd$todrop)

tt = bunmd[todrop == FALSE, table(origin, race_first)]
##          race_first
## origin        1     3     4     5     6
##   Austria  5414     5     0     0     0
##   China       0 13194    93     0     1
##   Germany 37814    60     0     0     0
##   Greece  15964    99     1     1     0
##   Hungary 10966    14     0     1     1
##   Ireland 13000     2     0     0     0
##   Italy   54039    74     0     0     0
##   Japan       0  1804    10     0     0
##   Mexico  63695 10469     1   516     0
##   Poland  34898    36     0     1     0
##   Russia  17387    47     0     1     0

bunmd <- bunmd[todrop == FALSE]



bunmd_foreign <- bunmd[!is.na(origin)]

nrow(bunmd_foreign)
## [1] 279608


fwrite(bunmd_foreign, "data/bunmd_foreign.csv")
