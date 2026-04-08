## get the data and clean the names from bunmd

## outputs: fname, lname, father_fname, father_lname, mother_lname, zipcode, bpl_string, "origin" (including combining gorups),

## mismatch for later


library(data.table)

bunmd_head <- fread("~/Data/bunmd/bunmd_v2/bunmd_v2.csv",
                    nrows = 1000)


myvars <- c("zip_residence", "lname", "fname",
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
    bunmd_orig <- fread("~/Data/bunmd/bunmd_v2/bunmd_v2.csv",
                        select = myvars)

## now restrict

bunmd <- bunmd_orig

## restrict to 1936:1970
bunmd[, year_first_application := byear + age_first_application]
bunmd <- bunmd[year_first_application %in% 1936:1970]

## select only males
bunmd <- bunmd[sex == 1]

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
