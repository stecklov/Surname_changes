## 1_data_prep.R
## Prepare BUNMD extract for SSH analysis
##
## Reads full BUNMD, filters to foreign-born males 1936-1970,
## selects 7 European origins + Ireland + Japan + China (comparison).
## Cleans names, requires full cases (father, mother names, zip, etc.).
##
## Output: data/bunmd_foreign.csv

sink("R/1_data_prep.logfile", split = TRUE)
on.exit(sink())

library(data.table)

## ============================================================
## Read BUNMD
## ============================================================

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

if (!exists("bunmd_orig"))
    bunmd_orig <- fread("~/Data/bunmd/bunmd_v2/bunmd_v2.csv",
                        select = myvars)

bunmd <- copy(bunmd_orig)

## ============================================================
## Sample restrictions (with running counts)
## ============================================================

n0 <- nrow(bunmd)

## Males only
bunmd <- bunmd[sex == 1]
n1 <- nrow(bunmd)

## SS-5 application year 1936-1970
bunmd[, year_first_application := byear + age_first_application]
bunmd <- bunmd[year_first_application %in% 1936:1970]
n2 <- nrow(bunmd)

## Require key variables: birthplace, race, socstate, zip, names > 1 char
bunmd <- bunmd[!is.na(bpl) &
               !is.na(race_first) &
               !is.na(socstate) &
               !is.na(age_first_application) &
               !is.na(zip_residence) &
               zip_residence != "" &
               nchar(lname) > 1 &
               nchar(father_lname) > 1 &
               nchar(mother_lname) > 1]
n3 <- nrow(bunmd)

## Foreign-born only (IPUMS BPLD codes >= 15000)
bunmd <- bunmd[bpl >= 15000]
n4 <- nrow(bunmd)

## ============================================================
## Assign origins
## ============================================================

## 7 European origins (dropping Netherlands from PAA/PNAS version)
bunmd[bpl_string == "Italy", origin := "Italy"]
bunmd[bpl_string == "Greece", origin := "Greece"]
bunmd[bpl_string %in% c("Greece", "Turkey Greece"), origin := "Greece"]
bunmd[grepl("Germany", bpl_string), origin := "Germany"]
bunmd[bpl_string == "Poland", origin := "Poland"]
bunmd[bpl_string == "Austria-Hungary", origin := "Hungary"]
bunmd[bpl_string == "Austria", origin := "Austria"]
bunmd[grepl("Russia", bpl_string), origin := "Russia"]

## Comparison origins
bunmd[bpl_string == "Ireland", origin := "Ireland"]
bunmd[bpl_string == "Japan", origin := "Japan"]
bunmd[bpl_string == "China", origin := "China"]

## Country group variable
bunmd[origin %in% c("Italy", "Greece", "Germany", "Poland",
                     "Hungary", "Austria", "Russia"),
      country_group := "euro"]
bunmd[origin == "Ireland", country_group := "ireland"]
bunmd[origin %in% c("Japan", "China"), country_group := "asia"]

## ============================================================
## Race filter
## ============================================================
## Drop Blacks from all origins; drop Whites from Japan/China
## (colonial Europeans / US military, not ethnic locals)

bunmd[, todrop := FALSE]
bunmd[race_first == 2, todrop := TRUE]
bunmd[origin %in% c("Japan", "China") & race_first == 1, todrop := TRUE]
bunmd <- bunmd[todrop == FALSE]
bunmd[, todrop := NULL]

## ============================================================
## Keep only assigned origins
## ============================================================

bunmd_foreign <- bunmd[!is.na(origin)]
n5 <- nrow(bunmd_foreign)

## ============================================================
## Report sample counts
## ============================================================

cat("\n=== Sample construction ===\n")
cat(sprintf("  Full BUNMD:                    %9d\n", n0))
cat(sprintf("  Males:                         %9d\n", n1))
cat(sprintf("  Application year 1936-1970:    %9d\n", n2))
cat(sprintf("  Full cases (names, zip, etc.): %9d\n", n3))
cat(sprintf("  Foreign-born:                  %9d\n", n4))
cat(sprintf("  Selected origins:              %9d\n", n5))

cat("\n=== Immigrant counts by origin ===\n")
print(bunmd_foreign[, .N, by = .(country_group, origin)][order(country_group, -N)])

## ============================================================
## Save
## ============================================================

fwrite(bunmd_foreign, "data/bunmd_foreign.csv")
cat("\nWrote data/bunmd_foreign.csv:", nrow(bunmd_foreign), "rows\n")
