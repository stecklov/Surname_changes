## ss_application_year_diagnostic.R  (scratch)
## Does BUNMD show the expected 1936-37 enrollment spike? If not, why?
## Hypothesis: BUNMD is a MORTALITY sample (deaths concentrated ~1988-2005),
## so early appliers survive into the death window only if they were YOUNG in
## 1936-37. That truncation should flatten the onset spike.

library(data.table)

## Input locations (BUNMD_CSV, OASDI_CSV) -- see R/config.R
source("R/config.R")

b <- fread(BUNMD_CSV,
           select = c("byear","sex","age_first_application","death_age"))
cat(sprintf("Full BUNMD rows loaded: %d\n", nrow(b)))

b <- b[!is.na(byear) & !is.na(age_first_application)]
b[, age_first_application := as.numeric(age_first_application)]
b[, byear := as.numeric(byear)]
b[, yapp  := byear + age_first_application]
b[, dyear := byear + death_age]

## ---- 1. What death years does BUNMD actually cover? --------------------
cat("\n=== Death-year coverage of BUNMD (the selection window) ===\n")
print(b[!is.na(dyear) & dyear %between% c(1960,2025),
        .N, keyby = .(dyear5 = 5*(dyear %/% 5))])

## ---- 2. Raw annual distribution of FIRST application year --------------
cat("\n=== Annual count of first SS-5 application (1936-1975) ===\n")
yr <- b[yapp %between% c(1936,1975), .N, keyby = yapp]
yr[, share_of_max := round(N / max(N), 2)]
print(yr, nrows = 100)
cat(sprintf("\n1936-37 total = %d;  mean of 1938-1945 = %.0f;  ratio = %.2fx\n",
            b[yapp %in% 1936:1937, .N],
            b[yapp %in% 1938:1945, .N] / 8,
            b[yapp %in% 1936:1937, .N] / (b[yapp %in% 1938:1945, .N] / 8)))

## ---- 3. SMOKING GUN: who are the 1936-37 appliers in BUNMD? ------------
## If mortality-selected, they must be YOUNG in 1936-37 (to reach 1988+).
cat("\n=== Age-at-application distribution, by application-year group ===\n")
b[, appgrp := fcase(yapp %in% 1936:1937, "1936-37 (onset)",
                    yapp %in% 1938:1949, "1938-49",
                    yapp %in% 1950:1959, "1950-59",
                    yapp %in% 1960:1969, "1960-69")]
print(b[!is.na(appgrp),
        .(N = .N,
          med_age_app = median(as.numeric(age_first_application)),
          p10_age = quantile(as.numeric(age_first_application), .10),
          p90_age = quantile(as.numeric(age_first_application), .90),
          med_byear = median(byear)),
        keyby = appgrp])

cat("\n=== Birth-year spread of the 1936-37 onset appliers (BUNMD) ===\n")
print(b[yapp %in% 1936:1937,
        .(N=.N), keyby = .(byear10 = 10*(byear %/% 10))])

## ---- 4. The counterfactual: in 1936-37 the TRUE enrollment spanned all
## working ages (16-65). What age-at-application would survive to die 1988+? -
cat("\n=== Of 1936-37 appliers, what share could even reach death-year 1988? ===\n")
b1937 <- b[yapp %in% 1936:1937]
cat(sprintf("median birth year of onset appliers: %d (=> age %d-%d at onset)\n",
            median(b1937$byear), 1936-max(b1937$byear), 1937-min(b1937$byear)))
cat(sprintf("an onset applier aged 40 in 1936 (byear 1896) would be %d at death-window open (1988)\n",
            1988-1896))
cat("=> prime-age and older 1936-37 enrollees are essentially all dead before BUNMD's window;\n")
cat("   only those who were teens/early-20s in 1936-37 survive to appear here.\n")

## ---- 5. Within a fixed young birth cohort, where is the onset spike? ----
## Hold birth cohort ~constant (born 1915-1920): these people were 16-22 in
## 1936-37, young enough to survive AND old enough to be enumerated at onset.
cat("\n=== Application-year distribution WITHIN birth cohort 1915-1920 ===\n")
c1518 <- b[byear %between% c(1915,1920) & yapp %between% c(1936,1965)]
print(c1518[, .N, keyby = .(yapp)][N > 0], nrows = 100)
cat(sprintf("\nBorn 1915-20: applied 1936-37 = %d vs mean 1938-45 = %.0f => ratio %.2fx\n",
            c1518[yapp %in% 1936:1937, .N],
            c1518[yapp %in% 1938:1945, .N]/8,
            c1518[yapp %in% 1936:1937, .N] / (c1518[yapp %in% 1938:1945, .N]/8)))
