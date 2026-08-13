## check what proportion of foreign-born immigrated under age 16.
## This is a sanity check that reads the raw IPUMS 1930 extract directly
## (no sex/RELATE filter from the regression pipeline) with person
## weights, matching R/10b_age_at_immigration.R.

library(data.table)
library(ipumsr)

ddi <- read_ipums_ddi("usa_00218.xml")
census <- as.data.table(read_ipums_micro(ddi, verbose = FALSE))

## Foreign-born with a valid year of arrival.
fb <- census[BPL >= 100 & YRSUSA1 > 0]
fb[, age_immig := AGE - YRSUSA1]
fb <- fb[age_immig >= 0 & age_immig <= 80]

pct_u16_wtd   <- 100 * sum(fb$PERWT * (fb$age_immig < 16)) / sum(fb$PERWT)
pct_u16_unwtd <- 100 * mean(fb$age_immig < 16)

cat(sprintf("N rows    = %s\n", format(nrow(fb), big.mark = ",")))
cat(sprintf("N wtd     = %.2fM\n", sum(fb$PERWT) / 1e6))
cat(sprintf("%% u16 wtd = %.1f%%\n", pct_u16_wtd))
cat(sprintf("%% u16 raw = %.1f%%\n", pct_u16_unwtd))
