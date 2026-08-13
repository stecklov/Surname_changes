## look at distributio nof migration cohorts based on our sample arriving at age 20

library(data.table)

dt <- fread("current/data/bunmd_foreign.csv")

dt[, year_of_immig_hat := byear + 20]
