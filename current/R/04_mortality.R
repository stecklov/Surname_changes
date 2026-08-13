## 04_mortality.R
## Mortality analysis: death_age ~ name_cat * origin + as.factor(byear)
## Restricted to deaths over age 65 occurring 1988-2005

library(data.table)

dt <- fread("data/many_countries_classified.csv")
dt[, dyear := byear + death_age]

## restrict
dt <- dt[death_age > 65 & dyear %in% 1988:2005]
cat("Sample:", nrow(dt), "deaths over 65, 1988-2005\n\n")

## name_cat: collapse change_type for regression
## no_change is reference category
## Ireland has unclassified_change — drop or keep as own category
dt[, name_cat := change_type]
dt[change_type == "unclassified_change", name_cat := NA]  # drop Ireland changers (no classification)

## drop NAs
dt <- dt[!is.na(name_cat)]
dt[, name_cat := factor(name_cat, levels = c("no_change", "ethnicity_retaining",
                                              "ethnicity_hiding", "pre_hidden"))]
dt[, origin := factor(origin)]
dt[, byear_f := as.factor(byear)]

cat("Sample after dropping unclassified:", nrow(dt), "\n")
cat("\nname_cat by origin:\n")
print(dcast(dt, origin ~ name_cat, fun.aggregate = length))

## regression
cat("\n=== Regression: death_age ~ name_cat * origin + as.factor(byear) ===\n\n")
fit <- lm(death_age ~ name_cat * origin + byear_f, data = dt)

## summary of name_cat coefficients (not all byear dummies)
cf <- coef(summary(fit))
name_rows <- grep("name_cat", rownames(cf))
cat(sprintf("%-50s %8s %8s %8s %8s\n", "Term", "Estimate", "SE", "t", "p"))
cat(strrep("-", 90), "\n")
for (i in name_rows) {
    cat(sprintf("%-50s %8.3f %8.3f %8.2f %8.4f\n",
                rownames(cf)[i], cf[i, 1], cf[i, 2], cf[i, 3], cf[i, 4]))
}

cat("\nR-squared:", round(summary(fit)$r.squared, 4), "\n")
cat("N:", nrow(dt), "\n")

## simpler model without interaction for overall effect
cat("\n=== Simpler model: death_age ~ name_cat + origin + as.factor(byear) ===\n\n")
fit2 <- lm(death_age ~ name_cat + origin + byear_f, data = dt)
cf2 <- coef(summary(fit2))
name_rows2 <- grep("name_cat", rownames(cf2))
cat(sprintf("%-40s %8s %8s %8s %8s\n", "Term", "Estimate", "SE", "t", "p"))
cat(strrep("-", 75), "\n")
for (i in name_rows2) {
    cat(sprintf("%-40s %8.3f %8.3f %8.2f %8.4f\n",
                rownames(cf2)[i], cf2[i, 1], cf2[i, 2], cf2[i, 3], cf2[i, 4]))
}
cat("\nR-squared:", round(summary(fit2)$r.squared, 4), "\n")
cat("N:", nrow(dt), "\n")
