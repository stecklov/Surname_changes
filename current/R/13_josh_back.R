## read in data
library(data.table)
library(fixest)
dt <- fread("data/census_1930_regression_ready.csv")
## do regression table for the paper

## -- all origins
## -- state FE
## -- own_share_percent, occup, share_black, share_foreign, gen, urban

## Register dependent variable mean as a fit statistic
fitstat_register("meandv",
                 function(x) mean(x$fitted.values + x$residuals),
                 "Mean dep. var.")

mod <- feols(americanized ~
                 own_share_pctl + gen +
                 urban +
                 black_share_pctl + fb_share_pctl +
                 public_facing | STATEFIP + work_origin,
             data = dt)
etable(mod, digits = 2, fitstat = c("meandv", "r2", "n"))

## LaTeX output
setFixest_dict(c(
    americanized     = "English-sounding name",
    gengen1.5        = "Gen 1.5",
    gengen2          = "Gen 2",
    urban            = "Urban",
    occscore_pctl    = "Occ. score (pctl)",
    own_share_pctl   = "County co-ethnic share (pctl)",
    black_share_pctl = "County \\% Black (pctl)",
    fb_share_pctl    = "County \\% foreign-born (pctl)",
    public_facing    = "Public-facing occ.",
    STATEFIP         = "State",
    work_origin      = "Origin"
))

dir.create("tables", showWarnings = FALSE)

## Generate etable LaTeX to a temp file, then compact it
etable(mod,
       cluster = ~STATEFIP,
       fitstat = c("meandv", "r2", "n"),
       digits = 2,
       style.tex = style.tex("aer"),
       tex = TRUE,
       file = "tables/tab_main_raw.tex",
       replace = TRUE,
       title = "Determinants of English-Sounding Surnames in the 1930 Census",
       label = "tab:main",
       notes = c("Linear probability model. Outcome: indicator for English-sounding surname.",
                  "Sample: male household heads from 11 immigrant origins.",
                  "All share variables are within-sample percentile ranks (0--1).",
                  "Standard errors clustered by state in parentheses.",
                  "* $p<0.1$, ** $p<0.05$, *** $p<0.01$."))

## Post-process: merge coef and SE rows onto one line
lines <- readLines("tables/tab_main_raw.tex")
out <- character()
i <- 1
while (i <= length(lines)) {
    ## Detect SE row: starts with spaces + & + (number
    if (i > 1 && grepl("^\\s+& \\(", lines[i])) {
        ## Extract SE value from this line
        se_val <- sub(".*& (\\(.*\\)).*", "\\1", lines[i])
        ## Append SE to previous line (replace trailing \\)
        prev <- out[length(out)]
        prev <- sub("\\$\\\\\\\\\\s*$", paste0("$ ", se_val, "\\\\\\\\"), prev)
        prev <- sub("([0-9])\\\\\\\\\\s*$", paste0("\\1 ", se_val, "\\\\\\\\"), prev)
        out[length(out)] <- prev
        i <- i + 1
    } else {
        out <- c(out, lines[i])
        i <- i + 1
    }
}
writeLines(out, "tables/tab_main.tex")
file.remove("tables/tab_main_raw.tex")

cat("\nCompact LaTeX table written to tables/tab_main.tex\n")

## ============================================================
## Logistic regression — odds ratios with 95% CI
## ============================================================

mod_logit <- feglm(americanized ~
                       own_share_pctl + gen +
                       urban +
                       black_share_pctl + fb_share_pctl +
                       public_facing | STATEFIP + work_origin,
                   data = dt, family = binomial)

## Extract odds ratios and CIs
coefs <- coef(mod_logit)
se <- sqrt(diag(vcov(mod_logit, cluster = ~STATEFIP)))
or <- exp(coefs)
ci_lo <- exp(coefs - 1.96 * se)
ci_hi <- exp(coefs + 1.96 * se)

cat("\n=== Logistic regression: Odds ratios ===\n")
or_tab <- data.frame(
    OR = round(or, 3),
    CI_lo = round(ci_lo, 3),
    CI_hi = round(ci_hi, 3)
)
print(or_tab)

## Build LaTeX table manually for odds ratios
var_labels <- c(
    own_share_pctl   = "County co-ethnic share (pctl)",
    gengen1.5        = "Gen 1.5",
    gengen2          = "Gen 2",
    urban            = "Urban",
    black_share_pctl = "County \\% Black (pctl)",
    fb_share_pctl    = "County \\% foreign-born (pctl)",
    public_facing    = "Public-facing occ."
)

tex_lines <- c(
    "",
    "\\begin{table}[htbp]",
    "   \\caption{\\label{tab:logit} Determinants of English-Sounding Surnames: Odds Ratios}",
    "   \\bigskip",
    "   \\centering",
    "   \\begin{tabular}{lcc}",
    "      \\toprule",
    "      & Odds ratio & 95\\% CI\\\\",
    "      \\midrule"
)

for (v in names(var_labels)) {
    label <- var_labels[v]
    stars <- ""
    pval <- 2 * pnorm(-abs(coefs[v] / se[v]))
    if (pval < 0.01) stars <- "$^{***}$"
    else if (pval < 0.05) stars <- "$^{**}$"
    else if (pval < 0.1) stars <- "$^{*}$"
    tex_lines <- c(tex_lines,
        sprintf("      %-40s & %s%s & [%s, %s]\\\\",
                label,
                formatC(or[v], format = "f", digits = 2),
                stars,
                formatC(ci_lo[v], format = "f", digits = 2),
                formatC(ci_hi[v], format = "f", digits = 2)))
}

tex_lines <- c(tex_lines,
    "       \\\\",
    sprintf("      %-40s & \\multicolumn{2}{c}{%s}\\\\",
            "Observations", formatC(nobs(mod_logit), format = "d", big.mark = ",")),
    "       \\\\",
    "      State fixed effects & \\multicolumn{2}{c}{$\\checkmark$}\\\\",
    "      Origin fixed effects & \\multicolumn{2}{c}{$\\checkmark$}\\\\",
    "      \\bottomrule",
    "   \\end{tabular}",
    "   ",
    "   \\par \\raggedright",
    "   Logistic regression. Outcome: indicator for English-sounding surname.\\\\",
    "   Sample: male household heads from 11 immigrant origins.\\\\",
    "   All share variables are within-sample percentile ranks (0--1).\\\\",
    "   Standard errors clustered by state.\\\\",
    "   * $p<0.1$, ** $p<0.05$, *** $p<0.01$.",
    "\\end{table}",
    ""
)

writeLines(tex_lines, "tables/tab_logit.tex")
cat("LaTeX odds ratio table written to tables/tab_logit.tex\n")
