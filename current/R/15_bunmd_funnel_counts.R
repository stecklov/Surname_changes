## 15_bunmd_funnel_counts.R
## Compute BUNMD filtering funnel and per-origin foreign-born counts
## for Supplementary Table S1 and Data & Methods headline numbers.
##
## Output:
##   data/bunmd_funnel_counts.csv       (n0..n4 stage counts)
##   data/bunmd_origin_counts.csv       (per-bpl_string counts, pre/post race drops)

library(data.table)

myvars <- c("ssn", "zip_residence", "lname", "fname", "byear",
            "socstate", "sex", "bpl", "bpl_string", "socstate_string",
            "father_lname", "father_fname", "race_first",
            "mother_lname", "age_first_application")

cat("Loading BUNMD v2...\n")
bunmd <- fread("~/Data/bunmd/bunmd_v2/bunmd_v2.csv", select = myvars)

n0 <- nrow(bunmd)
cat(sprintf("n0 (raw BUNMD v2): %d\n", n0))

## male
bunmd <- bunmd[sex == 1]
n1 <- nrow(bunmd)
cat(sprintf("n1 (male): %d\n", n1))

## 1936-70 first application
bunmd[, year_first_application := byear + age_first_application]
bunmd <- bunmd[year_first_application %in% 1936:1970]
n2 <- nrow(bunmd)
cat(sprintf("n2 (+1936-70 SS-5 app): %d\n", n2))

## complete info: non-missing birthplace, race, residence, parental names > 1 char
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
cat(sprintf("n3 (+complete info): %d\n", n3))

## foreign-born (IPUMS BPLD >= 15000)
bunmd <- bunmd[bpl >= 15000]
n4 <- nrow(bunmd)
cat(sprintf("n4 (+foreign-born): %d\n", n4))

## ============================================================
## Per-bpl_string counts (pre-race-drop, post-race-drop)
## ============================================================

## origin grouping (same as 1_data_prep.R)
bunmd[bpl_string == "Iran",                 origin := "Iran"]
bunmd[bpl_string == "Egypt/United Arab Rep.", origin := "Egypt"]
bunmd[bpl_string == "Italy",                origin := "Italy"]
bunmd[bpl_string == "Greece",               origin := "Greece"]
bunmd[bpl_string == "Turkey Greece",        origin := "Greece"]
bunmd[grepl("Germany", bpl_string),          origin := "Germany"]
bunmd[bpl_string == "Poland",               origin := "Poland"]
bunmd[bpl_string == "Austria-Hungary",       origin := "Hungary"]
bunmd[bpl_string == "Austria",              origin := "Austria"]
bunmd[grepl("Russia", bpl_string),           origin := "Russia"]
bunmd[bpl_string == "Netherlands",          origin := "Netherlands"]
bunmd[bpl_string == "Japan",                origin := "Japan"]
bunmd[bpl_string == "China",                origin := "China"]
bunmd[bpl_string == "Ireland",              origin := "Ireland"]

## race-based drops (mirrors 1_data_prep.R):
## drop Blacks from all origins; drop Whites from Japan/China
bunmd[, todrop := FALSE]
bunmd[race_first == 2, todrop := TRUE]
bunmd[origin %in% c("Japan", "China") & race_first == 1, todrop := TRUE]

bpl_counts <- bunmd[, .(n_pre_race_drop  = .N,
                         n_post_race_drop = sum(!todrop)),
                     by = .(bpl_string, origin)][order(-n_pre_race_drop)]

origin_counts <- bunmd[!is.na(origin),
                        .(n_pre_race_drop  = .N,
                          n_post_race_drop = sum(!todrop)),
                        by = origin][order(-n_pre_race_drop)]

cat("\n=== By bpl_string (foreign-born, n4) ===\n")
print(bpl_counts, nrows = 100)

cat("\n=== By grouped origin ===\n")
print(origin_counts)

## ============================================================
## Sample sizes for the 11 analysis origins (drop Ireland + Netherlands)
## ============================================================
selected_11 <- c("Italy", "Greece", "Germany", "Poland", "Hungary",
                  "Austria", "Russia", "Japan", "China", "Egypt", "Iran")

n5_pre  <- nrow(bunmd[origin %in% selected_11])
n5_post <- nrow(bunmd[origin %in% selected_11 & todrop == FALSE])
cat(sprintf("\nn5 (11 analysis origins, pre race drops):  %d\n", n5_pre))
cat(sprintf("n5 (11 analysis origins, post race drops): %d\n", n5_post))

## ============================================================
## Save
## ============================================================
funnel <- data.table(
    stage = c("n0_raw", "n1_male", "n2_app_1936_70",
              "n3_complete_info", "n4_foreign_born",
              "n5_11_origins_pre_race_drop",
              "n5_11_origins_post_race_drop"),
    N = c(n0, n1, n2, n3, n4, n5_pre, n5_post))
fwrite(funnel, "data/bunmd_funnel_counts.csv")
fwrite(bpl_counts, "data/bunmd_origin_counts.csv")
cat("\nSaved data/bunmd_funnel_counts.csv and data/bunmd_origin_counts.csv\n")

## ============================================================
## Write Supplementary Table S1 (tables/tab_bunmd_counts.tex)
## ============================================================
## Numbers are computed; country display labels and exclusion reasons
## are hand-curated editorial commentary defined here.

fmt_int <- function(x) formatC(x, format = "d", big.mark = ",")

panel_a <- data.table(
    origin  = selected_11,
    display = c("Italy", "Greece", "Germany", "Poland", "Hungary",
                "Austria", "Russia/USSR", "Japan", "China",
                "Egypt", "Iran"))
panel_a <- merge(panel_a,
                 origin_counts[, .(origin, N = n_post_race_drop)],
                 by = "origin", sort = FALSE)
## Display ordering: sort by N desc, with appended footnote markers
panel_a <- panel_a[order(-N)]
panel_a[display == "Germany",     display := "Germany\\textsuperscript{a}"]
panel_a[display == "Greece",      display := "Greece\\textsuperscript{b}"]
panel_a[display == "Hungary",     display := "Hungary\\textsuperscript{c}"]
subtotal_a <- sum(panel_a$N)

panel_b <- data.table(
    bpl_string = c("Mexico", "Canada", "Cuba", "England",
                   "Ireland", "Philippines", "Portugal", "Yugoslavia",
                   "Czechoslovakia", "Netherlands"),
    display    = c("Mexico", "Canada", "Cuba", "England",
                   "Ireland", "Philippines", "Portugal", "Yugoslavia",
                   "Czechoslovakia", "Netherlands"),
    reason = c(
        "Spanish surname convention (paternal$+$maternal)",
        "Majority English-speaking",
        "Spanish surname convention",
        "Reference population defining ``English''",
        "English-speaking; analyzed separately via O${'}$/Mc prefix drops",
        "Hispanic-origin naming following Spanish colonization",
        "No $n$-gram profile built; small analytic cell",
        "Heterogeneous multi-ethnic origin",
        "No $n$-gram profile built; small analytic cell",
        "Dutch name patterns overlap heavily with German and English"))
panel_b <- merge(panel_b,
                 bpl_counts[, .(bpl_string, N = n_post_race_drop)],
                 by = "bpl_string", sort = FALSE)
panel_b <- panel_b[order(-N)]

total_foreign <- sum(bpl_counts$n_post_race_drop)
other_N <- total_foreign - subtotal_a - sum(panel_b$N)
subtotal_b <- total_foreign - subtotal_a

panel_b_rows <- paste0(
    panel_b$display, " & ", fmt_int(panel_b$N), " & ",
    panel_b$reason, " \\\\")

tex <- c(
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\small",
    paste0("\\caption{Foreign-born male SS-5 applicants (1936--1970) ",
           "in the BUNMD, by country of birth. Counts are after basic ",
           "cleaning (non-missing birthplace, race, residence ZIP, and ",
           "parental-name fields) and race-based drops (Blacks from all ",
           "origins; Whites from Japan/China, which are BUNMD--IPUMS ",
           "race-code artifacts). The 11 origins shown in panel (a) are ",
           "those covered by the main analysis; panel (b) lists major ",
           "foreign-born origins in BUNMD that we chose not to analyze.}"),
    "\\label{tab:bunmd_counts}",
    "\\begin{tabular}{lrp{0.45\\columnwidth}}",
    "\\toprule",
    "Country of birth & N & Reason for exclusion \\\\",
    "\\midrule",
    "\\multicolumn{3}{l}{\\textit{(a) 11 analysis origins}} \\\\",
    "\\midrule",
    paste0(panel_a$display, " & ", fmt_int(panel_a$N),
           " & --- \\\\"),
    "[2pt]",
    paste0("\\textbf{Subtotal} & \\textbf{", fmt_int(subtotal_a),
           "} & \\\\"),
    "\\midrule",
    "\\multicolumn{3}{l}{\\textit{(b) Origins not included in analysis}} \\\\",
    "\\midrule",
    panel_b_rows,
    paste0("Other foreign-born & ", fmt_int(other_N),
           " & Remaining smaller national-origin groups \\\\"),
    "[2pt]",
    paste0("\\textbf{Subtotal} & \\textbf{", fmt_int(subtotal_b),
           "} & \\\\"),
    "\\midrule",
    paste0("\\textbf{Total foreign-born} & \\textbf{",
           fmt_int(total_foreign), "} & \\\\"),
    "\\bottomrule",
    "\\end{tabular}",
    "",
    "\\vspace{4pt}",
    "\\footnotesize",
    paste0("\\textsuperscript{a}Pools West Germany, East Germany, and ",
           "``Germany'' BUNMD birthplace strings.\\quad"),
    paste0("\\textsuperscript{b}Pools ``Greece'' and ``Turkey Greece'' ",
           "birthplace strings.\\quad"),
    paste0("\\textsuperscript{c}BUNMD records the birthplace as ",
           "``Austria-Hungary''; we treat it as Hungary following IPUMS ",
           "convention for this code."),
    "\\end{table}")

writeLines(tex, "tables/tab_bunmd_counts.tex")
cat("Wrote tables/tab_bunmd_counts.tex\n")
