## 01_build.R
##
## Stage 1: build every analysis input from the raw sources.
##
##   (a) the England-1851 reference corpus the classifier scores against
##   (b) the analytic BUNMD sample -- foreign-born men who applied for a
##       Social Security number 1936-1970, from the 11 origins studied
##   (c) the sample funnel and per-origin counts behind SI Table S1
##   (d) the zip3 covariates and regression base sample
##   (e) the zip-missing sample used for the selection check in Table S2
##
## Reads:  data/raw/bunmd_v2.csv, an IPUMS GB 1851 extract
## Writes: data/derived/english_reference.csv
##         data/derived/bunmd_foreign.csv
##         data/derived/bunmd_funnel_counts.csv, bunmd_origin_counts.csv
##         data/derived/reg_sample_base.csv, zip3_shares.csv, zip3_own_counts.csv
##         data/derived/bunmd_zipmissing.csv
##         output/tables/tab_bunmd_counts.tex     (Table S1)
##
## The BUNMD is read ONCE here. It is 7 GB and 49M rows, and reading it four
## times -- as the pipeline used to -- was most of the total runtime.

library(data.table)
library(ipumsr)

source("code/functions.R")

## ============================================================
## (a) England-1851 reference corpus
## ============================================================
## IPUMS International Great Britain 1851 2% national sample (Schuerer &
## Woollard), sample uk1851c, household heads only.
##
## Surnames are tokenised on whitespace, so a raw NAMELAST carrying an
## honorific or transcription mark ("ABBOT SR", "ASHWORTH ?") contributes
## several corpus entries: 81,774 household heads yield 82,095 tokens. This
## reproduces the corpus behind the published results. The fragments are
## harmless because every consumer re-cleans the corpus on read.

GB_VARS <- c("NAMELAST", "RELATE")

gb_extract <- NA_character_
for (xml in Sys.glob("data/raw/ipumsi_*.xml")) {
    if (!file.exists(sub("\\.xml$", ".dat.gz", xml))) next
    ddi <- read_ipums_ddi(xml)
    if (all(GB_VARS %in% ddi$var_info$var_name)) { gb_extract <- xml; break }
}

if (is.na(gb_extract)) {
    cat("No IPUMS GB 1851 extract under data/raw/. Requesting one...\n")
    ext <- define_extract_micro(
        collection  = "ipumsi",
        description = "Name changes replication: GB 1851 household-head surnames",
        samples     = "uk1851c",
        variables   = GB_VARS)
    ext <- wait_for_extract(submit_extract(ext))
    files <- download_extract(ext, download_dir = "data/raw")
    gb_extract <- files[endsWith(files, ".xml")][1]
}

gb <- as.data.table(read_ipums_micro(read_ipums_ddi(gb_extract), verbose = FALSE))
heads <- gb[as.integer(RELATE) == 1]
lname <- strsplit(paste(as.character(heads$NAMELAST), collapse = " "),
                  " ", fixed = TRUE)[[1]]
lname <- lname[lname != ""]
cat(sprintf("GB 1851: %d persons, %d household heads, %d corpus tokens\n",
            nrow(gb), nrow(heads), length(lname)))

fwrite(data.table(origin = "england_1851", lname = lname),
       "data/derived/english_reference.csv")
rm(gb, heads); invisible(gc())

## ============================================================
## (b) The BUNMD sample funnel
## ============================================================

cat("\nReading BUNMD v2 (7 GB, one pass)...\n")
bunmd <- fread(BUNMD_CSV, select = BUNMD_VARS)
n0 <- nrow(bunmd)

## Men only. The analysis follows father-son surname transmission, and
## women's surnames change at marriage for reasons unrelated to ethnicity.
bunmd <- bunmd[sex == 1]
n1 <- nrow(bunmd)

## Applications between 1936, when Social Security began, and 1970. The
## application year is not recorded and is reconstructed from birth year
## plus age at first application.
bunmd[, year_first_application := byear + age_first_application]
bunmd <- bunmd[year_first_application %in% 1936:1970]
n2 <- nrow(bunmd)

## Require the fields the analysis depends on, except residence ZIP, which
## is held back one step so the zip-missing selection check in (e) can use
## the records the ZIP requirement drops.
bunmd <- bunmd[!is.na(bpl) & !is.na(race_first) & !is.na(socstate) &
               !is.na(age_first_application) &
               nchar(lname) > 1 & nchar(father_lname) > 1 &
               nchar(mother_lname) > 1]
bunmd[, zip_missing := is.na(zip_residence) | zip_residence == ""]
n3_nozip <- nrow(bunmd)

## (e) Zip-missing branch: keep the foreign-born 11-origin sample on BOTH
## sides of the ZIP requirement, for the selection check in Table S2.
zipmiss <- bunmd[bpl >= FOREIGN_BPL_MIN]
assign_origin(zipmiss)
zipmiss <- in_census_division(drop_on_race(zipmiss))
zipmiss <- zipmiss[origin %in% ORIGINS_11,
                   .(ssn, origin, lname, father_lname, zip_missing)]
fwrite(zipmiss, "data/derived/bunmd_zipmissing.csv")
cat(sprintf("Zip-missing branch: %d rows (%d without ZIP)\n",
            nrow(zipmiss), sum(zipmiss$zip_missing)))
rm(zipmiss); invisible(gc())

## Back to the analytic funnel: ZIP required.
bunmd <- bunmd[zip_missing == FALSE]
bunmd[, zip_missing := NULL]
n3 <- nrow(bunmd)

cat(sprintf("\nFunnel: n0 %d -> n1 male %d -> n2 app 1936-70 %d -> n3 complete %d\n",
            n0, n1, n2, n3))

## ============================================================
## (d) Zip3 covariates, computed on the full n3 denominator
## ============================================================
## The shares describe the neighbourhood every applicant lived in, so they
## are built from all men who reach n3 -- native-born included -- not from
## the foreign-born analysis sample.

denom <- bunmd[, .(ssn, zip_residence, bpl, bpl_string, race_first,
                   socstate, socstate_string, father_lname, byear,
                   age_first_application, year_first_application)]
denom[, zip5 := suppressWarnings(as.numeric(substr(zip_residence, 1, 5)))]
denom[, zip3 := suppressWarnings(as.numeric(substr(zip_residence, 1, 3)))]
denom <- denom[!is.na(zip3)]

assign_origin(denom)

zip3_shares <- denom[, .(n_zip3 = .N,
                         n_foreign = sum(bpl >= FOREIGN_BPL_MIN),
                         n_black = sum(race_first == 2)), by = zip3]
zip3_shares[, `:=`(foreign_share = n_foreign / n_zip3,
                   black_share   = n_black   / n_zip3)]
own_counts <- denom[!is.na(origin), .(n_own = .N), by = .(zip3, origin)]

fwrite(zip3_shares[, .(zip3, n_zip3, foreign_share, black_share)],
       "data/derived/zip3_shares.csv")
fwrite(own_counts, "data/derived/zip3_own_counts.csv")

## Regression base: the 11 origins, after the race exclusions. The
## classification merge, percentile ranks and benefit merge happen in
## 03_analysis.R, because the ranks are defined on the post-merge sample.
reg_base <- in_census_division(drop_on_race(denom[origin %in% ORIGINS_11]))
fwrite(reg_base[, .(ssn, origin, zip3, zip5, socstate, socstate_string,
                    father_lname, byear, race_first,
                    age_first_application, year_first_application)],
       "data/derived/reg_sample_base.csv")
cat(sprintf("Regression base sample: %d rows\n", nrow(reg_base)))
rm(denom, reg_base, zip3_shares, own_counts); invisible(gc())

## ============================================================
## (c) Foreign-born counts (Table S1) and the classification sample
## ============================================================

bunmd <- bunmd[bpl >= FOREIGN_BPL_MIN]
n4 <- nrow(bunmd)
cat(sprintf("n4 foreign-born: %d\n", n4))

assign_origin(bunmd)
bunmd[, kept := !(race_first == 2 |
                  (origin %in% c("Japan", "China") & race_first == 1))]

## Panel (b) of Table S1 and the foreign-born total describe who is in the
## data, so they count every foreign-born applicant.
bpl_counts <- bunmd[, .(n_pre_race_drop = .N, n_post_race_drop = sum(kept)),
                    by = .(bpl_string, origin)][order(-n_pre_race_drop)]

## Panel (a) describes the analysis sample, so it also applies the
## census-division requirement.
bunmd[, in_analysis := kept & socstate_string %in% DIVISION_LOOKUP$state]
origin_counts <- bunmd[!is.na(origin),
                       .(n_pre_race_drop = .N,
                         n_post_race_drop = sum(in_analysis)),
                       by = origin][order(-n_pre_race_drop)]

n5_pre  <- nrow(bunmd[origin %in% ORIGINS_11])
n5_post <- nrow(bunmd[origin %in% ORIGINS_11 & in_analysis])
n_territory <- nrow(bunmd[origin %in% ORIGINS_11 & kept & !in_analysis])
cat(sprintf("n5 (11 origins): %d pre drops, %d in analysis (%d in territories)\n",
            n5_pre, n5_post, n_territory))

fwrite(data.table(
    stage = c("n0_raw", "n1_male", "n2_app_1936_70", "n3_complete_info",
              "n4_foreign_born", "n5_11_origins_pre_race_drop",
              "n5_11_origins_post_race_drop"),
    N = c(n0, n1, n2, n3, n4, n5_pre, n5_post)),
    "data/derived/bunmd_funnel_counts.csv")
fwrite(bpl_counts, "data/derived/bunmd_origin_counts.csv")

## The classification sample. Row order matters: 02_classify.R takes the
## origins in order of first appearance, and that order feeds the seeded
## subsample that builds the n-gram profiles.
bunmd_foreign <- bunmd[in_analysis & origin %in% ORIGINS_11]
bunmd_foreign[, c("kept", "in_analysis") := NULL]
fwrite(bunmd_foreign, "data/derived/bunmd_foreign.csv")
cat(sprintf("Wrote data/derived/bunmd_foreign.csv: %d applicants, %d origins\n",
            nrow(bunmd_foreign), uniqueN(bunmd_foreign$origin)))
rm(bunmd, bunmd_foreign); invisible(gc())

## ============================================================
## Table S1: foreign-born applicants by country of birth
## ============================================================
## Counts are computed; the display labels and exclusion reasons are
## hand-curated editorial commentary.

panel_a <- data.table(
    origin  = ORIGINS_11,
    display = c("Italy", "Greece", "Germany", "Poland", "Hungary",
                "Austria", "Russia/USSR", "Japan", "China", "Egypt", "Iran"))
panel_a <- merge(panel_a, origin_counts[, .(origin, N = n_post_race_drop)],
                 by = "origin", sort = FALSE)[order(-N)]
panel_a[display == "Germany", display := "Germany\\textsuperscript{a}"]
panel_a[display == "Greece",  display := "Greece\\textsuperscript{b}"]
panel_a[display == "Hungary", display := "Hungary\\textsuperscript{c}"]
subtotal_a <- sum(panel_a$N)

panel_b <- data.table(
    bpl_string = c("Mexico", "Canada", "Cuba", "England", "Ireland",
                   "Philippines", "Portugal", "Yugoslavia",
                   "Czechoslovakia", "Netherlands"),
    reason = c(
        "Spanish surname convention (paternal $+$ maternal)",
        "Majority English-speaking",
        "Spanish surname convention",
        "Reference population defining ``English''",
        "English-speaking",
        "Hispanic-origin naming following Spanish colonization",
        "No $n$-gram profile built; small analytic cell",
        "Heterogeneous multi-ethnic origin",
        "No $n$-gram profile built; small analytic cell",
        "Dutch name patterns overlap heavily with German and English"))
panel_b <- merge(panel_b, bpl_counts[, .(bpl_string, N = n_post_race_drop)],
                 by = "bpl_string", sort = FALSE)[order(-N)]

total_foreign <- sum(bpl_counts$n_post_race_drop)
other_N    <- total_foreign - subtotal_a - sum(panel_b$N) - n_territory
subtotal_b <- total_foreign - subtotal_a

tex <- c(
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\small",
    "\\caption{Foreign-born male SS-5 applicants (1936--1970), by country of birth.}",
    "\\label{tab:bunmd_counts}",
    "\\begin{tabular}{lrp{0.45\\columnwidth}}",
    "\\toprule",
    "Country of birth & N & Reason for exclusion \\\\",
    "\\midrule",
    "\\multicolumn{3}{l}{\\textit{(a) 11 analysis origins}} \\\\",
    "\\midrule",
    paste0(panel_a$display, " & ", fmt_int(panel_a$N), " & --- \\\\"),
    "[2pt]",
    paste0("\\textbf{Subtotal} & \\textbf{", fmt_int(subtotal_a), "} & \\\\"),
    "\\midrule",
    "\\multicolumn{3}{l}{\\textit{(b) Origins not included in analysis}} \\\\",
    "\\midrule",
    paste0(panel_b$bpl_string, " & ", fmt_int(panel_b$N), " & ",
           panel_b$reason, " \\\\"),
    ## These are from the 11 analysis origins but applied outside the 50
    ## states and DC, so they get their own row rather than being folded
    ## silently into "Other" and leaving the panels not adding up.
    paste0("\\quad \\textit{of the 11 origins, applied from a US territory} & ",
           fmt_int(n_territory),
           " & No census division \\\\"),
    paste0("Other foreign-born & ", fmt_int(other_N),
           " & Remaining smaller national-origin groups \\\\"),
    "[2pt]",
    paste0("\\textbf{Subtotal} & \\textbf{", fmt_int(subtotal_b), "} & \\\\"),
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

writeLines(tex, "output/tables/tab_bunmd_counts.tex")
cat("Wrote output/tables/tab_bunmd_counts.tex\n")
