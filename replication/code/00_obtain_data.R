## 00_obtain_data.R
## PURPOSE: place the four raw inputs in data/raw/, then verify the pipeline can
##          run. Every step is idempotent, so re-running is safe.
## OUT:     data/raw/bunmd_v2.csv                  (manual; see section 1)
##          data/raw/ipumsi_*.xml + .dat.gz        IPUMS International, GB 1851
##          data/raw/usa_*.xml    + .dat.gz        IPUMS USA, 1930 5%
##          data/raw/oasdi_zip05_combined_new.csv  SSA benefits by ZIP, 2005
## NOTE:    <1s if all four are present; the OASDI download takes ~3 min.
##
## Used by: bunmd 01 and 04, ipumsi 02, usa 06, oasdi 01.

library(data.table)

RAW <- "data/raw"
dir.create(RAW, recursive = TRUE, showWarnings = FALSE)


## ============================================================
## 1. BUNMD v2 -- public, but downloaded by hand
## ============================================================
## Berkeley Unified Numident Mortality Database, 49,337,827 records, 7 GB.
## Free and unrestricted: download bunmd_v2.zip from
## https://doi.org/10.7910/DVN/TTWNK8, unzip, and place the CSV or a symlink at
## data/raw/bunmd_v2.csv. Not fetched automatically because the terms of use ask
## that users download it from source rather than receive a copy.

BUNMD_CSV <- file.path(RAW, "bunmd_v2.csv")

## The 16 columns the pipeline reads, checked against the header in section 5.
BUNMD_VARS <- c("ssn", "zip_residence", "lname", "byear",
                "socstate", "socstate_string", "sex",
                "bpl", "bpl_string",
                "father_lname", "mother_lname",
                "fname", "father_fname", "mother_fname",
                "race_first", "age_first_application")

if (!file.exists(BUNMD_CSV)) {
    stop("Missing ", BUNMD_CSV, ".\n",
         "  BUNMD v2 is free but is not fetched automatically.\n",
         "  Download bunmd_v2.zip from https://doi.org/10.7910/DVN/TTWNK8,\n",
         "  unzip it, and place the csv (or a symlink) at that path.")
}
cat("1. BUNMD: present\n")


## ============================================================
## 2 and 3. The two IPUMS extracts
## ============================================================
## Both use the same API: define, submit, wait, download. Requires an API key in
## IPUMS_API_KEY (https://account.ipums.org/api_keys) and, for IPUMS
## International, an approved project. wait_for_extract() blocks until the
## extract is built, usually a few minutes.

ipums_ready <- function(prefix, required_vars) {
    for (xml in Sys.glob(file.path(RAW, paste0(prefix, "*.xml")))) {
        if (!file.exists(sub("\\.xml$", ".dat.gz", xml))) next
        vars <- ipumsr::read_ipums_ddi(xml)$var_info$var_name
        if (all(required_vars %in% vars)) return(xml)
    }
    NA_character_
}

## Matching on variables rather than filename means an extract downloaded by
## hand, under any extract number, is recognised and reused.
fetch_ipums <- function(collection, sample, required_vars, description) {
    library(ipumsr)
    if (Sys.getenv("IPUMS_API_KEY") == "")
        stop("IPUMS_API_KEY is not set; cannot request the ", collection,
             " extract. Set it, or download sample ", sample, " with variables ",
             paste(required_vars, collapse = ", "), " by hand into ", RAW, ".")

    extract <- define_extract_micro(collection  = collection,
                                    description = description,
                                    samples     = sample,
                                    variables   = required_vars)
    extract <- wait_for_extract(submit_extract(extract))
    files <- download_extract(extract, download_dir = RAW)
    files[endsWith(files, ".xml")][1]
}

## --- 2. England 1851, the reference corpus -------------------------------
## IPUMS International sample uk1851c, the GB 1851 2% national sample (Schuerer
## & Woollard). NAMELAST is the surname; RELATE selects household heads, so a
## family contributes one surname. This is the only external definition of
## "English" in the analysis.
GB_VARS <- c("NAMELAST", "RELATE")

gb_xml <- ipums_ready("ipumsi_", GB_VARS)
if (is.na(gb_xml)) {
    cat("2. GB 1851: requesting from IPUMS International...\n")
    gb_xml <- fetch_ipums("ipumsi", "uk1851c", GB_VARS,
                          "Name changes: GB 1851 household-head surnames")
}
cat(sprintf("2. GB 1851: %s\n", basename(gb_xml)))

## --- 3. The 1930 census, for the age-at-immigration bound ----------------
## IPUMS USA sample us1930b. Used only by 06, to bound the unobserved-change
## multiplier from the share who arrived as children. PERWT weights the 5%
## sample up. 1930 asked YRIMMIG; some extracts serve YRSUSA1 instead, and 06
## accepts either.
US_VARS <- c("AGE", "BPL", "YRIMMIG", "PERWT")

us_xml <- ipums_ready("usa_", c("AGE", "BPL", "PERWT"))
if (is.na(us_xml)) {
    cat("3. 1930 census: requesting from IPUMS USA...\n")
    us_xml <- fetch_ipums("usa", "us1930b", US_VARS,
                          "Name changes: 1930 age at immigration")
}
cat(sprintf("3. 1930 census: %s\n", basename(us_xml)))


## ============================================================
## 4. OASDI retirement benefits by ZIP, 2005
## ============================================================
## SSA's public release "OASDI Beneficiaries by State and ZIP Code", one HTML
## table per state. www.ssa.gov returns 403 to scripted requests, so the pages
## come from the Wayback Machine. Downloads are cached in
## data/raw/oasdi_html_2005/, so a re-run resumes after a partial failure.

OASDI_CSV  <- file.path(RAW, "oasdi_zip05_combined_new.csv")
OASDI_YEAR <- 2005
OASDI_HTML <- file.path(RAW, sprintf("oasdi_html_%d", OASDI_YEAR))
POLITE_PAUSE <- 2   # seconds between Wayback requests

## Territories are downloaded, but 01 drops territorial applicants, so those
## rows are never matched.
OASDI_STATES <- c(
    "al","ak","az","ar","ca","co","ct","de","dc","fl","ga","hi","id","il",
    "in","ia","ks","ky","la","me","md","ma","mi","mn","ms","mo","mt","ne",
    "nv","nh","nj","nm","ny","nc","nd","oh","ok","or","pa","ri","sc","sd",
    "tn","tx","ut","vt","va","wa","wv","wi","wy",
    "as","gu","mp","pr","vi")

if (file.exists(OASDI_CSV)) {
    cat("4. OASDI: present\n")
} else {
    library(rvest)
    dir.create(OASDI_HTML, recursive = TRUE, showWarnings = FALSE)

    ## Exponential backoff: Wayback rate-limits at this volume.
    fetch_state <- function(abbr) {
        dest <- file.path(OASDI_HTML, paste0(abbr, ".html"))
        if (file.exists(dest) && file.info(dest)$size > 10000) return(dest)

        ssa_url <- sprintf(
            "https://www.ssa.gov/policy/docs/statcomps/oasdi_zip/%d/%s.html",
            OASDI_YEAR, abbr)
        url <- paste0("https://web.archive.org/web/2020/", ssa_url)

        for (attempt in 1:5) {
            cat(sprintf("   %s (attempt %d)\n", abbr, attempt))
            ok <- tryCatch({
                download.file(url, dest, quiet = TRUE, mode = "wb")
                file.exists(dest) && file.info(dest)$size > 10000
            }, error = function(e) FALSE)
            if (ok) { Sys.sleep(POLITE_PAUSE); return(dest) }
            if (file.exists(dest)) file.remove(dest)
            Sys.sleep(POLITE_PAUSE * 2^attempt)
        }
        stop("Wayback failed for ", abbr, " after 5 tries. Open\n  ", ssa_url,
             "\nin a browser, save the HTML to ", dest, ", and re-run.")
    }

    cat("4. OASDI: downloading 56 state pages via the Wayback Machine...\n")
    for (abbr in OASDI_STATES) fetch_state(abbr)

    ## One table per page, 11 columns. All are kept, though only zip and
    ## zip_ben are read downstream.
    ##   (1)     "Field office and ZIP Code", a combined stub column
    ##   (2-7)   beneficiary counts: total, retired, disabled, widow, spouse, child
    ##   (8-10)  benefits paid: total, retired, widow
    ##   (11)    benefits to those aged 65+
    ## Dollar amounts are in thousands.
    ##
    ## Row type is identified from the stub alone: a bare 5-digit ZIP is a
    ## record, anything else a state total or field-office subtotal.
    COLS <- c("stub",
              "total_number", "retired_number", "disabled_number",
              "widow_number", "spouse_number", "children_number",
              "total_benefits", "retired_benefits",
              "widow_benefits", "age65_benefits")

    parse_state <- function(abbr) {
        tbl <- as.data.table(html_table(
            read_html(file.path(OASDI_HTML, paste0(abbr, ".html"))),
            fill = TRUE)[[1]])
        setnames(tbl, 1:11, COLS)
        tbl[, state := abbr]
        tbl
    }

    cat("   parsing...\n")
    raw <- rbindlist(lapply(OASDI_STATES, parse_state),
                     fill = TRUE, use.names = TRUE)

    ## Counts arrive as strings with thousands separators.
    for (col in setdiff(COLS, "stub"))
        set(raw, j = col,
            value = suppressWarnings(as.integer(gsub("[,\\s]", "", raw[[col]]))))

    raw[, stub := trimws(as.character(stub))]
    zips <- raw[grepl("^[0-9]{5}$", stub)]

    ## zip_ben: average monthly retirement benefit per retired-worker
    ## beneficiary, in thousands of dollars. The only derived column.
    ##
    ## A handful of ZIPs have no retired beneficiaries, giving NaN or Inf. Both
    ## are forced to NA here: is.na(Inf) is FALSE, so an Inf would clear every
    ## missing-value check downstream and rank as the highest benefit.
    zips[, zip_ben := retired_benefits / retired_number]
    zips[!is.finite(zip_ben), zip_ben := NA_real_]

    setnames(zips, "stub", "zip")
    fwrite(zips, OASDI_CSV)
    cat(sprintf("   wrote %s: %s ZIPs, %d with no retired beneficiaries\n",
                basename(OASDI_CSV), format(nrow(zips), big.mark = ","),
                sum(is.na(zips$zip_ben))))
}


## ============================================================
## 5. Preflight
## ============================================================
## Three failure modes:
##   (a) a file is missing;
##   (b) a glob is ambiguous -- 02 and 06 take Sys.glob(...)[1], so two IPUMS
##       extracts means whichever sorts first wins silently;
##   (c) a file is present but lacks a required column.

problems <- character(0)
note <- function(...) problems <<- c(problems, sprintf(...))

## (b) exactly one usable extract of each kind
for (prefix in c("ipumsi_", "usa_")) {
    xmls <- Sys.glob(file.path(RAW, paste0(prefix, "*.xml")))
    if (length(xmls) > 1)
        note("%d %s*.xml extracts present (%s). 02 and 06 take the first match, so remove the ones you do not want.",
             length(xmls), prefix, paste(basename(xmls), collapse = ", "))
    for (xml in xmls)
        if (!file.exists(sub("\\.xml$", ".dat.gz", xml)))
            note("%s has no matching .dat.gz -- the DDI alone cannot be read.",
                 basename(xml))
}

## (c) required columns. fread(nrows = 0) reads the header only.
missing_bunmd <- setdiff(BUNMD_VARS, names(fread(BUNMD_CSV, nrows = 0)))
if (length(missing_bunmd))
    note("bunmd_v2.csv lacks: %s", paste(missing_bunmd, collapse = ", "))

missing_oasdi <- setdiff(c("zip", "zip_ben"), names(fread(OASDI_CSV, nrows = 0)))
if (length(missing_oasdi))
    note("oasdi csv lacks: %s", paste(missing_oasdi, collapse = ", "))

for (check in list(list("ipumsi_", GB_VARS), list("usa_", c("AGE","BPL","PERWT")))) {
    if (is.na(ipums_ready(check[[1]], check[[2]])))
        note("no %s*.xml carries %s", check[[1]],
             paste(check[[2]], collapse = ", "))
}

## Re-check the Inf guard on the file as it stands.
oasdi_ben <- fread(OASDI_CSV, select = "zip_ben")$zip_ben
if (any(!is.na(oasdi_ben) & !is.finite(oasdi_ben)))
    note("oasdi zip_ben contains non-finite values; they must be NA, not Inf.")

cat("\n=== Preflight ===\n")
if (length(problems)) {
    for (p in problems) cat(" - ", p, "\n", sep = "")
    stop(length(problems), " problem(s) in data/raw/; fix these before running 01.")
}
cat("All four inputs present and readable. Run 01_prepare_data.R next.\n")
