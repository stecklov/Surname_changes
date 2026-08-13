## 00_build_corpus.R
##
## Build the England-1851 reference corpus used by the surname classifier.
##
## This replaces the previously shipped static data/all_texts.csv. That file
## was a given input with no construction path in the package; this script
## derives it from its actual source, the IPUMS International Great Britain
## 1851 2% national sample (Schuerer & Woollard), sample code uk1851c.
##
## Input:  IPUMS International uk1851c extract (NAMELAST, RELATE).
##         Fetched via the IPUMS API if not already present under data/,
##         using the same mechanism as 10b_age_at_immigration.R.
## Output: data/all_texts.csv  (columns: origin, lname)
##
## Reproduction note. The corpus is the surname of every household head
## (RELATE == 1), tokenised on whitespace. The tokenisation matters: raw
## NAMELAST values carry honorifics and transcription marks ("ABBOT SR",
## "ASHWORTH ?"), and splitting on spaces turns each into several corpus
## entries. That is what the original corpus did, so it is reproduced here.
## Verified against the shipped all_texts.csv: 81,774 household heads ->
## 82,095 tokens, identical as a sorted multiset.
##
## The resulting junk tokens (bare "?", "SR", "ESQ", stray U+0085) are
## harmless: every consumer cleans the corpus on read via clean_last_names()
## or an equivalent filter, which strips "?" and drops tokens under three
## characters.
##
## Only the england_1851 corpus is built. The shipped all_texts.csv also
## carried 14 origin-specific corpora (Italy, Germany, Poland, ...), but no
## script in this package ever reads them -- every consumer subsets to
## origin == "england_1851". The origin-side n-gram profiles are built from
## BUNMD father surnames in 02_process_many_names.R, not from this file.

library(data.table)
library(ipumsr)

SAMPLE       <- "uk1851c"                    # GB 1851, 2% national sample
REQUEST_VARS <- c("NAMELAST", "RELATE")

## ---- locate (or fetch) the IPUMS GB 1851 extract ----
find_usable_extract <- function() {
    for (xml in Sys.glob("data/ipumsi_*.xml")) {
        dat <- sub("\\.xml$", ".dat.gz", xml)
        if (!file.exists(dat)) next
        ddi <- tryCatch(read_ipums_ddi(xml), error = function(e) NULL)
        if (is.null(ddi)) next
        if (all(REQUEST_VARS %in% ddi$var_info$var_name)) return(xml)
    }
    NA_character_
}

ddi_path <- find_usable_extract()

if (is.na(ddi_path)) {
    cat("No usable IPUMS GB 1851 extract found under data/. ",
        "Submitting one via the IPUMS API...\n", sep = "")
    if (Sys.getenv("IPUMS_API_KEY") == "") {
        stop("IPUMS_API_KEY is not set. Register a free IPUMS account, ",
             "generate an API key at https://account.ipums.org/api_keys, ",
             "and put IPUMS_API_KEY=... in ~/.Renviron (or set via ",
             "set_ipums_api_key()). Access to IPUMS International also ",
             "requires an approved project; see ",
             "https://international.ipums.org/international/. Then re-run.")
    }
    ext <- define_extract_micro(
        collection  = "ipumsi",
        description = "Name changes replication: GB 1851 household-head surnames",
        samples     = SAMPLE,
        variables   = REQUEST_VARS
    )
    ext <- submit_extract(ext)
    cat(sprintf("Submitted IPUMS extract %s; waiting for it to complete...\n",
                ext$number))
    ext <- wait_for_extract(ext)
    files <- download_extract(ext, download_dir = "data")
    ddi_path <- files[endsWith(files, ".xml")][1]
    cat(sprintf("Downloaded to %s\n", ddi_path))
}

ddi <- read_ipums_ddi(ddi_path)
gb  <- as.data.table(read_ipums_micro(ddi, verbose = FALSE))
cat(sprintf("Loaded GB 1851 extract (%s): %d persons\n",
            basename(ddi_path), nrow(gb)))

## ---- household heads only ----
heads <- gb[as.integer(RELATE) == 1]
cat(sprintf("Household heads (RELATE == 1): %d\n", nrow(heads)))

## ---- tokenise on whitespace (see reproduction note above) ----
lname <- strsplit(paste(as.character(heads$NAMELAST), collapse = " "),
                  " ", fixed = TRUE)[[1]]
lname <- lname[lname != ""]
cat(sprintf("Corpus tokens: %d\n", length(lname)))

out <- data.table(origin = "england_1851", lname = lname)
fwrite(out, "data/all_texts.csv")
cat("Wrote data/all_texts.csv\n")
