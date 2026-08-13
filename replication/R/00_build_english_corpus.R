## 00_build_english_corpus.R
##
## Step 0 of the pipeline. Builds the England-1851 reference corpus that the
## surname classifier scores against: the pool of names treated as "English",
## so that a son's surname resembling this pool is read as an English change.
##
## Source is the IPUMS International Great Britain 1851 2% national sample
## (Schuerer & Woollard), sample uk1851c, restricted to household heads.
##
## Input:   IPUMS uk1851c extract (NAMELAST, RELATE). Fetched via the IPUMS
##          API if no ipumsi_*.xml + .dat.gz pair is already under data/.
##          Needs IPUMS_API_KEY and an approved IPUMS International project.
## Output:  data/english_reference.csv  (columns: origin, lname)
## Runtime: under a minute once the extract is local.
##
## Two details that affect the numbers downstream:
##
##   Surnames are tokenised on whitespace, so a raw NAMELAST carrying an
##   honorific or transcription mark ("ABBOT SR", "ASHWORTH ?") contributes
##   several corpus entries. 81,774 household heads yield 82,095 tokens. The
##   resulting fragments are harmless because every consumer re-cleans the
##   corpus on read, stripping "?" and dropping tokens under three characters.
##
##   Only the england_1851 corpus is built here. The origin-side n-gram
##   profiles are not corpus-based at all: 02_process_many_names.R builds them
##   from BUNMD father surnames within each origin.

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
fwrite(out, "data/english_reference.csv")
cat("Wrote data/english_reference.csv\n")
