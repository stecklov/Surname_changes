## 02b_overlap_shares.R
##
## Diagnostic, not part of the main results. Reports how far the origin
## surname pools overlap the England-1851 list, both by token and by unique
## name, which is what the overlap cleaning in 02_process_many_names.R removes.
##
## Input:   data/bunmd_foreign.csv, data/english_reference.csv
## Output:  data/overlap_shares_tokens.csv, data/overlap_shares_unique.csv
##
## Run from `current/` with Rscript R/02b_overlap_shares.R

library(data.table)

dt <- fread("data/bunmd_foreign.csv")

clean_last_names <- function(w) {
    w[w == "" | w == "UNK" | w == "UNKNOWN"] <- NA
    w <- gsub(" (JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("(JR|SR|II|III|IV|MD)$", "", w)
    w <- gsub("[-'/*%]", "", w)
    w <- gsub("\\?+", "", w)
    w <- gsub(" ", "", w)
    w[!is.na(w) & nchar(w) < 3] <- NA
    w
}

dt[, father_lname := clean_last_names(father_lname)]
dt <- dt[!is.na(father_lname)]

eng <- fread("data/english_reference.csv")
eng_set <- unique(eng[origin == "england_1851" & !is.na(lname) & nchar(lname) > 2]$lname)

## 11 analysis origins (drop Ireland, consistent with 02_process_many_names.R)
analysis_origins <- setdiff(unique(dt$origin), "Ireland")

out <- dt[origin %in% analysis_origins,
          .(N_tokens   = .N,
            N_dropped  = sum(father_lname %in% eng_set),
            pct_drop   = round(100 * mean(father_lname %in% eng_set), 1)),
          by = origin][order(pct_drop)]

cat("\n=== Token-weighted share of father surnames in the 1851 England list ===\n")
print(out)

## Also report unique-name overlap, for comparison
uniq <- dt[origin %in% analysis_origins,
           .(N_unique       = uniqueN(father_lname),
             N_unique_drop  = sum(unique(father_lname) %in% eng_set),
             pct_unique     = round(100 * mean(unique(father_lname) %in% eng_set), 1)),
           by = origin][order(pct_unique)]

cat("\n=== Unique-surname share in the 1851 England list ===\n")
print(uniq)

fwrite(out,  "data/overlap_shares_tokens.csv")
fwrite(uniq, "data/overlap_shares_unique.csv")
cat("\nWrote data/overlap_shares_tokens.csv and data/overlap_shares_unique.csv\n")
