## 11_llm_changers.R
## LLM validation of changer classification (ethnicity_retaining vs ethnicity_hiding)
## Balanced sample: ~500 hiding + ~500 retaining, unique triplets

library(data.table)
library(jsonlite)

set.seed(42)

## ============================================================
## (1) Build sample of unique (origin, father_lname, son_lname) triplets
## ============================================================

dt <- fread("data/many_countries_classified.csv")
changers <- dt[origin != "Ireland" & mismatch == TRUE &
               change_type %in% c("ethnicity_retaining", "ethnicity_hiding")]

trips <- unique(changers[, .(origin, father_lname, lname, change_type)])

## Hiding: all from small origins, sample from large
hide <- trips[change_type == "ethnicity_hiding"]
ret  <- trips[change_type == "ethnicity_retaining"]

cat("Unique hiding triplets:", nrow(hide), "\n")
cat("Unique retaining triplets:", nrow(ret), "\n\n")

## Sample ~500 of each, balanced by origin
sample_group <- function(grp, target_per_origin = 50) {
    grp[, .SD[sample(.N, min(.N, target_per_origin))], by = origin]
}

hide_sample <- sample_group(hide, 50)
ret_sample  <- sample_group(ret, 50)

cat("Hiding sample:\n")
print(hide_sample[, .N, by = origin][order(-N)])
cat("\nRetaining sample:\n")
print(ret_sample[, .N, by = origin][order(-N)])

sample_dt <- rbind(hide_sample, ret_sample)
sample_dt <- sample_dt[sample(.N)]  # shuffle
cat("\nTotal sample:", nrow(sample_dt), "\n\n")

## ============================================================
## (2) Batch and call LLM
## ============================================================

BATCH_SIZE <- 50

prompt_header <- 'You are classifying surname changes by immigrants to the United States in the early-to-mid 20th century.

For each case you are given the immigrant\'s origin country, the father\'s surname, and the son\'s different surname.

Would a typical American recognize the son\'s new surname as belonging to someone from that origin country?

Classify as:
- "retaining": yes, the new name still signals that origin
  (e.g., PAPADOPOULOS -> PAPPAS still sounds Greek)
- "hiding": no, the new name would not be associated with that origin —
  it passes as American/English
  (e.g., MUELLER -> MILLER, ROSENBERG -> ROSS)
- "ambiguous": unclear — reasonable people could disagree

Return ONLY a JSON array with one object per case:
  "id" (integer, matching the number below),
  "label" ("retaining", "hiding", or "ambiguous"),
  "reason" (one short sentence)

Cases:
'

sample_dt[, batch := ceiling(.I / BATCH_SIZE)]
n_batches <- max(sample_dt$batch)
cat("Sending", n_batches, "batches of up to", BATCH_SIZE, "names\n\n")

old_key <- Sys.getenv("ANTHROPIC_API_KEY")
Sys.unsetenv("ANTHROPIC_API_KEY")

all_results <- list()
t0 <- Sys.time()

for (b in seq_len(n_batches)) {
    batch_rows <- sample_dt[batch == b]
    case_lines <- paste0(
        seq_len(nrow(batch_rows)), ". ",
        batch_rows$origin, ": ", batch_rows$father_lname, " -> ", batch_rows$lname
    )
    prompt_text <- paste0(prompt_header, paste(case_lines, collapse = "\n"))

    tmp <- tempfile(fileext = ".txt")
    writeLines(prompt_text, tmp)

    cmd <- sprintf(
        'claude -p --model claude-haiku-4-5-20251001 --output-format text < "%s"',
        tmp
    )

    cat(sprintf("Batch %d/%d (%d cases)...", b, n_batches, nrow(batch_rows)))
    raw <- system(cmd, intern = TRUE)
    result_text <- paste(raw, collapse = "\n")
    unlink(tmp)

    json_text <- sub(".*?(\\[)", "\\1", result_text)
    json_text <- sub("\\].*", "]", json_text)

    parsed <- tryCatch(fromJSON(json_text), error = function(e) NULL)

    if (is.null(parsed) || nrow(parsed) != nrow(batch_rows)) {
        cat(" PARSE ERROR — skipping\n")
        cat("  Raw:", substr(result_text, 1, 200), "\n")
        next
    }

    batch_rows[, llm_label  := parsed$label]
    batch_rows[, llm_reason := parsed$reason]
    all_results[[b]] <- batch_rows
    cat(" done\n")
}

elapsed <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
cat(sprintf("\nFinished in %.1f minutes\n\n", elapsed))

if (nchar(old_key) > 0) Sys.setenv(ANTHROPIC_API_KEY = old_key)

## ============================================================
## (3) Analyze results
## ============================================================

results <- rbindlist(all_results)
cat("Successfully classified:", nrow(results), "/", nrow(sample_dt), "cases\n\n")

results[, pipeline_label := ifelse(change_type == "ethnicity_hiding", "hiding", "retaining")]

cat("=== CROSSTAB: Pipeline vs LLM ===\n\n")
print(table(Pipeline = results$pipeline_label, LLM = results$llm_label))

cat("\n=== By origin ===\n\n")
by_origin <- results[, .(
    N = .N,
    pipe_hiding = sum(pipeline_label == "hiding"),
    pipe_retaining = sum(pipeline_label == "retaining"),
    llm_hiding = sum(llm_label == "hiding"),
    llm_ambiguous = sum(llm_label == "ambiguous"),
    llm_retaining = sum(llm_label == "retaining")
), by = origin][order(-N)]
print(by_origin)

## Disagreements: pipeline=retaining but LLM=hiding
cat("\n=== Pipeline says RETAINING, LLM says HIDING (sample) ===\n\n")
d1 <- results[pipeline_label == "retaining" & llm_label == "hiding"]
if (nrow(d1) > 0) {
    print(d1[sample(min(.N, 20)), .(origin, father_lname, lname, llm_reason)])
}

## Disagreements: pipeline=hiding but LLM=retaining
cat("\n=== Pipeline says HIDING, LLM says RETAINING (sample) ===\n\n")
d2 <- results[pipeline_label == "hiding" & llm_label == "retaining"]
if (nrow(d2) > 0) {
    print(d2[sample(min(.N, 20)), .(origin, father_lname, lname, llm_reason)])
}

## Save
fwrite(results, "data/llm_changer_results.csv")
cat("\nWrote data/llm_changer_results.csv\n")
