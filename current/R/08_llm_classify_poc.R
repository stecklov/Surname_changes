## 08_llm_classify_poc.R
## Proof-of-concept: compare n-gram pipeline vs LLM classification
## on the Table 1 name-change cases from the paper.
##
## Calls claude CLI via subscription (no API key).

library(jsonlite)

## ============================================================
## (1) Table 1 cases — hard-coded from the paper
## ============================================================

cases <- data.frame(
    origin       = c("Greece", "Greece", "Greece", "Greece", "Greece", "Greece",
                     "Italy",
                     "Poland", "Poland", "Poland", "Poland", "Poland", "Poland", "Poland", "Poland",
                     "Poland", "Poland",
                     "Germany", "Germany", "Germany", "Germany", "Germany",
                     "Germany", "Germany", "Germany", "Germany",
                     "Egypt", "Egypt", "Egypt", "Egypt", "Egypt", "Egypt",
                     "China", "China", "China", "China", "China"),
    father_lname = c(rep("PAPADOPOULOS", 6),
                     "CARUSO",
                     rep("ROSENBERG", 8),
                     rep("KOWALSKI", 2),
                     rep("SCHMIDT", 9),
                     rep("YOUSSEF", 6),
                     rep("WANG", 5)),
    son_lname    = c("PAPPAS", "PAPAS", "PAPADO", "PATTERSON", "POPE", "PARRIS",
                     "CARR",
                     "ROSEN", "ROZENBERG", "BERG", "ENOCH", "ROSS", "ROSE", "ROEN", "OSTER",
                     "KOWAL", "KAY",
                     "RUBARTH", "GRUNDGEIGER", "ELSNER", "BINTZ", "HOFFMAN",
                     "SMITH", "STEVENS", "BAXTER", "THONGYOO",
                     "SAWIRIS", "EFFAT", "FARAG", "AYOUB", "ELIAHOU", "MARAY",
                     "WONG", "YEE", "LAI", "KOENIG", "PRINCE"),
    ## Our pipeline's classification (from Table 1 in the paper)
    our_label    = c("retaining", "retaining", "retaining", "hiding", "hiding", "hiding",
                     "hiding",
                     "retaining", "retaining", "retaining", "retaining", "hiding", "hiding", "hiding", "hiding",
                     "retaining", "hiding",
                     "retaining", "retaining", "retaining", "retaining", "retaining",
                     "hiding", "hiding", "hiding", "hiding",
                     "retaining", "retaining", "retaining", "retaining", "retaining", "hiding",
                     "retaining", "retaining", "retaining", "retaining", "hiding"),
    stringsAsFactors = FALSE
)

cat("Table 1 cases:", nrow(cases), "name changes\n\n")

## ============================================================
## (2) Build prompt
## ============================================================

prompt_header <- 'You are classifying immigrant surname changes in the early-to-mid 20th century United States.

For each case below, you are given:
- The immigrant father\'s origin country
- The father\'s surname
- The son\'s surname (which differs from the father\'s)

Classify each change as one of:
- "retaining": the new name clearly signals a recognizable ethnic/foreign origin
  (e.g., shortening a Greek name to another Greek name, or adopting a maternal
  surname that is still recognizably foreign)
- "hiding": the new name clearly conceals the ethnic origin, typically by
  adopting an English-sounding surname
- "ambiguous": the change does not fit neatly into either category. Examples:
  adopting a name from a *different* foreign origin (e.g., Chinese to German),
  biblical or Semitic names that may or may not read as English, or names whose
  ethnic signal is unclear

Return ONLY a JSON array with one object per case, each having these fields:
  "id" (integer, 1-based row number),
  "label" ("retaining", "hiding", or "ambiguous"),
  "reason" (one short sentence explaining the classification)

Cases:
'

case_lines <- paste0(
    seq_len(nrow(cases)), ". ",
    cases$origin, ": ", cases$father_lname, " -> ", cases$son_lname
)
prompt_text <- paste0(prompt_header, paste(case_lines, collapse = "\n"))

cat("Prompt:\n")
cat(prompt_text)
cat("\n\n")

## ============================================================
## (3) Call claude via CLI subscription
## ============================================================

## Write prompt to temp file (avoids shell escaping issues)
tmp_prompt <- tempfile(fileext = ".txt")
writeLines(prompt_text, tmp_prompt)

## Unset API key so claude uses subscription
old_key <- Sys.getenv("ANTHROPIC_API_KEY")
Sys.unsetenv("ANTHROPIC_API_KEY")

cmd <- sprintf(
    'claude -p --model claude-haiku-4-5-20251001 --output-format text < "%s"',
    tmp_prompt
)
cat("Calling claude CLI...\n")
raw <- system(cmd, intern = TRUE)
result_text <- paste(raw, collapse = "\n")

## Restore key
if (nchar(old_key) > 0) Sys.setenv(ANTHROPIC_API_KEY = old_key)
unlink(tmp_prompt)

cat("Raw response:\n")
cat(result_text, "\n\n")

## ============================================================
## (4) Parse JSON response
## ============================================================

## Extract JSON array (strip any markdown fences)
json_text <- sub(".*?(\\[)", "\\1", result_text)
json_text <- sub("\\].*", "]", json_text)

llm_results <- tryCatch(
    fromJSON(json_text),
    error = function(e) {
        cat("JSON parse error:", e$message, "\n")
        cat("Attempted to parse:\n", json_text, "\n")
        NULL
    }
)

if (is.null(llm_results)) {
    cat("Could not parse LLM response. Exiting.\n")
    q("no")
}

## ============================================================
## (5) Compare
## ============================================================

cases$llm_label  <- llm_results$label
cases$llm_reason <- llm_results$reason
cases$agree      <- cases$our_label == cases$llm_label

cat("\n=== COMPARISON ===\n\n")
cat(sprintf("%-8s %-14s -> %-14s  %-10s %-10s  %s\n",
            "Origin", "Father", "Son", "Pipeline", "LLM", "LLM reason"))
cat(strrep("-", 100), "\n")
for (i in seq_len(nrow(cases))) {
    cat(sprintf("%-8s %-14s -> %-14s  %-10s %-10s  %s\n",
                cases$origin[i], cases$father_lname[i], cases$son_lname[i],
                cases$our_label[i], cases$llm_label[i],
                cases$llm_reason[i]))
}

cat(sprintf("\nExact agreement: %d / %d (%.0f%%)\n",
            sum(cases$agree), nrow(cases),
            100 * mean(cases$agree)))

## Summary by LLM label
cat("\nLLM label distribution:\n")
print(table(cases$llm_label))

## Crosstab
cat("\nPipeline vs LLM crosstab:\n")
print(table(Pipeline = cases$our_label, LLM = cases$llm_label))
