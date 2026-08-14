## 09_llm_prechangers.R
## LLM validation of pre-changer classification
## Sends unique (origin, surname) pairs to claude CLI (subscription)
## and compares LLM judgment to pipeline labels.

library(data.table)
library(jsonlite)

set.seed(42)

## ============================================================
## (1) Build sample of unique names
## ============================================================

dt <- fread("data/many_countries_classified.csv")
dt <- dt[origin != "Ireland" & mismatch == FALSE &
         change_type %in% c("no_change", "pre_changer")]

## unique (origin, surname, change_type) — one row per name per origin
names_dt <- unique(dt[, .(origin, lname, change_type)])

## Pre-hidden: all from small origins, sample from large
pre <- names_dt[change_type == "pre_changer"]
small_origins <- pre[, .N, by = origin][N <= 60]$origin
large_origins <- pre[, .N, by = origin][N > 60]$origin

pre_sample <- rbind(
    pre[origin %in% small_origins],
    pre[origin %in% large_origins, .SD[sample(.N, min(.N, 60))], by = origin]
)
cat("Pre-hidden sample:", nrow(pre_sample), "names\n")
print(pre_sample[, .N, by = origin][order(-N)])

## No-change control: match the same N per origin as pre-hidden sample
nc <- names_dt[change_type == "no_change"]
nc_sample <- nc[, .SD[sample(.N, min(.N,
    pre_sample[origin == .BY$origin, .N]))], by = origin]
cat("\nNo-change control:", nrow(nc_sample), "names\n")
print(nc_sample[, .N, by = origin][order(-N)])

## Combine
sample_dt <- rbind(pre_sample, nc_sample)
## Shuffle so pipeline labels don't cluster
sample_dt <- sample_dt[sample(.N)]
cat("\nTotal sample:", nrow(sample_dt), "names\n\n")

## ============================================================
## (2) Batch and call LLM
## ============================================================

BATCH_SIZE <- 50

prompt_header <- 'You are classifying immigrant surnames in the early-to-mid 20th century United States.

For each case below, you are given an immigrant\'s origin country and their surname.
This person reports the SAME surname as their father. Your task: does this surname
look like it was already changed to an English-sounding name before we observe it,
or does it retain a recognizable ethnic/foreign origin?

Classify each as:
- "ethnic": the name clearly signals a recognizable foreign/ethnic origin
- "english": the name sounds English and could plausibly be an already-changed name
- "ambiguous": unclear — could go either way

Return ONLY a JSON array with one object per case:
  "id" (integer, matching the number below),
  "label" ("ethnic", "english", or "ambiguous"),
  "reason" (one short sentence)

Cases:
'

## Split into batches
sample_dt[, batch := ceiling(.I / BATCH_SIZE)]
n_batches <- max(sample_dt$batch)
cat("Sending", n_batches, "batches of up to", BATCH_SIZE, "names\n\n")

## Unset API key for subscription
old_key <- Sys.getenv("ANTHROPIC_API_KEY")
Sys.unsetenv("ANTHROPIC_API_KEY")

all_results <- list()
t0 <- Sys.time()

for (b in seq_len(n_batches)) {
    batch_rows <- sample_dt[batch == b]
    case_lines <- paste0(
        seq_len(nrow(batch_rows)), ". ",
        batch_rows$origin, ": ", batch_rows$lname
    )
    prompt_text <- paste0(prompt_header, paste(case_lines, collapse = "\n"))

    tmp <- tempfile(fileext = ".txt")
    writeLines(prompt_text, tmp)

    cmd <- sprintf(
        'claude -p --model claude-haiku-4-5-20251001 --output-format text < "%s"',
        tmp
    )

    cat(sprintf("Batch %d/%d (%d names)...", b, n_batches, nrow(batch_rows)))
    raw <- system(cmd, intern = TRUE)
    result_text <- paste(raw, collapse = "\n")
    unlink(tmp)

    ## Parse JSON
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

## Restore key
if (nchar(old_key) > 0) Sys.setenv(ANTHROPIC_API_KEY = old_key)

## ============================================================
## (3) Analyze results
## ============================================================

results <- rbindlist(all_results)
cat("Successfully classified:", nrow(results), "/", nrow(sample_dt), "names\n\n")

## Map pipeline labels to comparable terms
results[, pipeline_label := ifelse(change_type == "pre_changer", "english", "ethnic")]

## Agreement
results[, agree := pipeline_label == llm_label |
            (llm_label == "ambiguous")]  # ambiguous counts as partial

cat("=== CROSSTAB: Pipeline vs LLM ===\n\n")
print(table(Pipeline = results$pipeline_label, LLM = results$llm_label))

cat("\n=== By origin ===\n\n")
by_origin <- results[, .(
    N = .N,
    pipeline_english = sum(pipeline_label == "english"),
    llm_english = sum(llm_label == "english"),
    llm_ambiguous = sum(llm_label == "ambiguous"),
    llm_ethnic = sum(llm_label == "ethnic")
), by = origin][order(-N)]
print(by_origin)

## Interesting cases: pipeline says ethnic, LLM says english (missed pre-changers)
cat("\n=== Potential MISSED pre-changers (pipeline=ethnic, LLM=english) ===\n\n")
missed <- results[pipeline_label == "ethnic" & llm_label == "english"]
if (nrow(missed) > 0) {
    missed_show <- missed[, .(origin, lname, llm_reason)]
    print(missed_show[order(origin, lname)])
} else {
    cat("None found\n")
}

## Pipeline says pre-hidden, LLM says ethnic (false positives)
cat("\n=== Potential FALSE POSITIVES (pipeline=english, LLM=ethnic) ===\n\n")
fp <- results[pipeline_label == "english" & llm_label == "ethnic"]
if (nrow(fp) > 0) {
    fp_show <- fp[, .(origin, lname, llm_reason)]
    print(fp_show[order(origin, lname)])
} else {
    cat("None found\n")
}

## Save full results
fwrite(results, "data/llm_prechanger_results.csv")
cat("\nWrote data/llm_prechanger_results.csv\n")

## josh's post-analysis

res <- fread("data/llm_prechanger_results.csv")

options(width = 120)
label.vec = names(table(res$llm_label))
for (i in 1:length(label.vec))
{    cat(label.vec[i], "\n")
    print(res[llm_label == label.vec[i],
              .(origin, lname, llm_label, substr(llm_reason, 1, 50), pipeline_label)],
          topn = 10)
}

## ambiguous 
##       origin     lname llm_label                                                 V4 pipeline_label
##       <char>    <char>    <char>                                             <char>         <char>
##   1:   China      SOON ambiguous SOON is an English word but also a Chinese surname         ethnic
##   2:  Poland     ERNST ambiguous        Could be German Ernst or anglicized Ernest.        english
##   3:  Poland   CHARNEY ambiguous  Could be Yiddish/Jewish or an anglicized variant.        english
##   4: Hungary    GALLAY ambiguous         Could be Hungarian or could be anglicized.        english
##   5: Germany    CURANT ambiguous      Could be Currant (English) or French-derived.         ethnic
##   6:   China       GOR ambiguous   Very short name, origin unclear without context.        english
##   7:  Poland    WELLER ambiguous   Could be German/Yiddish or English occupational.        english
##   8: Hungary      BLAU ambiguous Blau (German for blue) could be ethnic or angliciz         ethnic
##   9: Hungary ALEXANDER ambiguous     Alexander is used widely in Greek and English.        english
##  10:  Greece     VENES ambiguous        Venes could be Greek or a variant of Venus.        english
##  ---                                                                                              
## 173: Hungary     MATAS ambiguous       Could be Hungarian or other origin; unclear.         ethnic
## 174:   Italy      CANE ambiguous Italian 'cane' (dog) or English Cane; could go eit        english
## 175:   Italy    MORPHY ambiguous Could be Irish Murphy variant or English Morphy; u        english
## 176: Hungary   WILHELM ambiguous WILHELM is German form of William; unclear if alre        english
## 177:  Russia    SHEELA ambiguous Could be English Sheela or Russian transliteration         ethnic
## 178:  Russia     BLANC ambiguous BLANC (white in French) is not clearly English nor         ethnic
## 179:   China       DOW ambiguous DOW could be English surname or Chinese transliter        english
## 180: Germany     RODEN ambiguous RODEN could be English place name or German surnam        english
## 181: Hungary      HARY ambiguous HARY could be English 'Harry' or Hungarian surname        english
## 182:  Greece    BERMEK ambiguous BERMEK doesn't follow Greek naming patterns, could        english
## english 
##           origin    lname llm_label                                                 V4 pipeline_label
##           <char>   <char>    <char>                                             <char>         <char>
##   1:     Germany    LOGAN   english    Logan is a recognized Scottish/English surname.        english
##   2: Netherlands  SIMPSON   english  Simpson is a standard English patronymic surname.        english
##   3:     Austria  ELLIOTT   english              Elliott is a clearly English surname.        english
##   4:      Russia     BALE   english     Bale is a common English word used as surname.        english
##   5:      Russia    MOORE   english               Moore is a standard English surname.        english
##   6:      Russia     BELL   english         Bell is a common English word and surname.        english
##   7:     Germany    GOULD   english Gould is a recognized English surname meaning gold        english
##   8:       Egypt  RUSSELL   english             Russell is a standard English surname.        english
##   9:      Poland     KING   english     King is a common English word used as surname.        english
##  10:     Hungary   PALMER   english Palmer is a standard English occupational surname.        english
##  ---                                                                                                 
## 442: Netherlands    SIMON   english           SIMON is standard English/biblical name.         ethnic
## 443:     Germany  FLEMING   english FLEMING is English surname with Flemish/place orig        english
## 444:        Iran ROBINSON   english   ROBINSON is standard English patronymic surname.        english
## 445:     Austria    GRANT   english                 GRANT is standard English surname.        english
## 446:     Hungary   ARNOLD   english ARNOLD is standard English surname, Germanic but f        english
## 447:     Austria    KELLY   english KELLY is standard English surname, Irish origin bu        english
## 448:      Greece   NORRIS   english                NORRIS is standard English surname.        english
## 449:      Greece  MASTERS   english               MASTERS is standard English surname.        english
## 450:     Austria   BUTLER   english            BUTLER is English occupational surname.        english
## 451:       Italy     ROSS   english                  ROSS is Scottish/English surname.        english
## ethnic 
##       origin        lname llm_label                                                 V4 pipeline_label
##       <char>       <char>    <char>                                             <char>         <char>
##   1:    Iran      ARAMIAN    ethnic Armenian -ian suffix clearly signals ethnic origin         ethnic
##   2:   Egypt       ALGAZI    ethnic Arabic Al- prefix clearly identifies the name's or         ethnic
##   3: Austria       LOFFEL    ethnic German Löffel (spoon) retains recognizable Germani         ethnic
##   4:   Italy     VENNITTI    ethnic Italian -tti suffix clearly signals ethnic origin.         ethnic
##   5: Hungary        BARSY    ethnic Barsy has Hungarian phonetic and morphological fea         ethnic
##   6:   Italy      CINALLI    ethnic Italian -alli suffix clearly signals ethnic origin         ethnic
##   7:  Greece   TSAHIRIDIS    ethnic Greek -idis patronymic suffix clearly signals orig         ethnic
##   8:  Greece MICHALOPOULO    ethnic Greek -opoulo patronymic suffix clearly signals or         ethnic
##   9:  Poland       NICPON    ethnic Polish phonetics and structure, not English-soundi         ethnic
##  10:  Russia        SAYAD    ethnic      Sayad appears to be Arabic or Persian origin.        english
##  ---                                                                                                 
## 508: Austria     KORNFEIN    ethnic KORNFEIN is German/Yiddish meaning 'grain-fine,' c         ethnic
## 509: Austria        DACHS    ethnic  DACHS is German meaning 'badger,' clearly ethnic.         ethnic
## 510:  Greece        ABOAV    ethnic ABOAV appears to be Greek or Arabic origin, clearl         ethnic
## 511: Austria    BORNSTEIN    ethnic BORNSTEIN is German meaning 'born stone,' clearly          ethnic
## 512:   Italy       ULISSE    ethnic       ULISSE is Italian (Ulysses), clearly ethnic.         ethnic
## 513:   Egypt      SABBOUH    ethnic                 SABBOUH is Arabic, clearly ethnic.         ethnic
## 514:   Japan       TAWATA    ethnic                                TAWATA is Japanese.         ethnic
## 515: Austria   ROSENKRANZ    ethnic ROSENKRANZ is German meaning 'rose wreath,' clearl         ethnic
## 516:   Italy     NICOTERA    ethnic               NICOTERA is Italian, clearly ethnic.         ethnic
## 517:  Russia      YASHPEH    ethnic        YASHPEH is Russian/Yiddish, clearly ethnic.         ethnic
