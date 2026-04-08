# Name Changes Project — TODO

## Session 2026-04-08: Illustrative examples table for many_countries

### What we did
- Found the original Table 1 (illustrative name change examples) at
  `berkeley/selected_names_table.txt` — Papadopoulus, Caruso, Rosenberg,
  Kowalski, Schmidt with retention rates and change categories.
- Wrote `many_countries/example_names_table.R` to generate analogous
  examples for all 12 countries in the many_countries analysis, including
  the new origins: Iran, Egypt, Japan, China.
- Ran it and reviewed results (full output in the R script's console output).
- Pinpointed why PAPADOPOULOS N differs across pipelines:
  **year cutoff** is the main driver (berkeley uses 1936–1960, many_countries
  uses 1936–1970, code/bunmd_for_name_change_2.csv uses 1936–1990).
  Secondary factor: many_countries maps "Turkey Greece" (bpl=43320) into Greece.

### Key findings from example_names_table.R
- **Iran**: Cell sizes too small for individual-name table (max N=4–5 per surname).
  Must discuss at aggregate level only.
- **Egypt**: Small but usable (N=6–22). IBRAHIM (59% retained), BOUTROS (71%),
  GUIRGUIS (43%) — changers mostly go to other Arabic/Coptic names.
  BOUTROS→PETERS and GUIRGUIS→GEORGE are translation examples.
  Egyptian Jewish names (MIZRAHI 92%, HARARI 71%) also present.
- **Japan**: Small cells (N=8–19) but very high retention. TANAKA 100%,
  SAITO 100%, SATO 100%. Virtually zero Anglicization. When changes
  occur, destinations are other Japanese names.
- **China**: Best data among new countries (N up to 869). WONG 90%,
  LEE 95%, CHAN 92%. Changers almost exclusively go to other Chinese
  surnames. Near-zero ethnicity hiding. WANG→PRINCE (1 case) and
  WANG→KOENIG (1 case — German for "king", possible translation of 王).
- European origins match the original Table 1 patterns.

### Next steps
- [ ] Decide which names to include in the paper's Table 1. Suggested
      candidates: CARUSO (Italy), SCHMIDT (Germany), KOWALSKI (Poland),
      PAPADOPOULOS (Greece), NAGY (Hungary), IBRAHIM (Egypt),
      TANAKA (Japan), WONG (China). Iran too thin for individual names.
- [ ] Decide on table format: keep the 3-column layout from the original
      (No Change / Neutral Change / De-ethnicizing Change) or use the
      4-category classification from many_countries (no_change /
      ethnicity_retaining / ethnicity_hiding / pre_hidden)?
- [ ] Format as LaTeX table for the paper draft.
- [ ] Consider whether to pool Iran surnames or drop Iran from the
      illustrative table and discuss it only in aggregate results.
- [ ] Reconcile year cutoffs if the illustrative table should match the
      main analysis sample exactly (many_countries uses 1936–1970).
- [ ] The China results are interesting — high mismatch rate (34%) but
      almost all changes are to other Chinese surnames. Worth highlighting
      in the text as a contrast case.
