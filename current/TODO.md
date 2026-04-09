# Name Changes Project — TODO

## Session 2026-04-08 (continued): Table 1, manuscript compilation, Figure 1

### What we did
- Built Table 1 (`text/table1.tex`) with 8 illustrative surnames from
  the 1936–1970 many_countries pipeline: Papadopoulos (Greece),
  Caruso (Italy), Rosenberg (Poland), Kowalski (Poland), Schmidt
  (Germany), Youssef (Egypt), Wang (China), Tanaka (Japan).
- 3-column format: No change / Ethnicity-retaining change /
  De-ethnicizing change. Origin in its own column, vertical line
  separating father's surname from son's outcomes. Percentages sum
  to 100% per row.
- Made main.tex compilable with PNAS template (`pnas-new.cls` v1.45
  from GitHub). Downloaded cls + supporting files. Fixed a
  `sigstatement` float incompatibility in `pnasresearcharticle.sty`.
- Added Figure 1 (`figures/many_countries_bar.pdf`) — stacked bar
  chart of name change types by origin country.
- Filled in celebrity birth names in the intro paragraph (Monroe,
  Douglas, Cosell, Benatar, Brzezinski).
- Fixed ~40 typos throughout manuscript.
- Updated Stecklov affiliation to UBC.

### Completed from previous next-steps
- [x] Decide which names for Table 1 (chose 8 names, dropped Iran)
- [x] Decide on table format (3-column: no change / retaining / hiding)
- [x] Format as LaTeX table
- [x] Year cutoffs match: table uses many_countries 1936–1970 data

### Next steps
- [ ] Update manuscript text (lines ~218–238) to reference new Table 1
      names/counts (Youssef, Wang, Tanaka) and remove "[extend examples]"
      placeholder. User said they will do this themselves.
- [ ] Write text discussing Egypt, China, Japan results from Table 1
      and Figure 1 (replace "[insert Asian and Middle Eastern]" on ~271).
- [ ] China contrast case: high mismatch rate but almost all changes
      to other Chinese surnames — worth highlighting in text.
- [ ] Iran: discuss only at aggregate level (too few per surname for table).
- [ ] Add bibliography (name_change.bib exists but not yet wired up).
- [ ] Consider adding mortality analysis (script 4) or ZIP3 analysis
      (script 5) results to the paper.
- [ ] Hebrew/Zionist name changes miscategorized as "English changers":
      DJN holders changing to Hebrew names (SHALOM, GOREN, SHAVIT,
      TORIM, CARMELI, GIL) are classified as ethnicity-hiding because
      no Hebrew training corpus exists. These are really a distinct
      category. Consider adding Hebrew corpus or flagging in text.
- [ ] Remove editorial notes/brackets from manuscript ([cite], [make it
      easier to understand], etc.).
- [ ] Remove "LLM hallucination?" note and verify the ScienceDaily quote.
- [ ] Get 2025 PNAS template from Overleaf for final formatting (current
      cls is v1.45 from 2019 — works but may differ from submission format).
- [ ] Pre-changer adjustment for main results: use a uniform multiplier
      of 0.5 × English-changer rate to estimate pre-changers for all
      origins. Total hiding = English changers × 1.5. This is generous
      (errs on the high side) and avoids origin-specific tuning.
- [ ] Supplementary materials: maternal maiden name validation of
      pre-changers. Show the bounds table (scripts 10_mother_lname.R)
      demonstrating that 0.5 is reasonable for most origins, slightly
      low for Germany (cognate/translation effect inflates pre-hidden),
      slightly high for Hungary (linguistic distance means changes show
      up as mismatches not pre-hidden). Iran/Egypt pre-hidden mostly
      non-ethnic births. Main findings robust to any reasonable choice.
- [ ] LLM validation of n-gram classifier (scripts 8, 9): POC done on
      Table 1 names (89% agreement, 3-category scheme) and 1150
      pre-hidden/no-change names. Could expand to full dataset or
      incorporate as supplementary robustness check.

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
