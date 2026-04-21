# Name Changes Project — TODO

## From Josh-Guy zoom call, 2026-04-13

- [ ] Add "century" to first sentence of abstract (abstract mentions
      "20th century" on lines 23/29 but the opening sentence on line
      38–40 doesn't anchor the time period)
- [x] Add Fryer discussion of identity theory / cost-benefit (now in
      manuscript, lines ~183 ff.)
- [ ] Get a reference on Black/white passing theory (Fryer & Levitt
      cited for passing probability, but a standalone ref on racial
      passing literature is still missing)
- [ ] Insert legal background emphasizing ease of name changes (draft
      written — see `name_change_law.md` auto-save in repo root; needs
      to be recovered from Emacs and condensed for the manuscript)
- [x] Try map (division map added in commit 57b546a, inserted as
      Figure~\ref{fig:usa_map}; state-level map also generated)

## Next steps (carried forward, updated 2026-04-14)

### Guy's edits (2026-04-14)
- [x] Incorporate Guy's April 14 .tex edits (7 changes reviewed, accepted/modified)
- [x] Fix map figure to use correct version (usa_map_of_english_changing.pdf)
- [x] Move significance statement to first page, remove duplicate at end
- [x] Make table span both columns (table*) so it appears inline
- [ ] Add framework cross-references to Results and Discussion
      (see `framework_crossref_report.md` for specific locations)
- [ ] Decide whether to keep or trim Prediction 4 (formal vs. informal
      change) — not currently testable with the data
- [ ] Respond to Guy's email comments: (1) theory placement, (2) European
      transition paragraph, (3) Japanese comment as footnote?, (4) how Jews
      are identified, (5) Guglielmo sentence strength

### Manuscript text
- [x] Create color-line tension in intro and resolve in conclusion.
      Resolved 2026-04-20: intro line 158-159 already has
      "Black/white color line... 'white on arrival'" setup; Discussion
      callback paragraph ("Returning to the color line...") removed
      during Guy em-dash pass — the remaining intro seed is enough.
- [ ] Update text (lines ~218–238) to reference new Table 1
      names/counts (Youssef, Wang, Tanaka) and remove "[extend examples]"
      placeholder. Josh said he will do this himself.
- [ ] Write text discussing Egypt, China, Japan results from Table 1
      and Figure 1 (replace "[insert Asian and Middle Eastern]" on ~358).
- [ ] China contrast case: high mismatch rate but almost all changes
      to other Chinese surnames — worth highlighting in text.
- [ ] Iran: discuss only at aggregate level (too few per surname for table).
- [ ] Remove remaining editorial notes/brackets from manuscript
      ("[make it easier to understand]" on ~126, etc.).
- [ ] Remove "LLM hallucination?" note (~101) and verify the
      ScienceDaily quote (Durham University, Oct 2009).
- [ ] Consider adding a few sentences in intro contrasting first vs.
      last names — their different functions (given vs. inherited),
      what each signifies (individual choice vs. family/lineage), and
      the fact that past research has focused on first names. Would
      motivate why studying last names specifically is informative.

### IPUMS extract
- [ ] New extract adding CLASSWKR (class of worker: wage/salary vs.
      self-employed). Test employer discrimination hypothesis: wage
      workers at large firms had more incentive to anglicize because
      name was screened by hiring managers. Jews etc. went into
      self-employment partly to avoid this.

### Analysis / supplements
- [ ] Pre-changer adjustment for main results: uniform multiplier of
      0.5 × English-changer rate. Total hiding = English changers × 1.5.
- [ ] Expand SI S2.1 Method 1 prose to acknowledge two additional
      unobserved-change pathways beyond age-at-immigration (see NOTE
      TO JOSH block in supplementary.tex near Method 1): (a) applicant
      harmonises his report of father's surname to match his own even
      when the father never emigrated / never changed it, to avoid
      form inconsistency; (b) bureaucratic/transcription consistency
      by clerks, schools, employers, or the SSA itself. Both add on
      top of the age-at-immigration channel and push the true
      multiplier above what Method 1 alone implies.
- [ ] Supplementary materials: maternal maiden name validation of
      pre-changers (scripts 10_mother_lname.R). Commit da954c5 added
      maternal name classification — check how much of this is done.
- [x] Held-out validation of n-gram classifier (2026-04-20):
      R/19_ngram_validation.R does 90/10 name-level split, rebuilds
      profiles on 90%, classifies held-out 10%. Writes three tables:
      tab_classification_methods (BSI vs n-gram split), tab_validation
      (per-origin alpha/beta, w_BSI-weighted hybrid error, Rogan-Gladen-
      corrected share both as % of changers and % of all pairs), and
      tab_misclass_examples (illustrative misclassified surnames). Now
      its own top-level SI section S4 (before DJN). Hybrid-weighted
      correction narrows share vs observed by only ~1 pp in %-of-all-
      pairs units (e.g., Austria 7.2% obs → 5.1% corr; Germany 3.8%
      obs → 2.8% corr); cross-origin ranking is preserved.
- [ ] LLM validation of n-gram classifier (scripts 8, 9): POC done
      (89% agreement). Now superseded by held-out validation for
      classifier accuracy; LLM scripts still useful for validating
      the change-type taxonomy rather than the classifier itself.
- [ ] Hebrew/Zionist name changes miscategorized as "English changers":
      DJN holders changing to Hebrew names (SHALOM, GOREN, etc.) are
      classified as ethnicity-hiding because no Hebrew training corpus
      exists. Consider adding Hebrew corpus or flagging in text.
- [ ] Consider adding mortality analysis (script 4) or ZIP3 analysis
      (script 5) results to the paper.

### Formatting / submission
- [ ] Get 2025 PNAS template from Overleaf (current cls is v1.45 from
      2019 — compiles but may differ from submission format).
- [ ] Rename "origin" → "ethnic" throughout supplementary text (and
      anywhere else reader-facing). "Origin" was shorthand for "ethnic
      origin" from code; in the paper "ethnic" is clearer. Do this at
      the end so it doesn't churn while we're still editing. Code
      variables and column names can stay as "origin".

## Completed

- [x] Build Table 1 with 8 illustrative surnames (2026-04-08)
- [x] Make main.tex compilable with PNAS template (2026-04-08)
- [x] Add Figure 1 stacked bar chart (2026-04-08)
- [x] Fill in celebrity birth names in intro (2026-04-08)
- [x] Add bibliography / wire up name_change.bib (commit 9bb4880)
- [x] Integrate Guy's edits up to Results section (commit 4394be6)
- [x] Unify category labels (commit 10a8310)
- [x] Add division map to manuscript (commit 57b546a)
- [x] Add maternal name classification (commit da954c5)
- [x] Shorten BSI equation to fit column width (commit 7813a5b)

## Session log: 2026-04-08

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
- Wrote `many_countries/example_names_table.R` for all 12 countries.
- Pinpointed why PAPADOPOULOS N differs across pipelines: year cutoff
  is the main driver (berkeley 1936–1960 vs. many_countries 1936–1970).

### Key findings from example_names_table.R
- **Iran**: Cell sizes too small for individual-name table (max N=4–5).
- **Egypt**: Small but usable (N=6–22). Translation examples:
  BOUTROS→PETERS, GUIRGUIS→GEORGE.
- **Japan**: Very high retention (TANAKA/SAITO/SATO all 100%).
- **China**: Best data among new countries (N up to 869). Changers go
  to other Chinese surnames. Near-zero ethnicity hiding.
