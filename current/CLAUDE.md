# Project-local instructions (name_changes)

## LaTeX table style

All regression and summary tables must use **decimal alignment**,
implemented with `dcolumn`'s `D{.}{.}{-1}` column type. This matters
most for coefficient + SE pairs, and especially once significance
stars are added — uneven star suffixes visibly break plain `r`
right-alignment (see `tables/tab_bunmd_regression.tex` for the
reference layout; see the pre-fix version of `tab_bunmd_by_origin.tex`
for an example of the wrong approach).

Rules:
- Each numeric cell (coef or SE) sits in its own `D{.}{.}{-1}`
  column, pair-wrapped with `@{\hspace{0.4em}}`.
- Stars inside dcolumn cells are math-mode: write `0.012^{**}`, not
  `$0.012^{**}$` (dcolumn already opens math).
- SEs inline next to the coefficient (`se.below = FALSE` in fixest
  etable), never on a separate row.
- Percentile variables labelled `(\%-ile)`, not `(pctl)` or
  `(percentile)`.
- Reference categories shown as their own row with
  `\multicolumn{2}{c}{---}`, not only in a footnote.
- Three decimal places (`digits = "r3"`).
- Use `\begin{table}[H]` (float package) to pin placement and keep
  full-width notes from triggering "Float too large" truncation.

When building a new regression table, copy the post-processing block
at the end of `R/14b_bunmd_regressions.R` — it handles the
split-cell `gsub`, header multicolumn wrappers, and `[H]` patch.
