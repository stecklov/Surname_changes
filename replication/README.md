# Replication package — *Name Changes*

Goldstein & Stecklov. Reproduces every figure and table in the main text and
Supplementary Information from raw inputs.

```sh
cd replication
Rscript main.R          # ~3 minutes
```

## Layout

```
replication/
├── main.R                 Runs the four stages in order
├── code/
│   ├── functions.R        Shared constants and helpers
│   ├── 01_build.R         Raw inputs      -> analysis samples + Table S1
│   ├── 02_classify.R      Samples         -> surname classification + S6–S8
│   ├── 03_analysis.R      Figures 1–3, Tables S10–S12
│   └── 04_robustness.R    SI robustness and selection checks
├── data/
│   ├── raw/               Inputs. Nothing in the pipeline writes here.
│   └── derived/           Everything the pipeline builds.
├── output/
│   ├── figures/           Figures, plus the static SS-5 image
│   └── tables/            LaTeX tables the SI \inputs
├── paper/                 main.tex, supplementary.tex, bib, PNAS style files
└── sessionInfo.txt        R and package versions these outputs were built with
```

`data/raw/` is treated as immutable: the whole package can be rebuilt from
scratch with

```sh
rm -rf data/derived output/tables output/figures/*.pdf && Rscript main.R
```

The four stages talk to each other only through files in `data/derived/`, so
any one of them can be re-run on its own once the earlier ones have run.

## Required inputs

| File | Source |
|---|---|
| `data/raw/bunmd_v2.csv` | Berkeley Unified Numident Mortality Database v2 (CenSoc). Request access at <https://censoc.berkeley.edu/> |
| `data/raw/oasdi_zip05_combined_new.csv` | **Shipped.** SSA OASDI beneficiaries by 5-digit ZIP, 2005 release. Rebuild with `Rscript code/build_oasdi.R` only if you must — see the warning below. |
| IPUMS International GB 1851 2% (`uk1851c`) | Fetched by `01_build.R` via the IPUMS API. Needs `IPUMS_API_KEY` and an approved IPUMS International project. Skipped if a `data/raw/ipumsi_*.xml` + `.dat.gz` pair carrying `NAMELAST` and `RELATE` is already present. |
| IPUMS USA 1930 5% (`us1930b`) | Fetched by `04_robustness.R` via the IPUMS API. Skipped if a `data/raw/usa_*.xml` + `.dat.gz` pair carrying `AGE`, `BPL`, `PERWT` and either `YRIMMIG` or `YRSUSA1` is present. |

Get a free IPUMS key at <https://account.ipums.org/api_keys> and put
`IPUMS_API_KEY=...` in `~/.Renviron`.

Software: **R ≥ 4.1** (tested on 4.3.3; exact package versions in `sessionInfo.txt`) plus

```
data.table  fixest  ggplot2  patchwork  textcat  usmap  sf  dplyr  ipumsr  rvest  xml2
```

`sf` and `usmap` need GDAL, GEOS and PROJ (`brew install gdal geos proj` on
macOS). Rebuilding the PDFs needs TeXLive 2022 or later; `paper/` carries the
PNAS class and `.bst`.

## Where each exhibit comes from

| Exhibit | Script | Output |
|---|---|---|
| Figure 1 — change type by origin | `03_analysis.R` | `output/figures/many_countries_bar.pdf` |
| Figure 2 — rate by census division | `03_analysis.R` | `output/figures/usa_map_of_english_changing.pdf` |
| Figure 3 — regression estimates | `03_analysis.R` | `output/figures/fig_bunmd_regression_v2.pdf` |
| Figure S1 — example SS-5 | static | `output/figures/example_ss5_devorkin.jpg` |
| Table 1 (main text) | static | `paper/table1.tex` |
| Table S1 — foreign-born by birthplace | `01_build.R` | `output/tables/tab_bunmd_counts.tex` |
| Table S2 — ZIP-missing selection check | `04_robustness.R` | `output/tables/tab_zip_missing_changers.tex` |
| Table S3 — ROSS ratios | `04_robustness.R` | `output/tables/tab_ross.tex` |
| Table S4 — maternal-adjusted bounds | `04_robustness.R` | `output/tables/tab_bounds.tex` |
| Table S5 — corpus overlap dropped | `02_classify.R` | `output/tables/tab_overlap.tex` |
| Table S6 — BSI vs n-gram split | `02_classify.R` | `output/tables/tab_classification_methods.tex` |
| Table S7 — held-out validation | `02_classify.R` | `output/tables/tab_validation.tex` |
| Table S8 — misclassified examples | `02_classify.R` | `output/tables/tab_misclass_examples.tex` |
| Table S9 — the 36 DJN surnames | static | in supplementary.tex |
| Table S10 — DJN outcomes by origin | `03_analysis.R` | `output/tables/tab_djn_by_origin.tex` |
| Table S11 — main regression | `03_analysis.R` | `output/tables/tab_bunmd_regression.tex` |
| Table S12 — regression by origin | `03_analysis.R` | `output/tables/tab_bunmd_by_origin.tex` |
| Table S13 — multiplier sensitivity | `04_robustness.R` | `output/tables/tab_robustness_multiplier.tex` |
| Table S14 — ENI-threshold sensitivity | `04_robustness.R` | `output/tables/tab_robustness_threshold.tex` |
| (not in the SI) ROSS-bounded rates | `04_robustness.R` | `output/tables/tab_robustness_ross_bounds.tex` |
| S2.1 Method 1 — share arriving under 16 | `04_robustness.R` | console + `data/derived/age_at_immigration.csv` |
| DJN passage — X, Y, Z | `03_analysis.R` | console + `data/derived/djn_xyz_summary.csv` |

## Rebuilding the PDFs

```sh
cd paper
pdflatex main.tex && bibtex main && pdflatex main.tex && pdflatex main.tex
pdflatex supplementary.tex && pdflatex supplementary.tex
```

Figures and tables are referenced as `../output/figures/...` and
`../output/tables/...`.

## The analysis sample

Two decisions define it, and both are applied in one place — `01_build.R` —
so every downstream sample covers the same universe.

**One origin map.** `assign_origin()` in `functions.R` is the only place
birthplace strings become origins, and it is used everywhere. An earlier
version of the pipeline built the regression sample from a variant that
omitted the `Turkey Greece` string, so 2,336 Greek applicants appeared in
Figure 1 but not in Tables S11–S12 or Figure 3.

**The 50 states and DC.** Census division is a regression covariate and the
unit of Figure 2, so applicants have to be placeable in one.
`in_census_division()` drops the 107 who applied from Puerto Rico, Guam,
American Samoa or the US Virgin Islands (104 of them would have survived
surname cleaning into the classified sample). Previously they survived into the
regression in an empty-string division group — an artefact of writing
`bunmd_regression_ready.csv` and reading it back, which turned their `NA`
division into `""`, a level `feols` keeps rather than drops. Table S1 gives
them their own row so its panels still add up.

## Open items

Every table the SI `\input`s is now generated by the pipeline. Two things are
still outstanding, neither of them a code change.

**The prose above Table S5 needs revisiting.** The table used to show five
European origins and the sentence introducing it says the dropped share
"tracks the prevalence of already-Americanized families back-reporting
English surnames in the BUNMD (largest for Germany and Austria)". The
generated table covers all eleven origins, where China (23.0%) and Iran
(13.5%) rank above Germany (12.7%), so that parenthetical no longer holds.

The three highest rows are also three different mechanisms, which is worth
knowing if the passage gets rewritten. China's share is one romanization
collision — LEE alone accounts for 532 of its 2,302 dropped tokens. Iran's
and Egypt's are small-denominator effects: 186 of 1,379 and 138 of 2,054,
against Germany's 1,270 of 10,000. And the most frequently excluded name is
an authentic surname of the origin in most rows (FISCHER for Germany, KISS
for Hungary, KLEIN for Austria, COHEN for Egypt and Russia), not an English
one. Note that this cleaning only shapes the n-gram profiles, which are the
fallback for rare surnames; every name of that frequency is decided by the
ENI, which is deliberately left uncleaned.

**`tab_robustness_ross_bounds.tex` is generated but never `\input`ed.** It
carries `\rev{}` and `{\color{purple}}` markup, which suggests it was written
for a revision response rather than the SI itself. Either add it to
`supplementary.tex` or stop generating it.

`tab:djn_list` (S9) is static: the 36 DJN surnames, no data behind it.

## Notes on two inputs

**The OASDI file must carry `NA`, not `Inf`.** `zip_ben` is a per-retiree
average, so the fifteen 2005-release ZIPs with no retired beneficiaries are a
division by zero. `is.na(Inf)` is `FALSE`, so an assembly that yields `Inf`
keeps those ZIPs and ranks them as the highest benefits in the country,
shifting every percentile with no visible sign of trouble. The shipped file
handles this correctly: **39,095 rows**, md5
`663e13c73d0d4783293a929e0878c4a9`. Its row count exceeds a ZIP-only file
because it keeps the release's national, state and place aggregate rows, which
match nothing and are harmless. `03_analysis.R` asserts every `zip_ben` is
`NA` or finite.

**The reference corpus is built, not shipped.** `01_build.R` derives
`data/derived/english_reference.csv` from the surnames of every household head
in the IPUMS GB 1851 2% sample. Surnames are tokenised on whitespace, so raw
values carrying honorifics or transcription marks (`ABBOT SR`, `ASHWORTH ?`)
contribute several entries: 81,774 heads yield 82,095 tokens. That is
deliberate, and reproduces the published corpus exactly; the junk tokens are
harmless because every consumer re-cleans the corpus on read. Only the English
side comes from outside — each origin's n-gram profile is built from the BUNMD
fathers' surnames of that origin, so only "English" needs an external
definition.

## Reproducibility

Two seeds govern everything random:

- `set.seed(20240617)` in `02_classify.R` — the 10,000-name cap on each
  origin's n-gram training set. This seed fixes the classification and every
  count derived from it. The origins are sampled in order of first appearance
  in `bunmd_foreign.csv`, so that order is load-bearing.
- `set.seed(123)` in `02_classify.R` — the 90/10 held-out validation split.
  `VAL_ORIGINS` there is also load-bearing for the same reason.

`04_robustness.R` seeds the maternal-name block explicitly. Its bounds are
identical to one decimal place across seeds, so the seed is for exact
repeatability rather than because the answer moves.
