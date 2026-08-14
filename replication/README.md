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
│   ├── 02_classify.R      Samples         -> surname classification + S4–S7
│   ├── 03_analysis.R      Figures 1–3, Tables S10–S11
│   └── 04_robustness.R    SI robustness and selection checks
├── data/
│   ├── raw/               Inputs. Nothing in the pipeline writes here.
│   └── derived/           Everything the pipeline builds.
├── output/
│   ├── figures/           Figures, plus the static SS-5 image
│   └── tables/            LaTeX tables the SI \inputs
├── paper/                 main.tex, supplementary.tex, bib, PNAS style files
└── sessionInfo.txt        Session the published results were produced in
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

Software: **R ≥ 4.1** (tested on 4.4) plus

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
| Table S3 — multiplier sensitivity | `04_robustness.R` | `output/tables/tab_robustness_multiplier.tex` |
| Table S3b — ENI-threshold sensitivity | `04_robustness.R` | `output/tables/tab_robustness_threshold.tex` |
| Table S4 — corpus overlap dropped | `02_classify.R` | `output/tables/tab_overlap.tex` |
| Table S5 — BSI vs n-gram split | `02_classify.R` | `output/tables/tab_classification_methods.tex` |
| Table S6 — held-out validation | `02_classify.R` | `output/tables/tab_validation.tex` |
| Table S7 — misclassified examples | `02_classify.R` | `output/tables/tab_misclass_examples.tex` |
| Table S8 — ROSS ratios | `04_robustness.R` | `output/tables/tab_ross.tex` |
| Table S9 — ROSS-bounded rates | `04_robustness.R` | `output/tables/tab_robustness_ross_bounds.tex` |
| Table S10 — main regression | `03_analysis.R` | `output/tables/tab_bunmd_regression.tex` |
| Table S11 — regression by origin | `03_analysis.R` | `output/tables/tab_bunmd_by_origin.tex` |
| S2.1 Method 1 — 33.6% arriving under 16 | `04_robustness.R` | console + `data/derived/age_at_immigration.csv` |
| DJN passage — X, Y, Z | `03_analysis.R` | console + `data/derived/djn_xyz_summary.csv` |

Three SI tables are typed by hand in `supplementary.tex` rather than
`\input`ed, and the pipeline only prints their numbers:

- `tab:bounds` (S12) — maternal-adjusted bounds, from `04_robustness.R`.
  **These no longer match the pipeline**; see below.
- `tab:djn_by_origin` (S13) — DJN outcomes by origin, from `03_analysis.R`.
- `tab:djn_list` — the 36 DJN surnames, static, no data behind it.

Two more, `tab:overlap` and `tab:bounds`, have generated counterparts under
`output/tables/` that the SI does not read. Switching the SI to `\input` them
would remove the drift risk.

## Rebuilding the PDFs

```sh
cd paper
pdflatex main.tex && bibtex main && pdflatex main.tex && pdflatex main.tex
pdflatex supplementary.tex && pdflatex supplementary.tex
```

Figures and tables are referenced as `../output/figures/...` and
`../output/tables/...`.

## Known inconsistencies

Three deliberate quirks are preserved so the published numbers reproduce
exactly. Each is a candidate fix, and each changes published results.

**1. Turkey Greece is in Figure 1 but not in the regressions.** The origin map
collapses the `Turkey Greece` birthplace string into Greece everywhere except
the regression sample, which was built from a map that omitted it.
`assign_origin(turkey_greece = FALSE)` in `01_build.R` reproduces that.
Unifying the map would add those applicants to Tables S10–S11 and Figure 3.

**2. Territory applicants sit in an empty census-division group.** 86
applicants in Puerto Rico, Guam, American Samoa and the US Virgin Islands
match no census division. The old pipeline wrote `bunmd_regression_ready.csv`
and read it back, which turned their missing division from `NA` into `""` —
a level `feols` keeps rather than drops. `03_analysis.R` now sets that empty
level explicitly. Dropping them instead moves the estimation sample from
169,819 to 169,734 and flips Russia's co-ethnic-share coefficient from
$p<0.10$ to $p<0.05$.

**3. `tab:bounds` (S12) is stale.** The hand-typed table reports an observed
English-changer rate of 6.9% for Austria, 3.7% for Germany and so on; the
current pipeline gives 7.2% and 3.8%. The gap is 0.1–0.4 pp for every origin
and predates this restructuring — the classification changed when the
profile-subsample seed was fixed, and the table was never retyped. The
narrative claim (both bounds fall at or below the uniform 1.5× adjustment) is
unaffected. Letting `04_robustness.R` write the table would close this.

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
