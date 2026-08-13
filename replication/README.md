# Replication package — *Name Changes*

Goldstein & Stecklov. Reproduces every figure and table in the main text
and Supplementary Information from raw inputs, using a single
entrypoint script (`run_all.R`).

## Directory layout

```
replication/
├── run_all.R              Single entrypoint — sources all R scripts in order
├── README.md              This file
├── MANIFEST               What ships here, and where it comes from
├── build_replication.sh   Assembles this directory from ../current
├── R/                     Analysis scripts (generated — see below)
├── data/                  Raw inputs + pipeline-generated derived files
├── figures/               Figures written by the pipeline + static SS-5 image
├── tables/                LaTeX tables written by the pipeline
└── text/                  Paper source (main.tex, supplementary.tex,
                            table1.tex, bibliography, PNAS style files)
```

### This directory is generated, not hand-maintained

`../current/R` is the single canonical pipeline: those scripts are what write
the figures and tables the paper `\input`s. `R/`, `tables/` and `figures/` here
are copied from it by `build_replication.sh`, selecting the subset named in
`MANIFEST`.

```sh
cd replication
./build_replication.sh            # refresh from ../current
./build_replication.sh --check    # report drift, exit 1 if any (for CI)
```

**Do not edit `replication/R` directly.** These used to be two independently
maintained copies, and 16 of 19 shared scripts drifted apart — including a
missing `set.seed()` that made this package non-deterministic, and a robustness
script 67 lines behind the one that generated the published table.

The only principled difference between the two copies was where the large
external inputs live. That is now handled by `R/config.R`, which resolves
BUNMD and OASDI paths from an environment variable, else `data/`, else the
developer location under `~/Data` — so one script works in both layouts.

## Required data inputs

Before running the pipeline, place the following files in `data/`:

| File | Source |
|---|---|
| `data/bunmd_v2.csv` | Berkeley Unified Numident Mortality Database v2 (CenSoc). Request access at <https://censoc.berkeley.edu/> |
| `data/oasdi_zip05_combined_new.csv` | SSA OASDI beneficiaries by ZIP (5-digit). Built from the SSA public release "OASDI Beneficiaries by State and ZIP Code, 2005" (<https://www.ssa.gov/policy/docs/statcomps/oasdi_zip/2005/>). Run `Rscript R/build_oasdi.R` once to fetch and assemble it; see the script header for details. **Vintage matters — see below.** |

### OASDI file: empty denominators must be NA, not Inf

`zip_ben` is a per-retiree average, so any ZIP with zero retired beneficiaries
is a division by zero. Fifteen ZIPs in the 2005 release are in that position
(94120, 90509, 21263, …). **They must come through as `NA`.**

This matters because the regression builds a pooled percentile rank:

```r
reg[!is.na(zip_ben), zip_ben_pctl := rank(zip_ben, ties.method = "average") / .N]
```

`is.na(Inf)` is `FALSE`. So if an assembly of the SSA file carries `Inf`
instead of `NA`, those fifteen ZIPs are silently retained and rank as the
*highest* benefit in the country, despite having no retirees at all. That adds
two men to the estimation sample (169,819 → 169,821) and shifts every other
percentile, with no visible sign that anything went wrong.

The file shipped here handles this correctly: **39,095 rows**,
`md5 663e13c73d0d4783293a929e0878c4a9`. Its row count is larger than a
ZIP-only file because it retains the SSA release's national, state and place
aggregate rows; those have no ZIP and no benefit, so they never match anything
and are harmless.

`R/14_prepare_bunmd_regression.R` now refuses to run if any `zip_ben` is
non-finite, so a bad rebuild fails loudly instead of quietly moving the sample.
If you regenerate the file with `R/build_oasdi.R` and hit that error, the
rebuild is at fault, not the guard.
| *(IPUMS 1930 5% extract)* | Fetched automatically by `R/10b_age_at_immigration.R` via the IPUMS API. Requires a free IPUMS account and `IPUMS_API_KEY` in the environment (generate at <https://account.ipums.org/api_keys>, then add `IPUMS_API_KEY=...` to `~/.Renviron`). If you already have a compatible extract (any `data/usa_*.xml` + `.dat.gz` with variables `AGE`, `BPL`, `YRSUSA1`, `PERWT`), drop it under `data/` and the API call is skipped. |
| *(IPUMS International GB 1851 2% extract)* | Fetched automatically by `R/00_build_corpus.R` via the IPUMS API, sample `uk1851c`, variables `NAMELAST` and `RELATE`. Needs the same `IPUMS_API_KEY`, plus an approved IPUMS International project (<https://international.ipums.org/international/>). If you already have a compatible extract (any `data/ipumsi_*.xml` + `.dat.gz` carrying `NAMELAST` and `RELATE`), drop it under `data/` and the API call is skipped. |

### The reference corpus

`data/all_texts.csv` is **built, not shipped**. `R/00_build_corpus.R` derives it
from the IPUMS Great Britain 1851 2% sample (Schürer & Woollard): the surname of
every household head (`RELATE == 1`), tokenised on whitespace.

The tokenisation is deliberate. Raw `NAMELAST` values carry honorifics and
transcription marks — `ABBOT SR`, `ASHWORTH ?` — and splitting on spaces turns
each into several corpus entries. This reproduces the corpus used for the
published results exactly: 81,774 household heads → 82,095 tokens, verified as
an identical sorted multiset. The resulting junk tokens are harmless, since
every consumer cleans the corpus on read (stripping `?` and dropping tokens
under three characters).

Earlier versions of this package shipped `all_texts.csv` as a static file
carrying 14 additional origin-specific corpora (Italy, Germany, Poland, …).
Nothing read them — every consumer subsets to `origin == "england_1851"`, and
the origin-side n-gram profiles are built from BUNMD father surnames in
`02_process_many_names.R`. They are no longer generated.

A second static input, `data/clean_language_profiles_to_source.Rdata`, has been
removed: it was loaded into an unused variable and never referenced.

## Software requirements

- **R ≥ 4.1** (tested on 4.4)
- R packages (install via `install.packages(...)`):

  ```
  data.table   fixest   ggplot2   patchwork   textcat   usmap   sf   dplyr   ipumsr   rvest   xml2
  ```

  `sf` and `usmap` have system-level dependencies (GDAL, GEOS, PROJ) — on
  macOS, `brew install gdal geos proj` before `install.packages("sf")`.

- **LaTeX** (TeXLive 2022 or later) if you want to rebuild the paper PDFs.
  The `.tex` sources use `float`, `booktabs`, `dcolumn`, `siunitx`, `natbib`,
  and PNAS's custom bibliography style (included: `text/pnas-new.bst`).

## How to run

```
cd replication
Rscript run_all.R
```

The entrypoint checks that required inputs are present, then runs every
pipeline stage in dependency order. End-to-end wall time is dominated by
Stage A (n-gram classification of all foreign-born BUNMD fathers/sons) and
Stage D (BUNMD regression on ~195k rows) — budget ~30–60 minutes on a
modern laptop.

To re-run only a subset, comment out the corresponding `run(...)` lines in
`run_all.R`.

## Pipeline

| Stage | Script(s) | Output |
|---|---|---|
| 0. Reference corpus | `00_build_corpus.R` | `data/all_texts.csv` |
| A. Classification | `01_data_prep.R`, `02_process_many_names.R` | `data/many_countries_classified.csv` (+ profile db) |
| B. Main figures | `03_figure.R`, `usa_map_of_english_changing.R` | `figures/many_countries_bar.pdf`, `figures/usa_map_of_english_changing.pdf` |
| C. SI tables from classified | `10c_ross_ratio.R`, `10_mother_lname.R`, `10b_age_at_immigration.R`, `07b_djn_aggregate_changes_for_paper.R`, `17_robustness.R` | `tables/tab_ross.tex`, `tables/tab_robustness_{multiplier,threshold}.tex`, `data/age_at_immigration.csv` + console numbers for hand-coded tables and the S2.1 Method 1 inline stat |
| D. BUNMD regression | `14_prepare_bunmd_regression.R`, `14b_bunmd_regressions.R`, `14c_bunmd_by_origin.R`, `14d_bunmd_regression_figure.R` | `tables/tab_bunmd_regression.tex`, `figures/fig_bunmd_regression_v2.pdf` |
| E. BUNMD funnel | `15_bunmd_funnel_counts.R`, `15c_zip_missing_changers.R` | `tables/tab_bunmd_counts.tex`, `tables/tab_zip_missing_changers.tex` |

## Rebuilding the paper PDFs

After the pipeline finishes, all paper-consumed figures and tables live
under `figures/` and `tables/`. From `replication/text/`:

```
pdflatex main.tex && bibtex main && pdflatex main.tex && pdflatex main.tex
pdflatex supplementary.tex && pdflatex supplementary.tex
```

The `.tex` sources reference figures/tables via relative paths
(`../figures/...`, `../tables/...`).

## Hand-coded tables (numbers confirmed by pipeline console output)

Several SI tables are typeset with hand-entered numbers rather than
auto-generated. Two of these ship as prebuilt `.tex` files under
`tables/` (so the PDF compile finds them); the other three are inlined
directly in `supplementary.tex`. In every case the pipeline prints the
corresponding values to the console so a reader can verify each cell.

Prebuilt hand-coded `.tex` files shipped with the package:
- `tables/tab_bunmd_by_origin.tex` — BUNMD regression estimated
  separately within each origin. Verify against console /
  `data/bunmd_by_origin_summary.csv` from `14c_bunmd_by_origin.R`.
- `tables/tab_zip_missing_changers.tex` — English-changer rates among
  ZIP-missing records. Verify against console "Wide comparison" block
  from `15c_zip_missing_changers.R` (which also writes
  `data/zip_missing_changers.csv`).

Inlined in `supplementary.tex`:
- `tab:bounds` — Method 3 maternal-adjusted bounds. Source: console
  output of `10_mother_lname.R`.
- `tab:overlap` — share of non-English surname profile dropped by
  England-1851 overlap cleaning. Source: console output of
  `02_process_many_names.R` ("Dropping England-1851 overlap from origin
  profiles" block).
- `tab:djn_by_origin` — DJN-father outcome breakdown by country of
  birth. Source: console output of `07b_djn_aggregate_changes_for_paper.R`.

One SI table (`tab:djn_list`) is static (list of 36 DJN names, no data).
