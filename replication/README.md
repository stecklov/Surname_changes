# Replication package

**From Brzezinski to Brzezinski: Surname Americanization among immigrants to the
United States, 1936–1970**
Joshua R. Goldstein and Guy Stecklov

This package reproduces every figure, table and quoted number in the paper and
its supplementary information from the raw sources.

---

## 1. Quick start

```
cd replication
Rscript main.R
```

`main.R` runs the eight scripts in order, writing one log per script to `logs/`.
Total runtime is about **six minutes** on a 2023 MacBook Pro, of which roughly
five is reading the 7 GB BUNMD file twice (once in `01`, once in `04`).

Before the first run, `data/raw/bunmd_v2.csv` must be in place; see §3. Running
`Rscript code/00_obtain_data.R` on its own checks that all four inputs are
present and readable, and downloads the three public ones if not.

To produce only the main-paper exhibits, set `SKIP_SI <- TRUE` at the top of
`main.R`.

---

## 2. Contents

```
replication/
├── main.R                  run everything, in order
├── README.md               this file
├── LICENSE                 MIT, for the code
├── CITATION.cff            how to cite the package
├── code/
│   ├── functions.R         definitions used by more than one script
│   ├── 00_obtain_data.R    acquire the four raw inputs; preflight check
│   ├── 01_prepare_data.R   build the analysis sample and its covariates
│   ├── 02_classify_names.R classify surnames; assign change types
│   ├── 03_main_analysis.R  Figures 1–3, regression table, numbers.tex
│   ├── 04_si_sample_selection.R      SI: who is excluded, and does it matter
│   ├── 05_si_classifier_validation.R SI: classifier accuracy and correction
│   ├── 06_si_unobserved_change.R     SI: changes that leave no mismatch
│   └── 07_si_regression_detail.R     SI: the model within each origin
├── data/
│   ├── raw/                inputs (not tracked; see §3)
│   └── derived/            written by 01 and 02 (not tracked)
├── output/
│   ├── figures/            written by 03
│   └── tables/             written by 03–07
└── logs/                   written by main.R
```

Scripts are independent given their inputs: each reads what it needs from disk,
so any one can be re-run alone. `main.R` runs each in its own R process, so no
script can depend on objects another left behind.

---

## 3. Data availability

Two of the four inputs are included in this deposit; two must be downloaded.
The split follows each provider's redistribution terms, not file size.

| Input | Source | In this deposit | Why |
|---|---|---|---|
| `bunmd_v2.csv` | [CenSoc, Harvard Dataverse](https://doi.org/10.7910/DVN/TTWNK8) | **No** | Free and unrestricted, but the terms ask users to download from source |
| `ipumsi_*.xml` + `.dat.gz` | IPUMS International, sample `uk1851c` | **No** | IPUMS International prohibits redistribution to third parties |
| `usa_*.xml` + `.dat.gz` | IPUMS USA, sample `us1930b` | Yes | IPUMS USA permits publishing a subset of *sample* data for a publication |
| `oasdi_zip05_combined_new.csv` | SSA, OASDI Beneficiaries by ZIP, 2005 | Yes | US government work, public domain |

So a replicator needs to obtain two files, both free: BUNMD and the GB 1851
extract. `Rscript code/00_obtain_data.R` reports which are missing and fetches
the IPUMS one automatically given an API key.

**BUNMD v2** is the Berkeley Unified Numident Mortality Database: 49,337,827
Social Security records, 7 GB uncompressed. It is **public and free**, with no
application or registration — download `bunmd_v2.zip` from the CenSoc dataset on
Harvard Dataverse, <https://doi.org/10.7910/DVN/TTWNK8>. It is not shipped here
only because the terms of use ask that users download it from source rather than
receive a redistributed copy.

Unzip it and place the CSV, or a symlink to it, at `data/raw/bunmd_v2.csv`. The
package reads 16 of its columns; `00_obtain_data.R` verifies they are present.

The terms of use also ask that the data be cited:

> Joshua R. Goldstein, Monica Alexander, Casey Breen, Andrea Miranda González,
> Felipe Menares, Maria Osborne, Mallika Snyder, and Ugur Yildirim. CenSoc
> Mortality File: Version 2.1. Berkeley: University of California, 2022.

**The GB 1851 extract** is IPUMS International sample `uk1851c`, the 2% national
sample (Schuerer & Woollard), variables `NAMELAST` and `RELATE`. Household-head
surnames are the only external definition of "English" in the analysis.

It is **not** included here: IPUMS International's terms state that
"redistribution of the data to third parties is prohibited," with no exception
for replication. Obtaining it requires a free IPUMS account and an approved
IPUMS International project. `00_obtain_data.R` will request the extract
automatically given an API key in the `IPUMS_API_KEY` environment variable
(<https://account.ipums.org/api_keys>); otherwise download it by hand into
`data/raw/`. An extract under any extract number is recognised and reused, since
`00` matches on variables rather than filenames.

**The 1930 census extract** is IPUMS USA sample `us1930b` (5%), variables `AGE`,
`BPL`, `YRIMMIG`, `PERWT`. Used only by `06`. It **is** included: IPUMS USA's
terms permit publishing a subset of sample data to meet journal requirements for
a particular publication. Note this applies to sample data only — IPUMS USA full
count data may not be redistributed, and none is used here.

**OASDI benefits by ZIP** are rebuilt from the Wayback Machine's copy of the 2005
SSA release, one HTML table per state. `www.ssa.gov` returns HTTP 403 to scripted
requests, which is why the archive is used. The download takes about three
minutes and is cached, so a partial failure resumes.

---

## 4. Computational requirements

R 4.3.3. Packages, at the versions used:

| Package | Version | | Package | Version |
|---|---|---|---|---|
| data.table | 1.17.8 | | sf | 1.0.15 |
| fixest | 0.12.0 | | dplyr | 1.1.4 |
| ggplot2 | 3.5.2 | | textcat | 1.0.8 |
| patchwork | 1.3.1 | | ipumsr | 0.9.0 |
| usmap | 0.7.1 | | rvest | 1.0.4 |
| usmapdata | 0.3.0 | | | |

Peak memory is about 12 GB, during the BUNMD read in `01` and `04`. `logs/session_info.log`
records the environment of the last run.

Figures use `cairo_pdf`, which requires an R built with cairo support.

---

## 5. Exhibits, and the script that makes each

### Main paper

| Exhibit | File | Script |
|---|---|---|
| Figure 1, change type by origin | `output/figures/fig1_change_type_by_origin.pdf` | `03` |
| Figure 2, rate by census division | `output/figures/fig2_map_by_division.pdf` | `03` |
| Figure 3, regression estimates | `output/figures/fig3_regression.pdf` | `03` |
| Regression table | `output/tables/tab_regression.tex` | `03` |
| Numbers quoted in the text | `output/tables/numbers.tex` | `03` |

Table 1 (illustrative name changes) has no data behind it and is written by hand.

`numbers.tex` is a set of `\newcommand` macros — sample size, division rates,
the DJN shares, the Scrabble interquartile effect — so the prose cites the
pipeline rather than a typed figure.

### Supplementary information

| Exhibit | File | Script |
|---|---|---|
| Applicants by country of birth | `tab_si_origins.tex` | `04` |
| ZIP-missing comparison | `tab_si_zip_missing.tex` | `04` |
| Rate by birth cohort | `tab_si_birth_cohort.tex` | `04` |
| BSI vs *n*-gram share | `tab_si_bsi_share.tex` | `05` |
| Held-out error and corrected rate | `tab_si_validation.tex` | `05` |
| Corpus overlap | `tab_si_corpus_overlap.tex` | `05` |
| ROSS ratios | `tab_si_ross.tex` | `06` |
| ROSS bounds | `tab_si_ross_bounds.tex` | `06` |
| Sensitivity to the BSI cutoff | `tab_si_bsi_cutoff.tex` | `06` |
| The model within each origin | `tab_si_by_origin.tex` | `07` |

Each SI script answers one objection to the main result: `04` the sample, `05`
the measurement, `06` unobserved change, `07` the specification. None feeds the
main paper.

---

## 6. Method, in brief

**Sample.** Men filing a first SS-5 between 1936 and 1970, born in one of eleven
countries, resident at a US ZIP, applying from one of the 50 states or DC, with
their own, their father's and their mother's surname recorded. N = 172,939.
`data/derived/funnel.csv` records the count at every restriction.

**Outcome.** A surname change is a mismatch between the applicant's surname and
his father's, after both are cleaned identically. Each applicant gets one of
three change types:

| `change_type` | Definition |
|---|---|
| `no_change` | father and son share a surname |
| `ethnic_changer` | surname changed; the new one reads as ethnic |
| `english_changer` | surname changed; the new one reads as English |

**Classifying a surname.** Two instruments, in order of authority. The British
Surname Index (BSI) is a frequency ratio, `p_english / (p_english + p_origin)`,
computed by pooling the England 1851 corpus with that origin's fathers' surnames;
it is defined where a surname has at least five pooled bearers, with a cutoff of
0.5. Where BSI is undefined, a character *n*-gram model trained on the same two
corpora decides. Where neither resolves, the surname is called ethnic, which
makes the reported rate a lower bound.

Only mismatched cases are classified: where father and son share a surname, the
change type is `no_change` whatever the name looks like.

**Unobserved change.** A family that Americanized before the father's name was
first recorded leaves no mismatch and cannot be identified per applicant. It is
corrected in aggregate by a single multiplier of 1.5, applied to Figures 1 and 2
alike and never to the regression, whose outcome is the observed indicator. The
multiplier has two independent derivations in `06`: the ROSS ratios, and the
share of immigrants arriving before age 16 in the 1930 census.

**Determinism.** The package contains one random draw, the 90/10 hold-out split
in `05`, which is seeded per origin. Nothing else samples, so `01`–`04`, `06` and
`07` reproduce byte-identically without a seed.

---

## 7. Notes for a replicator

**`01` and `04` both read the raw BUNMD.** `04` has to: it accounts for
applicants `01` excluded, who appear in no derived file. This is most of the
runtime.

**Two samples are built in `01`.** The denominator sample (~10.7M, natives
included) exists only to count origins within each 3-digit ZIP. The analysis
sample is the subset from the eleven origins. Only the second is written.

**Percentile ranks.** `own_share_percentile` is computed in `01`, because it
ranks neighbourhoods and does not move when applicant rows are dropped. The
ZIP-benefit rank is computed in `03`, on the rows the model actually uses.

**`zip_ben` and `Inf`.** `zip_ben` is `retired_benefits / retired_number`, so a
ZIP with no retired beneficiaries gives `NaN` or `Inf`. `00` forces both to `NA`
when building the file and `01` asserts it, because `is.na(Inf)` is `FALSE`: an
`Inf` would clear every missing-value check and then rank as the highest benefit
in the country.

**One IPUMS extract per collection.** `02` and `06` take
`Sys.glob("data/raw/ipumsi_*.xml")[1]`, so two extracts of the same collection in
`data/raw/` means whichever sorts first is used. `00`'s preflight reports this.

**Expected console counts** are given as trailing comments in `01`, so a
replicator can confirm each filter before the run finishes.

---

## 8. License and citation

Code in this package is released under the MIT License; see `LICENSE`. The data
are governed by the terms of their respective providers; see §3, which includes
the citation CenSoc asks for.

`CITATION.cff` gives the citation for the package itself.
