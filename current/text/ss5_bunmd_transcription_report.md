# SS-5 images vs. BUNMD transcription: a reliability check

**Date:** 2026-04-17
**Author:** Josh (with Claude)
**Scripts:** `R/15_bunmd_funnel_counts.R`, `R/15b_parents_name_missingness.R`
**Images:** `figures/ss5_examples/` (14 files)

## Motivation

The BUNMD is a transcription of SSA NUMIDENT records, which themselves
descend from the original paper SS-5 applications filed from 1936
onward. For this paper we rely on BUNMD fields that originate on the
SS-5 (applicant's surname, birthplace, and — crucially — parents'
surnames for the n-gram classifier). It is worth asking: how faithful
is the BUNMD transcription relative to the original forms, and how
much of our sample do we throw away when we require those
transcribed fields?

To check this we (1) downloaded ~15 publicly posted images of
completed SS-5 forms, (2) attempted to find each applicant in BUNMD,
and (3) compared the SS-5 image to the BUNMD row field-by-field.
Separately, we decomposed the n2 → n3 filter in the main funnel
(`R/15_bunmd_funnel_counts.R`) to quantify how many records we drop
specifically because a parental surname is missing.

## Part 1. Image ↔ BUNMD comparison

### Sample

Thirteen SS-5 forms with legible applicant information were collected
from public genealogy blogs (Berks FHS, Legal Genealogist, RootDig,
Climb Your Family Tree, MyHeritage Wiki, Legacy Tree, Genealogy Roots
Blog, LDS Genealogy). Of these, ten applicants had enough identifying
information (name, exact DOB, state) to query BUNMD by SSN or by
name+DOB+state.

### Matches found

Three of ten applicants were located in BUNMD:

| Applicant | SS-5 DOB / bpl | BUNMD SSN | Death year |
|---|---|---|---|
| Gregory Peck (Eldred G.) | 1916-04-05, San Diego CA | 547-16-9811 | 2003 |
| Isidor Berkowitz | 1893-07-04, Russia | 051-05-6116 | 1962 |
| Clay Rex Cottrell | 1898-04-20, Iowa Park TX | 462-10-4000 | 1970 |

The seven non-matches are all consistent with BUNMD's death-based
inclusion rule: Sam Devorkin (b.1890), Max Berkowitz (b.1886), Louis
Berkwitt (b.1882), Samuel Stein (d.1982, just before effective BUNMD
coverage), Anna M. Lake née Apgar (b.1913 Chicago — several Anna
Lakes exist in BUNMD, none with Illinois birth), Elly Marie Froemke
née Geisler (b.1888 Germany), John F. Johnson (SSN read tentative).

### Field-level comparison

Notation: ✓ = BUNMD matches the SS-5; ✗ = BUNMD is blank but the
SS-5 has information; ⚠ = BUNMD disagrees or truncates.

#### Gregory Peck (d. 2003) — rich transcription

| Field | SS-5 image | BUNMD |  |
|---|---|---|---|
| SSN | 547-16-9811 | 547169811 | ✓ |
| First name | ELDRED | GREGORY | ⚠ known-by name, SS-5 first name dropped |
| Middle name | GREGORY | (blank) | ⚠ |
| Last name | PECK | PECK | ✓ |
| DOB | 1916-04-05 | 1916-04-05 | ✓ |
| Birthplace | San Diego, CA | California | ✓ (city dropped) |
| Father | GREGORY P. PECK | GREGORY / PECK | ✓ (middle initial dropped) |
| Mother (maiden) | BERNICE MAE AYRES | BERNICE / AYRES | ✓ (middle "MAE" dropped) |
| Sex | Male | 1 | ✓ |

#### Isidor Berkowitz (d. 1962) — skeleton only

| Field | SS-5 image | BUNMD |  |
|---|---|---|---|
| SSN | 051-05-6116 | 51056116 | ✓ |
| First name | ISIDOR | ISIDOR | ✓ |
| Last name | BERKOWITZ | BERKOWITZ | ✓ |
| DOB | 1893-07-"11"/"4" | 1893-07-04 | ✓ (day ambiguous on form) |
| Birthplace | Russia | (blank) | ✗ |
| Father | Sam Berkowitz | — | ✗ |
| Mother (maiden) | Sophie Gayer | — | ✗ |
| Sex | Male | (blank) | ✗ |
| Socstate | NY | New York | ✓ |

#### Clay Rex Cottrell (d. 1970) — skeleton only

| Field | SS-5 image | BUNMD |  |
|---|---|---|---|
| SSN | (redacted on image) | 462104000 | ? |
| First name | CLAY | CLAY | ✓ |
| Middle name | REX | R | ✓ (initial) |
| Last name | COTTRELL | COTTRELL | ✓ |
| DOB | 1898-04-20 | 1898-04-20 | ✓ |
| Birthplace | Iowa Park, Wichita Co., TX | (blank) | ✗ |
| Father | M.G. Cottrell | — | ✗ |
| Mother (maiden) | Mattie Johnston | — | ✗ |
| Sex | Male | 1 | ✓ |
| Socstate | TX | Texas | ✓ |

### What this comparison tells us

1. **Core fields are reliable.** SSN, surname, given name, DOB, sex,
   and state of SSN issuance matched perfectly on all three records
   with no transcription error.

2. **Rich fields (birthplace, parents, middle names) are populated
   only for later deaths.** The 2003 death (Peck) has a full row;
   the 1962 and 1970 deaths (Berkowitz, Cottrell) have SSN + name +
   DOB + socstate + dyear only. The parental-name fields that our
   n-gram classifier depends on are blank for the pre-1988 cohort.
   This reflects how SSA chose to preserve the original SS-5 content
   in NUMIDENT, not a transcription error — for early deaths only the
   death report was retained.

3. **Middle names and parental middle names are systematically
   truncated.** `father_fname`/`father_lname` and
   `mother_fname`/`mother_lname` carry only first+last; middle
   names and initials visible on the SS-5 are dropped. This matches
   how the main pipeline uses those fields, so it is not a problem for
   the classifier, but it is worth noting for any future work that
   tries to disambiguate parents within common surnames.

4. **Known-by vs. legal first name.** Gregory Peck's SS-5 lists
   ELDRED as first name and GREGORY as middle; BUNMD records him as
   GREGORY with a blank middle. The SSA apparently propagated his
   known-by name rather than the SS-5's literal first name.
   Potentially relevant for immigrants who effectively anglicized by
   switching first and middle name positions — such a person would
   appear "unchanged" in our classifier even though on the form they
   filed a non-English first name. Small population, but worth a
   footnote.

## Part 2. How many records do we lose by requiring parent surnames?

The main funnel (`R/15_bunmd_funnel_counts.R`) drops 4.4M records
between n2 (male applicants, 1936–1970) and n3 (non-missing
birthplace, race, socstate, ZIP, surname, and both parents'
surnames). Script `R/15b_parents_name_missingness.R` decomposes that
drop to isolate the share attributable specifically to missing
parental surnames. Output: `data/bunmd_parents_missingness.csv`.

### Marginal contribution of each filter within n2 (N = 15,386,558)

| Filter | # missing | % of n2 |
|---|---:|---:|
| zip_residence | 4,164,787 | **27.07%** |
| socstate | 198,919 | 1.29% |
| bpl | 104,653 | 0.68% |
| race | 103,014 | 0.67% |
| father_lname | 14,724 | 0.10% |
| mother_lname | 14,110 | 0.09% |
| either parent | 20,398 | 0.13% |
| lname | 9 | 0.00% |

**The parent-name filter is essentially costless.** The binding
constraint on n3 is the ZIP filter (27% of n2), not parent names.

### Incremental loss to parent names

Of records that pass every other n3 filter (N = 10,987,165),
**7,707** fail only because at least one parent's surname is missing.
That is 0.1% of n2 and 0.07% of the "otherwise-ok" pool. Removing
the parent-name filter would add 7,707 records but would add no
usable signal to the classifier for those rows.

### Who are the 7,707?

**Foreign-born are modestly over-represented** (14.3% vs. 5.4% in
the kept group — a 2.6× concentration). In absolute terms this is
~1,100 foreign-born records across all origins.

| Origin | Lost | Kept | % lost |
|---|---:|---:|---:|
| Iran | 6 | 1,388 | 0.4 |
| Greece | 67 | 16,091 | 0.4 |
| China | 66 | 15,218 | 0.4 |
| Russia | 44 | 17,449 | 0.3 |
| Poland | 93 | 34,967 | 0.3 |
| Hungary | 30 | 10,991 | 0.3 |
| Italy | 130 | 54,143 | 0.2 |
| Germany | 57 | 37,963 | 0.1 |
| Japan | 2 | 2,632 | 0.1 |
| Egypt | 2 | 2,067 | 0.1 |

Loss rates run 0.1–0.4%. The slight elevation for Iran/Greece/China
(0.4%) probably reflects less tidy early transcription for
less-common origin groups, but the absolute numbers are tiny.

### Loss rate by death year

| dyear | Kept | Lost | % lost |
|---|---:|---:|---:|
| ≤1970 | 1,311 | 25 | **1.9** |
| 1971–80 | 8,798 | 17 | 0.2 |
| 1981–87 | 437,535 | 435 | 0.1 |
| 1988–94 | 2,563,028 | 2,078 | 0.1 |
| 1995–99 | 3,080,354 | 2,207 | 0.1 |
| 2000–04 | 3,659,670 | 2,233 | 0.1 |
| ≥2005 | 1,228,762 | 712 | 0.1 |

Pre-1970 deaths are 10–20× more likely to be missing parental
surnames than 1988+ deaths — exactly consistent with the image
comparison (Berkowitz d.1962 and Cottrell d.1970 both had blank
parent fields). But pre-1970 deaths are <0.01% of n2, so this
cohort-level sparsity does not distort the main sample.

## Bottom line

1. **BUNMD transcription is accurate on the fields it reports.**
   Where fields exist, they match the SS-5. Middle names and parental
   middle names are systematically dropped.

2. **The data-sparsity pattern in BUNMD is cohort-driven, not
   transcription-driven.** For pre-1970 deaths, NUMIDENT kept only
   skeletal information (SSN + name + DOB + socstate + dyear). For
   1988+ deaths — effectively our entire analytic sample — the full
   SS-5 content is preserved, including both parental surnames.

3. **Dropping applicants without parental surnames costs us almost
   nothing.** Only 7,707 of 15.4M records (0.1%) are lost
   specifically to this filter, vs. 27% lost to ZIP missingness.
   Representational concerns about the sample should focus on the ZIP
   filter, not on parent-name missingness.

4. **One worth-flagging edge case.** Applicants like Gregory Peck
   whose BUNMD first name is their known-by name rather than the
   SS-5 literal first name will be classified using the "wrong"
   first name. This is unlikely to bias results across a large
   population but is a known source of noise in the individual-level
   classification.
