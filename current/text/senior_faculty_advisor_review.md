# Senior Faculty Advisor Review

## Manuscript: "From Brzezinski to Brzezinski"
## Target journal: Social Science History (12,000 words incl. footnotes/refs)
## Draft reviewed: `archive/text/goldstein_stecklov_paa_draft_on_name_changes.tex`

---

## Overall assessment

The paper's narrative arc is sound: prior literature consists of anecdotes
and selected samples (court petitions, famous examples); you provide the
first population-level denominator; the finding is that name changes were
rare even among the most stigmatized groups. The discussion section is
genuinely strong — the default-inheritance logic, the revealed-preference
framing, and the co-ethnic concentration analysis are all good social
science. The draft needs tightening and sharpening, not restructuring.

---

## Section-by-section

### Title

"From Brzezinski to Brzezinski" is memorable. But the subtitle gives away
the answer. Consider posing the question instead: "...Did 20th Century
Immigrants Change Their Last Names to Become American?" Let the reader
wonder.

### Epigraphs

Mencken works perfectly. Glazer/Moynihan is generic (about the melting pot
broadly, not names). Either replace with something more specific — a line
from Fermaglich, or from an actual name-change petition — or drop to a
single epigraph.

### Introduction (lines 32–147)

**Brzezinski opening (32–46):** Strong. Keep.

**First population-level study claim (47–73):** The core contribution
statement is here and it's clear. But the paragraph runs long and has
some grammatical roughness ("the decision of immigrants change one's
name").

**"Several motivations" list (75–86):** This is where the energy drops.
The nominal-linkage motivation is real but technical — move it to a
footnote or to the data section. Lead directly from "first
population-level investigation" into the assimilation debate.

**Assimilation debate (88–106):** Good and clear. "Becoming white" vs.
"white on arrival." Keep.

**Re-emergence of ethnicity (108–116):** Underdeveloped and never
revisited. Either cut it or save one sentence for the conclusion. Three
motivations dilute the argument.

**Road map paragraph (118–127):** Fine but could be shorter.

**Scope/sample restrictions (129–147):** Too early and too defensive.
You're explaining what you *don't* do before the reader knows what you
*do*. Move to the opening of the data section, where it reads as natural
sample definition rather than apology.

### "The new immigrants" (lines 149–210)

The Lodge and Roosevelt quotes are effective. But SSH reviewers likely know
this background. Trim by roughly a third. The essential information is:
these groups were despised, they were non-English-speaking, some used
non-Roman alphabets. One page, not two.

### Data (lines 262–338)

Solid. The explanation of why SS-5 records are uniquely suited (father and
son on the same record, no linkage required) is the key point and it's
stated clearly. The disadvantages are honestly presented. The 1930 census
as complement makes sense. Absorb the scope/sample paragraph here.

### Methods (lines 341–458)

Too long. The n-gram methodology is over-explained for an SSH audience.
The Papadopoulos → Pappas → Pope example does most of the work on its
own. Trim the surrounding technical exposition. The example classification
table (guys_example_name_classification_table.pdf) is valuable — keep it
but convert to a proper LaTeX table.

### Results — Infrequency (lines 468–512)

This is the core finding and it lands. Two problems:

1. **Jews are invisible.** The countries Austria, Poland, Hungary, Russia
   are proxies, but the paper never says so here. Add a sentence: "The
   higher rates in these four origins are driven largely by Jewish
   immigrants." Ideally add a DJN (Distinctive Jewish Names) breakdown —
   the analysis already exists in the pipeline. This is the paper's most
   important subgroup and it needs to be named.

2. **The Italian surprise isn't sold.** "Interestingly, the rate of
   name-changes of Italian immigrants were even smaller than that of the
   Dutch" is buried as a throwaway line. This is the punchline: the most
   stigmatized group (alongside Jews) had the *lowest* rate. It should
   land harder. Contrast it explicitly with the Jewish rate and draw out
   the implication: discrimination pressure alone does not explain name
   changes.

### Results — Time trends and Generations (lines 515–589)

The stability finding matters (name changes weren't just an
early-arrival phenomenon) but the two subsections read as descriptive
filler. Tighten into a single subsection.

### Results — Regressions (lines 592–688)

The co-ethnic concentration finding is genuinely interesting and the
three competing interpretations in the discussion are well handled.
The SES and time-in-US findings are modest but worth reporting. The
regression table is currently a PDF of a Word document — needs to become
a proper LaTeX table.

### Discussion (lines 691–826)

The best part of the paper. Highlights:

- The first-name / last-name distinction (lines 698–708): names given
  vs. names inherited, different amounts of agency. Smart.
- The revealed-preference framing: keeping a name was the default,
  changing it required action, so the low rate tells us the perceived
  costs of changing outweighed the benefits.
- The "white on arrival" connection is made carefully and without
  overclaiming.
- The co-ethnic concentration discussion (three explanations laid out
  honestly) is good social science.

One addition needed: **Fermaglich.** She should appear here as the key
prior study. Her court-record sample is the best existing evidence. Your
contribution relative to hers is explicit: she documented who changed
(the numerator); you provide the denominator. Frame it that way.

### Conclusion (lines 828–856)

Slightly redundant with discussion. The final point about retaining
first letters and name meanings is a nice touch but could be integrated
into the discussion. Shorten.

---

## Priority changes (ordered)

1. **Make Jews visible in the results.** Add DJN breakdown. Name them
   explicitly rather than hiding behind country-of-origin labels.

2. **Sell the Italian puzzle.** Stigmatized yet lowest change rate.
   Contrast explicitly with Jewish rate. This is the finding that
   distinguishes your paper from a simple "name changes were rare"
   descriptive exercise.

3. **Position against Fermaglich in the intro.** She is the key prior
   work. She had the numerator (court petitions); you have the
   denominator (population). This framing makes the contribution
   unmistakable.

4. **Restructure the intro:** Cut the three-motivations list. Lead
   with the assimilation debate right after the contribution claim.
   Move nominal-linkage to a footnote. Move scope restrictions to
   data section.

5. **Trim background and methods by ~30%.** "New immigrants" section and
   n-gram explanation are both longer than they need to be.
fam
6. **Update tables.** Replace verbatim tables with current pipeline
   numbers in LaTeX format. Replace regression PDF with LaTeX table.

7. **Fill citations** from existing `name_change.bib`.

8. **Light prose polish.** Fix grammatical issues, tighten sentences,
   but preserve the voice.

---

## What NOT to change

- The Brzezinski opening
- The narrative arc (anecdotes → denominator → surprise)
- The discussion section's logic
- The 1930 census generational analysis
- The co-ethnic concentration finding and its interpretation
- The voice

---

## Missing: hidden name changes and the inflation adjustment

The PAA draft discusses the possibility that father and son report the
same (already changed) name, but doesn't quantify the correction. This
needs to be made explicit.

The SS-5 comparison of father's and son's names misses "hidden changes"
— cases where father and son changed together (e.g., child immigrants
who arrived with parents) or where the son retroactively reports the
father's name in its changed form. These hidden changes cause us to
*undercount* true name changes, because they appear as matches.

Using the 1930 census, roughly 30–40% of immigrants arrived before age
17, meaning they likely immigrated with their parents and would have
shared any family name change. The conservative correction is to inflate
the observed English-changer and ethnic-changer rates by ~1.5x.

This belongs in the methods or early results, and it actually reinforces
the main finding: even after this upward adjustment, the vast majority
of immigrants retained ethnic surnames. The adjusted Austrian rate goes
from ~6% to ~9% Americanizing; the Italian rate goes from 0.5% to
under 1%. The story doesn't change.

The PAA draft mentions the issue qualitatively (lines 314–321) but
doesn't give the adjustment. The current `main.tex` handles this with
the "pre-changer" classification. The SSH version needs to present the
adjustment clearly and show that results are robust to it.

---

## To-do list

- [ ] Copy PAA draft into `current/text/` as working file for SSH submission
- [ ] Rewrite intro: cut three-motivations list, lead with assimilation
      debate after contribution claim
- [ ] Move nominal-linkage motivation to footnote
- [ ] Move scope/sample-restriction paragraph from intro to data section
- [ ] Add Fermaglich to intro as key prior work (numerator vs. denominator
      framing)
- [ ] Cite external estimates of Jewish share of Eastern European
      immigration (Kuznets, Dillingham Commission, etc.) — no need to
      estimate internally
- [ ] Name Jews explicitly in results: "Immigrants from Russia, Poland,
      Austria, and Hungary — origins with large Jewish populations —
      had the highest Americanization rates"
- [ ] Sell the Italian contrast harder: stigmatized yet lowest change rate,
      implies discrimination alone doesn't explain name changes
- [ ] Trim "new immigrants" background section by ~30%
- [ ] Trim n-gram methods explanation; let Papadopoulos/Pappas/Pope example
      do the work
- [ ] Combine time-trend and generational subsections into one
- [ ] Update verbatim tables with current pipeline numbers, format as LaTeX
- [ ] Convert regression table from PDF/Word to LaTeX
- [ ] Fill [cite] placeholders from `name_change.bib`
- [ ] Add hidden-changes discussion to methods/results: explain the
      undercounting problem (child immigrants, retroactive father's name),
      the 30-40% arrived-before-17 estimate from 1930 census, and the
      1.5x inflation adjustment. Show adjusted rates still support
      main finding
- [ ] Add DJN share as control in time-trend model to check whether
      declining Americanization is compositional (footnote-level)
- [ ] Re-emergence of ethnicity point: either cut or save one sentence
      for conclusion
- [ ] Shorten conclusion (currently redundant with discussion)
- [ ] Prose polish: fix grammatical issues, preserve voice
- [ ] Format for SSH: double-spaced, Chicago citations, 250-word abstract,
      check word count against 12,000 limit
- [ ] Subtitle: consider posing the question rather than giving the answer

