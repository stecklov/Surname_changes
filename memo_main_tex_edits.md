# Memo: what needs changing in `main.tex`

**To:** Josh
**Re:** Consequences for the main text of unifying the unobserved-change adjustment
**Date:** 2026-08-20
**Target:** `final/main_revised.tex`, the accepted manuscript. Line numbers below
refer to that file. An earlier version of this memo cited
`replication/paper/main.tex`, which was the April draft and now sits under
`archive/old_replication/paper/`; two of its numbers differ from the accepted
version, and the accepted ones are used throughout.

---

## Summary

The rewritten pipeline changes **one figure and six numbers**. No result reverses,
no interpretation fails, and the headline national rate is unchanged at 5.0%.

The single substantive change is Figure 2. The accepted map counted
`english_changer + pre_changer` with **no** multiplier; the new map counts
`1.5 x english_changer`, the same quantity Figure 1 plots. Those two definitions
happened to agree nationally (5.01% vs 5.04%) but not regionally, because
pre-changers were disproportionately Southern. The Deep South therefore falls
from 11.4% to 8.4%, and three sentences that quote ">10%" no longer hold.

One number in the current text was **already wrong** before any of this, and
should be fixed in the same pass.

---

## What does NOT need touching

Worth stating, since it is most of the paper:

- **Figure 1** — every origin within 0.2pp except Greece (+0.7pp, from the
  "Turkey Greece" birthplace fix). Ordering identical.
- **The DJN passage** — ethnic-change reproduces exactly at 5.2%; retain and
  English-change move by 0.1 and 0.2pp.
- **All four mechanism results** — every coefficient keeps its sign and its
  significance. Co-ethnic share strengthens (-0.013 to -0.020) because the
  neighbourhood measure is now ranked over neighbourhoods rather than over
  people; that makes the "value of belonging" result stronger, not weaker.
- **Figure 3** — same structure, Austria still largest, Japan still the only
  insignificant origin.
- **The geographic ordering** — Northeast lowest, Deep South highest, unchanged.
- **Mean of outcome (0.034) and R-squared (0.025)** — identical to three decimals.

---

## Edits required

### 1. Figure 2 caption, line 392

> ...largest (3--5\%) and highest in the South (10--11\%), where immigrants

`(3--5\%)` still holds. `(10--11\%)` becomes **`(6--8\%)`**.

### 2. Geography paragraph, lines 401--404

> City. Only 3.2\% of New England immigrants concealed the foreign
> origin of their names, and just 4.6\% of those in the Mid-Atlantic
> states of New York, New Jersey, and Pennsylvania. Such changes were
> most common in the Deep South, where the rate exceeded 10\%.

Three things here:

- `3.2\%` — **correct, leave it.** Reproduces exactly.
- `4.6\%` — **wrong twice over.** See "Pre-existing errors" below. Should be
  **`5.3\%`**.
- `exceeded 10\%` — the Deep South maximum is now **8.4%** (West South Central);
  East South Central is 7.0%. Needs rewording, not just a new number, since
  "exceeded" no longer applies to a round threshold.

### 3. Discussion, lines 507--509

> A result that is outside of our framework is
> the high rate of English-changers in the Deep South, where rates
> exceeded 10\%.  Extending

Same `>10\%` problem. **This is the one place where a judgement call is needed
rather than a number swap** — see below.

### 4. DJN paragraph, lines 459 and 461

> ($N = 2{,}307$). We find that even in this most-marked group 88.4\%
> retain their name, 5.2\% change to a different ethnically recognizable
> name, and only 6.3\% change to an English-sounding name...

- `N = 2{,}307` becomes **`N = 2{,}180`**.
- `88.4\%` becomes **`88.3\%`** (0.1pp).
- `5.2\%` — correct, leave it.
- `6.3\%` becomes **`6.5\%`** (0.2pp).

---

## The one judgement call

The Deep South passage is an argument, not just a statistic: the Southern rate is
"outside of our framework," high despite sparse immigrant populations, with the
racial divide *increasing* rather than lessening the motive to conceal.

**That argument survives.** The South is still the highest region and still the
one with the fewest immigrants. But its magnitude shrinks by about a quarter:

| | accepted | new |
|---|---|---|
| Deep South rate | 11.4% | 8.4% |
| ÷ New England | 3.5x | 2.6x |
| ÷ national rate | 2.3x | 1.7x |

"Exceeded 10%" against a 5% national rate was carrying rhetorical weight that
"8.4% against 5%" does not carry as forcefully. The claim is still true; it is
just less dramatic. Options, in my order of preference:

1. **State the ratio rather than the level** — "roughly half again the national
   rate" or "more than twice the New England rate." Robust to any future
   re-estimation, and it is the comparison the argument actually rests on.
2. Quote the new level plainly: "where the rate reached 8.4%."
3. Keep the level but drop "exceeded": "where rates approached 9%."

I would take (1) in both places, because it makes the sentence say what the
evidence supports and stops the prose depending on a single decimal.

---

## Pre-existing errors, unrelated to this rewrite

Both are in the accepted text and should be corrected regardless of what we do
with the multiplier.

**1. Line 402 attributes the wrong division's rate to the Mid-Atlantic.**
The accepted map prints **4.8%** for the Mid-Atlantic. The 4.6% quoted in the
text is the **East North Central** figure. The sentence names "New York, New
Jersey, and Pennsylvania" but reports the number for Ohio, Indiana, Illinois,
Michigan and Wisconsin. Off by one division.

**2. (Withdrawn.)** An earlier version of this memo reported the DJN sample size
as unreproducible. That was measured against the April draft, which says
*N* = 2,326 where the old pipeline gives 2,305. The accepted manuscript says
2,307, which reproduces to within two records. No error; disregard.

---

## Appendix: Figure 2, division by division

Percent of immigrants whose surname changed to an English-sounding name.
"Accepted" is the printed figure; "new" is `1.5 x english_changer`. The
decomposition shows the change is driven almost entirely by the change of
formula, not by the smaller sample.

| division | accepted | new | change | from formula | from sample |
|---|---|---|---|---|---|
| West South Central | 11.4 | **8.4** | -3.0 | -3.4 | +0.4 |
| East South Central | 10.7 | **7.0** | -3.8 | -4.3 | +0.5 |
| South Atlantic | 7.7 | 5.7 | -2.0 | -2.2 | +0.2 |
| West North Central | 6.5 | 5.7 | -0.9 | -1.0 | +0.1 |
| Mountain | 6.3 | 4.3 | -1.9 | -1.8 | -0.1 |
| Pacific | 5.8 | 5.5 | -0.3 | -0.4 | +0.1 |
| Mid-Atlantic | 4.8 | 5.3 | +0.5 | +0.2 | +0.3 |
| East North Central | 4.6 | 4.6 | 0.0 | -0.2 | +0.2 |
| New England | 3.2 | 3.2 | -0.1 | -0.1 | 0.0 |
| **national** | **5.0** | **5.0** | **0.0** | | |

One ranking change: Mountain falls from 5th to 8th. The ends are stable.

## Appendix: regression, accepted vs new

| term | accepted | new |
|---|---|---|
| Co-ethnic share (%-ile) | -0.013 (0.004) | **-0.020 (0.005)** |
| Austria | 0.059 (0.005) | 0.055 (0.005) |
| Greece | 0.036 (0.003) | 0.032 (0.002) |
| Iran | 0.032 (0.006) | 0.027 (0.005) |
| Poland | 0.036 (0.002) | 0.035 (0.002) |
| Russia | 0.035 (0.002) | 0.033 (0.002) |
| Germany | 0.031 (0.002) | 0.027 (0.002) |
| Egypt | 0.035 (0.005) | 0.033 (0.004) |
| Hungary | 0.043 (0.003) | 0.041 (0.003) |
| China | 0.011 (0.003) | 0.013 (0.003) |
| Japan | 0.003 (0.003) | 0.003 (0.003) |
| Zip benefit (%-ile) | 0.018 (0.003) | 0.018 (0.003) |
| Scrabble score | 0.002 (0.000) | 0.002 (0.000) |
| Age at SS-5 (decades) | 0.004 (0.001) | 0.004 (0.001) |
| Mean of outcome | 0.034 | 0.034 |
| R-squared | 0.025 | 0.025 |
| Observations | 171,813 | 172,213 |

Origin coefficients drift down 0.002--0.005 because pre-changers are now
observed zeros in the estimation sample rather than dropped from it. No sign
change, no significance change.

**Note on the sample.** The accepted version estimated the regression on 171,813
records but drew Figures 1 and 2 on 193,261 — two different populations, because
the figures kept records with non-US ZIP prefixes that the regression dropped.
Everything now runs on one sample of 172,939 (172,213 in the regression, after
726 records whose 1960s ZIP has no 2005 benefit match).

## Appendix: two SI items that follow from this

- **`Scrabble score` reporting.** The coefficient is 0.002 with an SE that rounds
  to 0.000 at three decimals, in both the accepted and the new table. Consider
  reporting it per 10 points, as age is already reported per decade, so the SE
  is legible.
- **Maternal maiden-name validation.** That SI subsection was cut before
  acceptance and was built on the `pre_changer` category, which no longer exists.
  Nothing to do, but do not reinstate it. The only surviving use of the mother's
  name is the maternal adjustment to the ROSS ratios.
