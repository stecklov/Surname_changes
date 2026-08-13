# Final files — PNAS 2026-14209R

The August 2026 "Request Final Files" round, after acceptance on 30 July 2026.
Kept separate from `../resubmission/`, which stays frozen as the record of the
3 July resubmission.

## Layout

```
main_revised.tex        Main manuscript. Flat layout (figures alongside)
                        because PNAS's uploader accepts only .tex and figures.
si/text/                SI source; \input paths resolve to si/tables and
supplementary_revised.tex   si/figures, so Guy's file is used unmodified.
si/tables/, si/figures/ Copied from ../current/ at build time.
incoming_guy_2026-08-12/  Guy's attachments exactly as received.
```

Build either with `latexmk -pdf` from its own directory.

## Guy's four items (email of 12 Aug 2026)

| # | Item | Status |
|---|---|---|
| 1 | Main manuscript lacked a corresponding-author indication | **Done here.** He sent only a PDF, so the LaTeX was redone: `\author[b,$\dagger$]{Guy Stecklov}` plus a matching `\affil`. Note `pnas-new.cls` defines `\correspondingauthor` but never uses it, so that macro is a no-op — the `\affil` route is what reproduces his layout. Verified: our author block is character-identical to his PDF. |
| 2 | SI listed Goldstein as corresponding author | **Done.** Taken from his SI, which now names Stecklov in both footnotes. |
| 3 | Data citation for BUNMD/IPUMS | No file change — handled on the submission form. |
| 4 | Declare repository location in the SI | **Done.** His SI replaces the placeholder GitHub URL with `https://doi.org/10.5281/zenodo.21285258`. |

His SI `.tex` is our 2 July file plus exactly those two edits — 9 changed lines
in 3 hunks. Imported with CRLF line endings normalized to LF; otherwise
byte-identical.

## Open questions

**Purple revision markup still live in the SI.** PNAS's 6 Aug email asked for an
SI "that does not use any formatting that is for review purposes only, such as
highlighting or red text." Guy's SI still has `\newcommand{\rev}[1]{\textcolor
{purple}{#1}}` with 7 live `\rev{}` passages, and his PDF contains 14 purple
colour operators. The fix is one line — `\newcommand{\rev}[1]{#1}` — but confirm
with Guy first in case he already handled it in a copy he did not send. The main
manuscript has 15 `\rev{}` uses too, though PNAS named only the SI.

**Guy's SI PDF is stale — this is settled, not a matter of preference.** Compared
against `../resubmission/supplementary_revised.pdf`, the file actually submitted
on 3 July and accepted:

| | 3 July (accepted) | Guy's 12 Aug PDF | this build |
|---|---|---|---|
| Table S10 caption | Effects on probability of English surname changes | Name Americanization *(pre-2 July)* | Effects on probability … |
| Reference [3] Rogan–Gladen | present | **absent; number skipped** | present |
| Pages | 17 | 18 | 17 |

His `.tex` is fine — it is our 2 July file plus his two edits. The PDF is what
regressed, because he compiled against an older `tables/` directory and stale
build files. His build should not be submitted as-is.

**Latent bug: the reference numbering is not deterministic.** `\listoffigures`
and `\listoftables` sit at the front of the SI (lines 67–68), and the caption of
the Distinctive Jewish Names table contains `\cite{chiswick2009rise}`. That
citation is written into the `.lot`, so on any build where a `.lot` already
exists, `\listoftables` processes it at the *front* of the document and Chiswick
becomes `[1]`; on a clean build Breen is `[1]`. Reference numbers therefore
depend on whether stale build files are lying around, which is almost certainly
the root of the discrepancies above.

To build reproducibly, delete `.aux/.bbl/.lot/.lof` first, copy `main_revised.aux`
in so `\externaldocument{main_revised}` resolves, then run
pdflatex → bibtex → pdflatex → pdflatex. Doing that reproduces the 3 July
submitted PDF exactly. A durable fix is to give that caption a short optional
form, `\caption[The 36 Distinctive Jewish Names]{... \cite{...}}`, so the
citation never reaches the `.lot`.

**Page counts differ by one** in both documents (main 7 vs 8, SI 18 vs 17). The
text is identical at the word level — it is line-breaking from different TeX
package versions, not a content difference. The unmodified 3 July source also
gives 8 pages here, so this predates any edit made in this directory.

## Corresponding author and the APC

Item 2 makes Stecklov (UBC) corresponding author. The UC Publish-and-Read
agreement is keyed to the *corresponding author* being at a UC institution, so
the discounted rate may no longer apply. Decision on record: leave Guy as
corresponding author and pay the difference if PNAS asks.
