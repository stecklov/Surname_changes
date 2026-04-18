## Generate extended example surname table (all origins) for paper.
## Reads cleaned SS-5 data (data/many_countries_classified.csv) and
## writes text/table2_extended.tex in the same format as
## text/table1_no_columns.tex.
##
## One row per origin country.  Father surname picked manually from
## frequent, recognizably ethnic candidates.

library(data.table)

dt <- fread("data/many_countries_classified.csv")

## -----------------------------------------------------------------
## Manually chosen father surname per origin.  display_name controls
## what gets printed in the table (handles capitalization that simple
## title-casing would mangle, e.g. DEVRIES -> DeVries).
## -----------------------------------------------------------------
examples <- data.table(
    origin       = c("Greece",       "Italy",   "Poland",    "Poland",
                     "Germany",      "Austria", "Hungary",   "Russia",
                     "Egypt",        "China",   "Japan",     "Iran"),
    father_lname = c("PAPADOPOULOS", "CARUSO",  "KOWALSKI",  "ROSENBERG",
                     "SCHMIDT",      "SCHWARZ", "SZABO",     "COHEN",
                     "YOUSSEF",      "WANG",    "TANAKA",    "EBRAHIMI"),
    display_name = c("Papadopoulos", "Caruso",  "Kowalski",  "Rosenberg",
                     "Schmidt",      "Schwarz", "Szabo",     "Cohen",
                     "Youssef",      "Wang",    "Tanaka",    "Ebrahimi")
)

## Display name for *son* surnames -- simple title case, suitable for
## most names that arise after filtering.
title_case <- function(s) {
    paste0(substr(s, 1, 1),
           tolower(substr(s, 2, nchar(s))))
}

## -----------------------------------------------------------------
## Build LaTeX-ready row data for one origin/father pair.
## -----------------------------------------------------------------
build_row <- function(org, fn, disp) {
    sub <- dt[origin == org & father_lname == fn]
    if (nrow(sub) == 0) return(NULL)

    n_keep <- sum(sub$lname == fn)
    n_eth  <- sum(sub$change_type == "ethnicity_retaining")
    n_eng  <- sum(sub$change_type == "ethnicity_hiding")
    denom  <- n_keep + n_eth + n_eng
    if (denom == 0) return(NULL)

    pct_keep <- round(100 * n_keep / denom)
    pct_eth  <- round(100 * n_eth  / denom)
    pct_eng  <- round(100 * n_eng  / denom)

    eth_tab <- sub[change_type == "ethnicity_retaining",
                   .N, by = lname][order(-N)]
    eng_tab <- sub[change_type == "ethnicity_hiding",
                   .N, by = lname][order(-N)]

    keep_str <- sprintf("\\textbf{%s}~(%d)", disp, n_keep)
    eth_strs <- if (nrow(eth_tab))
        sprintf("\\textit{%s}~(%d)",
                vapply(eth_tab$lname, title_case, ""), eth_tab$N)
    else character(0)
    eng_strs <- if (nrow(eng_tab))
        sprintf("%s~(%d)",
                vapply(eng_tab$lname, title_case, ""), eng_tab$N)
    else character(0)

    list(
        origin    = org,
        names_str = paste(c(keep_str, eth_strs, eng_strs), collapse = ", "),
        pct_keep  = pct_keep,
        pct_eth   = pct_eth,
        pct_eng   = pct_eng,
        N         = denom
    )
}

rows <- vector("list", nrow(examples))
for (i in seq_len(nrow(examples))) {
    rows[[i]] <- build_row(examples$origin[i],
                           examples$father_lname[i],
                           examples$display_name[i])
}
rows <- Filter(Negate(is.null), rows)

## -----------------------------------------------------------------
## Render LaTeX rows
## -----------------------------------------------------------------
render_row <- function(r, last = FALSE) {
    suffix <- if (last) " \\\\" else " \\\\[0.5em]"
    sprintf("  %-11s & %s\n          & \\textbf{%d} & \\textit{%d} & %d%s",
            r$origin, r$names_str,
            r$pct_keep, r$pct_eth, r$pct_eng, suffix)
}

body_lines <- vapply(seq_along(rows),
                     function(i) render_row(rows[[i]],
                                            last = (i == length(rows))),
                     "")
body <- paste(body_lines, collapse = "\n")

## -----------------------------------------------------------------
## Write tex file
## -----------------------------------------------------------------
preamble <- "\\documentclass[11pt]{article}
\\usepackage{enumitem}
\\usepackage{tabularx}
\\usepackage{array}
\\usepackage{booktabs}
\\begin{document}

\\newcolumntype{L}{>{\\raggedright\\arraybackslash\\small}p{0.62\\textwidth}}
\\newcolumntype{P}{>{\\raggedleft\\arraybackslash\\small}p{2em}}

\\setlength{\\tabcolsep}{4pt}

\\noindent
\\begin{tabular*}{\\textwidth}{@{\\extracolsep{\\fill}} >{\\scshape}l L P @{} P @{} P @{}}
  \\toprule
  origin & \\multicolumn{1}{c}{\\normalfont\\textsc{surname variants}}
         & \\multicolumn{3}{c}{\\normalfont\\textsc{percentage}} \\\\
         & \\multicolumn{1}{c}{\\footnotesize\\normalfont
           (\\textbf{No change}, \\textit{Ethnic change}, English change)}
         & & & \\\\
  \\midrule"

closing <- "
  \\bottomrule
\\end{tabular*}

\\vspace{6pt}
\\noindent\\footnotesize
\\textit{Note:} One example father surname per origin country, picked
for being frequent and recognizably ethnic.  Counts in parentheses
are the number of sons recorded with each surname variant.
\\textbf{Bold} marks the father's surname (ethnic keepers);
\\textit{italics} mark ethnicity-retaining changes (shortenings,
transliterations, or maternal surnames); plain text marks
de-ethnicizing English changes.  The same typography keys the three
percentage columns; rows sum to 100\\%.

\\end{document}
"

out <- paste0(preamble, "\n", body, closing)
writeLines(out, "text/table2_extended.tex")
cat("Wrote text/table2_extended.tex (", length(rows), " rows)\n", sep = "")
