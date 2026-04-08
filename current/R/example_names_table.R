## Example names table for many_countries paper
## Shows top father surnames and what sons' surnames became

library(data.table)

dt <- fread("data/many_countries_classified.csv")

## ============================================================
## Pick recognizably ethnic father surnames with decent N
## ============================================================

## For each origin, show top example names with details
## Use "my_name" to avoid collision with dt$fname column

show_example <- function(dt, org, my_name) {
    sub <- dt[origin == org & father_lname == my_name]
    if (nrow(sub) == 0) return(NULL)

    N <- nrow(sub)
    n_same <- sum(sub$lname == my_name)
    pct_same <- round(100 * n_same / N, 1)

    ## son surnames sorted by frequency
    tt <- sub[, .N, by = .(lname, change_type)][order(-N)]

    cat(sprintf("\n%s (%s) — N=%d, retained=%d (%.1f%%)\n",
                my_name, org, N, n_same, pct_same))

    n_show <- min(nrow(tt), 20)
    for (i in 1:n_show) {
        marker <- ""
        if (tt[i, lname] == my_name) marker <- " <-- same"
        cat(sprintf("  %-25s %4d  [%s]%s\n",
                    tt[i, lname], tt[i, N],
                    tt[i, change_type], marker))
    }
    if (nrow(tt) > 20)
        cat(sprintf("  ... and %d more unique surnames\n", nrow(tt) - 20))

    invisible(list(origin = org, father_name = my_name,
                   N = N, n_same = n_same, pct_same = pct_same,
                   top_changes = tt))
}

## ============================================================
## European origins (good N)
## ============================================================

cat("\n====== ITALY ======\n")
for (nm in c("RUSSO", "CARUSO", "ROMANO", "ESPOSITO", "LOMBARDI"))
    show_example(dt, "Italy", nm)

cat("\n====== GERMANY ======\n")
for (nm in c("SCHMIDT", "MUELLER", "SCHNEIDER", "HOFFMANN", "WAGNER"))
    show_example(dt, "Germany", nm)

cat("\n====== POLAND ======\n")
for (nm in c("KOWALSKI", "NOWAK", "WISNIEWSKI", "KAMINSKI", "LEWANDOWSKI"))
    show_example(dt, "Poland", nm)

cat("\n====== RUSSIA ======\n")
for (nm in c("ROSENBERG", "GOLDSTEIN", "SHAPIRO", "LEVINE", "BERZINS"))
    show_example(dt, "Russia", nm)

cat("\n====== GREECE ======\n")
for (nm in c("PAPADOPOULOS", "PAPPAS", "STAVROPOULOS", "PETROPOULOS", "MAKRIS"))
    show_example(dt, "Greece", nm)

cat("\n====== HUNGARY ======\n")
for (nm in c("KOVACS", "NAGY", "SZABO", "HORVATH", "TOTH"))
    show_example(dt, "Hungary", nm)

## ============================================================
## New expanded countries
## ============================================================

cat("\n====== IRAN ======\n")
for (nm in c("AMINI", "EBRAHIMI", "ASHRAFI", "MOGHADAM", "PARTOVI",
             "HASHEMI", "HOSSEINI", "MOHAMMADI", "AHMADI", "TEHRANI",
             "SAIDI", "SARKIS"))
    show_example(dt, "Iran", nm)

cat("\n====== EGYPT ======\n")
for (nm in c("IBRAHIM", "YOUSSEF", "HANNA", "SALAMA", "MANSOUR",
             "GUIRGUIS", "BOUTROS", "SOLIMAN", "WAHBA", "ZAKI",
             "KHALIL", "HASSAN", "AHMED", "SIDHOM", "HARARI", "MIZRAHI"))
    show_example(dt, "Egypt", nm)

cat("\n====== JAPAN ======\n")
for (nm in c("TANAKA", "YAMAMOTO", "NAKAMURA", "MATSUMOTO", "TAKAHASHI",
             "WATANABE", "SAITO", "SATO", "OKADA", "IKEDA"))
    show_example(dt, "Japan", nm)

cat("\n====== CHINA ======\n")
for (nm in c("WONG", "LEE", "CHAN", "YEE", "CHIN", "FONG",
             "CHANG", "CHEN", "NG", "WANG"))
    show_example(dt, "China", nm)

cat("\n====== IRELAND ======\n")
for (nm in c("OSULLIVAN", "OCONNOR", "OBRIEN", "MURPHY", "KELLY"))
    show_example(dt, "Ireland", nm)


## ============================================================
## Compact summary table
## ============================================================

cat("\n\n========================================\n")
cat("Retention rates for all example names\n")
cat("========================================\n\n")

all_names <- list(
    Italy   = c("RUSSO", "CARUSO", "ROMANO", "ESPOSITO", "LOMBARDI"),
    Germany = c("SCHMIDT", "MUELLER", "SCHNEIDER", "HOFFMANN", "WAGNER"),
    Poland  = c("KOWALSKI", "NOWAK", "WISNIEWSKI", "KAMINSKI", "LEWANDOWSKI"),
    Russia  = c("ROSENBERG", "GOLDSTEIN", "SHAPIRO", "LEVINE", "BERZINS"),
    Greece  = c("PAPADOPOULOS", "PAPPAS", "STAVROPOULOS", "PETROPOULOS", "MAKRIS"),
    Hungary = c("KOVACS", "NAGY", "SZABO", "HORVATH", "TOTH"),
    Iran    = c("AMINI", "EBRAHIMI", "ASHRAFI", "MOGHADAM", "PARTOVI",
                "HASHEMI", "HOSSEINI", "MOHAMMADI", "AHMADI", "TEHRANI", "SAIDI"),
    Egypt   = c("IBRAHIM", "YOUSSEF", "HANNA", "SALAMA", "MANSOUR",
                "GUIRGUIS", "BOUTROS", "SOLIMAN", "WAHBA", "ZAKI",
                "KHALIL", "HASSAN", "AHMED", "SIDHOM", "HARARI", "MIZRAHI"),
    Japan   = c("TANAKA", "YAMAMOTO", "NAKAMURA", "MATSUMOTO", "TAKAHASHI",
                "WATANABE", "SAITO", "SATO", "OKADA", "IKEDA"),
    China   = c("WONG", "LEE", "CHAN", "YEE", "CHIN", "FONG",
                "CHANG", "CHEN", "NG", "WANG"),
    Ireland = c("OSULLIVAN", "OCONNOR", "OBRIEN", "MURPHY", "KELLY")
)

cat(sprintf("%-20s %-12s %6s %8s %10s\n",
            "Father surname", "Origin", "N", "Retained", "Pct"))
cat(strrep("-", 60), "\n")

for (org in names(all_names)) {
    for (my_name in all_names[[org]]) {
        sub <- dt[origin == org & father_lname == my_name]
        if (nrow(sub) == 0) next
        N <- nrow(sub)
        n_same <- sum(sub$lname == my_name)
        pct_same <- round(100 * n_same / N, 1)
        cat(sprintf("%-20s %-12s %6d %8d %9.1f%%\n",
                    my_name, org, N, n_same, pct_same))
    }
    cat("\n")
}


dt[origin == "Egypt" & father_lname == "IBRAHIM", .(fname, lname, father_fname, father_lname)]
> dt[origin == "Egypt" & father_lname == "IBRAHIM", .(fname, lname, father_fname, father_lname)]
##        fname   lname father_fname father_lname
##       <char>  <char>       <char>       <char>
##  1:    KAMAL IBRAHIM         AWAD      IBRAHIM
##  2:        S IBRAHIM         RIAD      IBRAHIM
##  3:     SAMI ABRAHAM    ABDELMESS      IBRAHIM
##  4:     ZAKI IBRAHIM       WAHIBA      IBRAHIM
##  5:        R IBRAHIM    ABDELWAHA      IBRAHIM
##  6:  MAHMOUD IBRAHIM        AHMED      IBRAHIM
##  7:    FAYEZ IBRAHIM        FARES      IBRAHIM
##  8:    RAFIK  MAKARY         ZAKY      IBRAHIM
##  9: GUIRGUIS IBRAHIM   ABDELMESSI      IBRAHIM
## 10:     AZIZ   KAMEL        KAMEL      IBRAHIM
## 11:  MOKHTAR IBRAHIM      HUSSEIN      IBRAHIM
## 12:     AZIZ IBRAHIM         AWAD      IBRAHIM
## 13:     ASIM IBRAHIM        MAHEL      IBRAHIM
## 14:  ABRAHAM VAUSHER       NAGUIB      IBRAHIM
## 15:      TOM   SELIM        SELIM      IBRAHIM
## 16:     EZZY LUSSANE          ALI      IBRAHIM
## 17:  MAURICE IBRAHIM        MILAD      IBRAHIM
## 18:   ANTOUN IBRAHIN        SELIM      IBRAHIM
## 19:  IBRAHIM  BIBAWY       BIBAWY      IBRAHIM
## 20:     REDA IBRAHIM       BOTROS      IBRAHIM
## 21:    FOUAD IBRAHIM        SALIB      IBRAHIM
## 22:  ALFONSE  GOBRAN       GOBRAN      IBRAHIM
##        fname   lname father_fname father_lname

foo = dt[origin == "Egypt" & father_lname == "IBRAHIM", .(fname, lname, father_fname, father_lname)][, table(lname)]
sort(foo, decreasing = T)
## lname
## IBRAHIM ABRAHAM  BIBAWY  GOBRAN IBRAHIN   KAMEL LUSSANE  MAKARY   SELIM VAUSHER 
##      13       1       1       1       1       1       1       1       1       1 


dt[origin == "Egypt" & father_lname == "IBRAHIM" & lname == "VAUSHER"]


foo = dt[origin == "Egypt" & father_lname == "YOUSSEF", .(fname, lname, father_fname, father_lname)][, table(lname)]
lname
  AYOUB   EFFAT ELIAHOU   FARAG   MARAY SAWIRIS YOUSSEF 
      1       1       1       1       1       1       7 


dt[origin == "Egypt" & father_lname == "YOUSSEF", .(fname, lname, father_fname, father_lname)]
