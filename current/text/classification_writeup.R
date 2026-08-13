library(data.table)

dt <- fread("./data/bunmd_foreign.csv")

mydt <- dt[, .(lname)]
mydt[, N := .N, by = lname]
tt = table(mydt$N)
plot(tt, log = 'x')

ptt = tt/sum(tt)
plot(names(ptt), cumsum(ptt), type = 's', log = 'x',
     ylim = c(0, 1),
     xlab = "Frequency of last name",
     ylab = "Cumulative proportion",
     axes = F)
axis(1)
axis(2, at = seq(0, 1, .25), las = 2)
abline(v = 4, lty = 2)
freq_1 = cumsum(tt/sum(tt))[1]
freq_4 = cumsum(tt/sum(tt))[4]
abline(h = freq_4, lty = 2)
## freq_5 = NA
axis(2, at = c(freq_1, freq_4), labels = round(c(freq_1, freq_4),2),
     las = 2)

abline(v = 10)
