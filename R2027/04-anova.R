######################################################################
# STAT 7000 - Experimental Statistics I
# Chapter 04: One-way ANOVA
# Peng Zeng @ Auburn University
# 2026-12-23
######################################################################

# packages used in this chapter (install once)
# install.packages(c("Sleuth3", "emmeans", "ggplot2"))

######################################################################
# 1. Diet restriction and longevity: data and one-way model
######################################################################

url = "https://www.auburn.edu/~zengpen/teaching/STAT-7000/datasets/"
mice = read.table(paste0(url, "mice.txt"), header = TRUE)
mice$diet = factor(mice$diet,                # order of the groups
  levels = c("NP", "N/N85", "N/R50", "R/R50", "lopro", "N/R40"))

# explore the data
boxplot(lifetime ~ diet, data = mice)
n = table(mice$diet)                         # 49  57  71  56  56  60
m = tapply(mice$lifetime, mice$diet, mean)   # 27.4 32.7 42.3 42.9 39.7 45.1
s = tapply(mice$lifetime, mice$diet, sd)     # 6.1  5.1  7.8  6.7  7.0  6.7

# one-way model: pooled SD
sp = sqrt(sum((n - 1) * s^2) / (sum(n) - 6))    # 6.68,  df = 349 - 6 = 343

######################################################################
# 2. Why not just do many t-tests?
#    (numbers on the slide; code not shown on the slide)
######################################################################

choose(6, 2)                                 # 15 pairs
1 - 0.95^c(1, 2, 5, 10, 15)                  # 0.05 0.10 0.23 0.40 0.54

# simulation: six equal means, all 15 pairwise t-tests
set.seed(7000)
sim = replicate(5000, {
  yy = rnorm(6 * 20); gg = factor(rep(1:6, each = 20))
  any(pairwise.t.test(yy, gg, p.adjust.method = "none")$p.value < 0.05,
      na.rm = TRUE)
})
mean(sim)                                    # at least one false positive: 0.36

######################################################################
# 3. ANOVA F-test
######################################################################

# why "analysis of variance"? two artificial data sets
# (figure on the slide; code not shown on the slide)
set.seed(7)
par(mfrow = c(1, 2))
for (sc in 1:2) {
  mu = if (sc == 1) c(10, 10.5, 11) else c(6, 10, 14)
  sdv = if (sc == 1) 3 else 1.2
  yy = c(sapply(mu, function(m) rnorm(15, m, sdv)))
  gg = rep(1:3, each = 15)
  ff = anova(lm(yy ~ factor(gg)))$F[1]
  plot(gg + runif(45, -0.2, 0.2), yy, pch = 16,
       col = c("red", "blue", "darkgreen")[gg],
       xaxt = "n", xlab = "", ylab = "y", xlim = c(0.5, 3.5), ylim = c(0, 20),
       main = sprintf("%s:  F = %.1f",
                      if (sc == 1) "small between, large within"
                      else "large between, small within", ff),
       cex.main = 0.9)
  axis(1, at = 1:3, labels = paste("group", 1:3))
  segments(1:3 - 0.3, tapply(yy, gg, mean), 1:3 + 0.3, tapply(yy, gg, mean),
           lwd = 3)
}
par(mfrow = c(1, 1))

# diet: sums of squares
ybar = mean(mice$lifetime)                   # grand average: 38.80
SSB = sum(n * (m - ybar)^2)                  # between: 12734
SSW = sum((n - 1) * s^2)                     # within:  15297
sum((mice$lifetime - ybar)^2)                # total:   28031 = SSB + SSW

# contribution of each group (table on the slide)
round(m - ybar, 2)                           # deviations of the averages
round(n * (m - ybar)^2)                      # between-group SS
round((n - 1) * s^2)                         # within-group SS

# diet: F-test
Fstat = (SSB / 5) / (SSW / 343)                 # 57.1
pf(Fstat, 5, 343, lower.tail = FALSE)           # p-value < 0.0001
qf(0.95, 5, 343)                                # upper 5% point: 2.24

# F-distribution with 5 and 343 df
curve(df(x, 5, 343), 0, 5, lwd = 2, yaxt = "n", ylab = "", xlab = "F",
      n = 400)
xx = seq(qf(0.95, 5, 343), 5, length = 100)
polygon(c(xx, rev(xx)), c(df(xx, 5, 343), rep(0, 100)), col = "pink", border = NA)
curve(df(x, 5, 343), 0, 5, lwd = 2, add = TRUE, n = 400)
text(3.6, 0.3, "upper 5%:\nF > 2.24", col = "red")
abline(h = 0)

# the ANOVA F-test in R
fit = lm(lifetime ~ diet, data = mice)     # response ~ group
anova(fit)
summary(fit)$sigma         # pooled SD s_p = sqrt(44.6) = 6.68

# two groups: F-test = two-sample t-test (sparrows of Chapter 3)
sparrow = read.table(paste0(url, "sparrow.txt"), header = TRUE)
anova(lm(humerus ~ status, data = sparrow))     # F = 3.158, p = 0.081
tt = t.test(humerus ~ status, data = sparrow, var.equal = TRUE)
tt$statistic^2                                  # t^2 = 3.158

######################################################################
# 4. Full model vs reduced model
######################################################################

# diet: residuals under the two models
reduced = lm(lifetime ~ 1, data = mice)      # one common mean
full = lm(lifetime ~ diet, data = mice)      # separate group means
deviance(reduced); df.residual(reduced)      # RSS 28031, df 348
deviance(full); df.residual(full)            # RSS 15297, df 343

# figure on the slide (every third residual is drawn)
set.seed(1)
par(mfrow = c(1, 2))
y = mice$lifetime; g = mice$diet
xj = as.numeric(g) + runif(length(y), -0.3, 0.3)
k3 = seq(1, length(y), by = 3)
plot(xj, y, pch = 16, cex = 0.4, col = "gray40", xaxt = "n", xlab = "",
     ylab = "Lifetime", main = "reduced: one common mean", cex.main = 1)
axis(1, at = 1:6, labels = levels(g), cex.axis = 0.8)
segments(xj[k3], y[k3], xj[k3], ybar, col = adjustcolor("red", 0.5), lwd = 0.8)
abline(h = ybar, col = "blue", lwd = 2)
plot(xj, y, pch = 16, cex = 0.4, col = "gray40", xaxt = "n", xlab = "",
     ylab = "Lifetime", main = "full: separate group means", cex.main = 1)
axis(1, at = 1:6, labels = levels(g), cex.axis = 0.8)
segments(xj[k3], y[k3], xj[k3], m[g][k3], col = adjustcolor("red", 0.5), lwd = 0.8)
segments(1:6 - 0.35, m, 1:6 + 0.35, m, col = "blue", lwd = 2)
par(mfrow = c(1, 1))

# diet: the same F-test from two models
anova(reduced, full)       # the same F and p-value as anova(fit)

# Spock trial
library(Sleuth3); spock = case0502           # data sets of the Sleuth
spock$Judge = relevel(spock$Judge, ref = "Spock's")    # Spock judge first
boxplot(Percent ~ Judge, data = spock)
tapply(spock$Percent, spock$Judge, mean)     # 14.6  34.1  33.6 ... 26.8

# comparing models: are judges A-F equal?
spock$group = ifelse(spock$Judge == "Spock's", "Spock", "other")
separate = lm(Percent ~ Judge, data = spock)     # 7 means
two = lm(Percent ~ group, data = spock)          # 2 means
anova(two, separate)                             # F = 1.37, p = 0.26
t.test(Percent ~ group, data = spock, var.equal = TRUE)  # CI 9.6 to 20.2

######################################################################
# 5. Robustness: simulated coverage of 95% CIs for mu1 - mu2
#    (table on the slide "Robustness of ANOVA"; code not shown on the
#    slide; takes 10-20 seconds)
######################################################################

# three normal groups with SDs 1, 1, r; s_p from all three groups
set.seed(7000)
cover = function(n, r, B = 5000) {
  hit = replicate(B, {
    yy = c(rnorm(n), rnorm(n), rnorm(n, 0, r)); gg = factor(rep(1:3, each = n))
    fm = lm(yy ~ gg)
    d = mean(yy[gg == 1]) - mean(yy[gg == 2])
    abs(d) <= qt(0.975, 3 * n - 3) * summary(fm)$sigma * sqrt(2 / n)
  })
  round(100 * mean(hit), 1)
}
ratio = c(1/4, 1/2, 1, 2, 4)                 # SD of group 3
tab = sapply(ratio, function(r) sapply(c(10, 50), cover, r = r))
dimnames(tab) = list(c("n=10", "n=50"), ratio)
tab

######################################################################
# 6. Model checking (diet data)
######################################################################

# residual plots
plot(fitted(full), residuals(full)); abline(h = 0, lty = 2)
qqnorm(residuals(full)); qqline(residuals(full))
max(s) / min(s)                              # ratio of SDs: 1.5
sum(rstudent(full) < -3)                     # studentized residuals: 3

# formal tests of equal SDs
dev = abs(mice$lifetime - ave(mice$lifetime, mice$diet, FUN = median))
anova(lm(dev ~ diet, data = mice))                # Levene: p = 0.020
bartlett.test(lifetime ~ diet, data = mice)       # p = 0.051
oneway.test(lifetime ~ diet, data = mice)         # Welch: F = 64.7

# transformations: Box-Cox
library(MASS)
bc = boxcox(lifetime ~ diet, data = mice, lambda = seq(-1, 4, 0.05))
bc$x[which.max(bc$y)]                        # best lambda: 1.6
ci = range(bc$x[bc$y > max(bc$y) - qchisq(0.95, 1) / 2])
ci                                           # 95% range: 1.30  1.95

# Kruskal-Wallis test
kruskal.test(lifetime ~ diet, data = mice)   # H = 159.0, df = 5

######################################################################
# 7. Planned comparisons (diet data)
######################################################################

# comparing two of the means: (a) N/R50 vs N/N85
d = m["N/R50"] - m["N/N85"]                         # 9.61
se = sp * sqrt(1 / n["N/R50"] + 1 / n["N/N85"])     # 1.19
d / se                                              # t = 8.09
d + c(-1, 1) * qt(0.975, df = 343) * se             # 95% CI: 7.3  11.9

# the five planned comparisons
library(emmeans)                 # install.packages("emmeans") once
emm = emmeans(fit, ~ diet)       # group means; fit = lm(lifetime ~ diet)
planned = contrast(emm, list(    # NP, N/N85, N/R50, R/R50, lopro, N/R40
  a = c( 0, -1,  1, 0, 0, 0),    b = c(0, 0, -1, 1, 0, 0),
  c = c( 0,  0, -1, 0, 0, 1),    d = c(0, 0, -1, 0, 1, 0),
  e = c(-1,  1,  0, 0, 0, 0)))
summary(planned, infer = TRUE)   # estimates, 95% CIs, two-sided p-values
test(planned, side = ">")        # one-sided: (b) 0.31, (c) 0.008

# conclusions
m["N/R40"] - m["N/N85"]                      # 12.4 months
(m["N/R40"] - m["N/N85"]) / m["N/N85"]       # 0.38

######################################################################
# 8. Handicap study: ANOVA and linear combinations
######################################################################

hc = read.table(paste0(url, "handicap.txt"), header = TRUE)
hc$status = factor(tolower(hc$status), levels =
  c("none", "amputee", "crutches", "hearing", "wheelchair"))
boxplot(score ~ status, data = hc)

# ANOVA
tapply(hc$score, hc$status, mean)            # 4.90 4.43 5.92 4.05 5.34
tapply(hc$score, hc$status, sd)              # 1.79 1.59 1.48 1.53 1.75
fit = lm(score ~ status, data = hc); anova(fit)     # F = 2.86, p = 0.030
summary(fit)$sigma                           # 1.63
dev = abs(hc$score - ave(hc$score, hc$status, FUN = median))
anova(lm(dev ~ status, data = hc))           # Levene: p = 0.94

# linear combination: (crutches + wheelchair)/2 - (amputee + hearing)/2
levels(hc$status)       # none  amputee  crutches  hearing  wheelchair
C = c(0, -1/2, 1/2, -1/2, 1/2)               # coefficients, same order
emm = emmeans(fit, ~ status)                 # fit = lm(score ~ status)
mobility = contrast(emm, list(mobility = C))
summary(mobility, infer = TRUE)   # 1.39, SE 0.436, CI 0.52 2.26, p = 0.002

######################################################################
# 9. Handicap study: multiple comparisons
######################################################################

# familywise level of the ten 95% intervals (not shown on the slide)
ptukey(qt(0.975, 65) * sqrt(2), 5, 65)       # 0.72

# multipliers
qt(0.975, 65)                                # LSD: 2.00
qtukey(0.95, 5, 65) / sqrt(2)                # Tukey-Kramer: 2.81
qt(1 - 0.05 / (2 * 10), 65)                  # Bonferroni, m = 10: 2.91
sqrt(4 * qf(0.95, 4, 65))                    # Scheffe: 3.17

# all pairwise comparisons
pairs(emm, adjust = "none")            # LSD: three p-values < 0.05
pairs(emm)                             # Tukey-Kramer (the default)
confint(pairs(emm))                    # crutches - hearing: 0.14  3.60
plot(pairs(emm))                       # Tukey-Kramer intervals

# data-suggested contrast: Scheffe
confint(mobility, adjust = "scheffe", scheffe.rank = 4)    # 0.01  2.78
# scheffe.rank = I - 1 = 4: protects all contrasts of the 5 groups

# other procedures
pairs(emm, adjust = "bonferroni")            # crutches - hearing: p = 0.035
contrast(emm, "trt.vs.ctrl", ref = "none")   # Dunnett: all p > 0.29

######################################################################
# 10. Exercise: balloon colors
######################################################################

bl = read.table(paste0(url, "balloons.txt"), header = TRUE)
bl$color = factor(bl$color, levels = c("p", "y", "o", "b"),
                  labels = c("pink", "yellow", "orange", "blue"))
tapply(bl$time, bl$color, mean)              # 18.34 22.58 21.88 18.19
tapply(bl$time, bl$color, sd)                #  2.30  4.50  2.93  3.02

# (1) ANOVA, (2) contrast
fb = lm(time ~ color, data = bl)
anova(fb)                                    # F = 3.94, p = 0.018
sb = summary(fb)$sigma                       # 3.29
emm = emmeans(fb, ~ color)                   # pink, yellow, orange, blue
ct = contrast(emm, list(pb.yo = c(1/2, -1/2, -1/2, 1/2)))
summary(ct, infer = TRUE)                    # -3.96, SE 1.16, CI -6.3 -1.6

# (3) Tukey-Kramer
qtukey(0.95, 4, 28)                                     # 3.861
qtukey(0.95, 4, 28) / sqrt(2) * sb * sqrt(1/8 + 1/8)    # 4.49
summary(pairs(emm), infer = TRUE)

######################################################################
# 11. Recipe: one-way ANOVA F-test (diet data)
######################################################################

y = mice$lifetime; g = mice$diet          # response; group (a factor)
boxplot(y ~ g)                            # outliers, skewness, spread
fit = lm(y ~ g); anova(fit)               # ANOVA table and F-test
plot(fitted(fit), residuals(fit))         # check equal SDs, outliers
qqnorm(residuals(fit)); qqline(residuals(fit))         # normality
anova(lm(abs(y - ave(y, g, FUN = median)) ~ g))        # Levene
kruskal.test(y ~ g)                       # if the assumptions fail

######################################################################
# 12. Recipe: multiple comparisons (diet data)
######################################################################

library(emmeans); emm = emmeans(fit, ~ g)      # fit = lm(y ~ g)
summary(pairs(emm, adjust = "tukey"), infer = TRUE)         # all pairs
confint(contrast(emm, "trt.vs.ctrl", ref = "N/N85"))        # Dunnett
ct = contrast(emm, list(a = c(0, -1, 1, 0, 0, 0)))    # any contrast
summary(ct, infer = TRUE)                      # planned: individual CI
confint(ct, adjust = "scheffe", scheffe.rank = 5)      # rank = I - 1

######################################################################
# THE END
######################################################################
