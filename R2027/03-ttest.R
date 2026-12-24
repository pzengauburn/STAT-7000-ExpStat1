######################################################################
# STAT 7000 - Experimental Statistics I
# Chapter 03: Comparing two populations
# Peng Zeng @ Auburn University
# 2026-12-21
######################################################################

######################################################################
# 1. House sparrows: two-sample t-test
######################################################################

url = "https://www.auburn.edu/~zengpen/teaching/STAT-7000/datasets/"
sparrow = read.table(paste0(url, "sparrow.txt"), header = TRUE)
sparrow$status = factor(sparrow$status,      # order: group 1, group 2
                        levels = c("PERISHED", "SURVIVED"))

# explore the data
boxplot(humerus ~ status, data = sparrow, horizontal = TRUE)
n = table(sparrow$status)                            # 24  35
m = tapply(sparrow$humerus, sparrow$status, mean)    # 727.92  738.00
s = tapply(sparrow$humerus, sparrow$status, sd)      # 23.54  19.84
tapply(sparrow$humerus, sparrow$status, median)      # 733.5  736.0

# pooled SD and standard error
sp = sqrt(sum((n - 1) * s^2) / (sum(n) - 2))    # 21.41
se = sp * sqrt(1/n[1] + 1/n[2])                 # 5.67

# two-sample t-test
tstat = (m[2] - m[1]) / se                      # 1.78
2 * pt(-abs(tstat), df = sum(n) - 2)            # two-sided p-value 0.081

# confidence interval for mu2 - mu1
tstar = qt(0.975, df = sum(n) - 2)              # 2.002
(m[2] - m[1]) + c(-1, 1) * tstar * se           # 95% CI: -1.28  21.45

# the two-sample t-test in R
t.test(humerus ~ status, data = sparrow, var.equal = TRUE)
survived = sparrow$humerus[sparrow$status == "SURVIVED"]
perished = sparrow$humerus[sparrow$status == "PERISHED"]
t.test(survived, perished, var.equal = TRUE)    # x - y: t = 1.78

######################################################################
# 2. Unequal standard deviations
######################################################################

# checking equal standard deviations
s[1] / s[2]                                     # 1.19
var.test(humerus ~ status, data = sparrow)      # F-test: p = 0.36
y = sparrow$humerus; g = sparrow$status
dev = abs(y - ave(y, g, FUN = median))          # distance to group median
t.test(dev ~ g, var.equal = TRUE)               # Levene's test: p = 0.58
# same as leveneTest(humerus ~ status, data = sparrow) in package car

# Welch t-test
t.test(humerus ~ status, data = sparrow)   # Welch (no var.equal = TRUE)
# R: t = -1.72 (perished - survived), df = 43.8, p = 0.092

# pooled or Welch? different means AND different SDs
par(mar = c(2.5, 1, 0.5, 1))
curve(dnorm(x, 0, 1), -4, 12, lwd = 2, col = "blue", yaxt = "n",
      xlab = "", ylab = "", ylim = c(0, 0.42))
curve(dnorm(x, 3, 3), add = TRUE, lwd = 2, col = "red", lty = 2)
legend("topright", c("group 1: mean 0, SD 1", "group 2: mean 3, SD 3"),
       col = c("blue", "red"), lty = 1:2, lwd = 2, bty = "n")
par(mar = c(5.1, 4.1, 4.1, 2.1))                  # default margins

######################################################################
# 3. Robustness: simulated coverage of 95% CIs (pooled t)
#    (tables on the slides "Departure from Normality" and
#     "Different Standard Deviations"; code not shown on the slides)
######################################################################

set.seed(7000)
B = 5000
cover = function(r1, r2, n1, n2, mu1, mu2) {
  hit = replicate(B, {
    x1 = r1(n1); x2 = r2(n2)
    ci = t.test(x2, x1, var.equal = TRUE)$conf.int
    ci[1] <= mu2 - mu1 & mu2 - mu1 <= ci[2]
  })
  round(100 * mean(hit), 1)
}

# (a) non-normal populations with the same shape and SD, equal n
pops = list(
  "normal"            = list(r = function(n) rnorm(n),       mu = 0),
  "strongly skewed"   = list(r = function(n) rexp(n),        mu = 1),
  "heavy-tailed (t3)" = list(r = function(n) rt(n, 3),       mu = 0),
  "short-tailed"      = list(r = function(n) runif(n),       mu = 0.5))
tabA = sapply(pops, function(p)
  sapply(c(5, 10, 25, 50), function(nn) cover(p$r, p$r, nn, nn, p$mu, p$mu)))
rownames(tabA) = paste0("n=", c(5, 10, 25, 50))
tabA

# (b) normal populations with different SDs, equal and unequal n
ratio = c(1/4, 1/2, 1, 2, 4)                       # sigma2 / sigma1
nn = rbind(c(10, 10), c(100, 100), c(10, 40), c(100, 400))
tabB = t(apply(nn, 1, function(k)
  sapply(ratio, function(r)
    cover(function(n) rnorm(n), function(n) rnorm(n, 0, r), k[1], k[2], 0, 0))))
dimnames(tabB) = list(apply(nn, 1, paste, collapse = ","), ratio)
tabB

######################################################################
# 4. Agent Orange: outliers
######################################################################

library(Sleuth3); ao = case0302    # data sets of the Sleuth
boxplot(Dioxin ~ Veteran, data = ao, horizontal = TRUE)

# do the outliers matter?
vietnam = ao$Dioxin[ao$Veteran == "Vietnam"]
other = ao$Dioxin[ao$Veteran == "Other"]
t.test(vietnam, other, var.equal = TRUE, alternative = "greater")  # 0.40
v45 = vietnam[vietnam < 45]; v25 = vietnam[vietnam < 25]  # drop outliers
t.test(v45, other, var.equal = TRUE, alternative = "greater")      # 0.48
t.test(v25, other, var.equal = TRUE, alternative = "greater")      # 0.54

######################################################################
# 5. Cloud seeding: log transformation
######################################################################

cloud = case0301
seeded = cloud$Rainfall[cloud$Treatment == "Seeded"]
unseeded = cloud$Rainfall[cloud$Treatment == "Unseeded"]
mean(unseeded); sd(unseeded); median(unseeded)   # 164.6  278.4   44.2
mean(seeded); sd(seeded); median(seeded)         # 442.0  650.8  221.6

# log transformation
boxplot(Rainfall ~ Treatment, data = cloud, horizontal = TRUE)
boxplot(log(Rainfall) ~ Treatment, data = cloud, horizontal = TRUE)
max(cloud$Rainfall) / min(cloud$Rainfall)       # 2745.6

# analysis on the log scale
mean(log(unseeded)); sd(log(unseeded))          # 3.990  1.642
mean(log(seeded)); sd(log(seeded))              # 5.134  1.600
t.test(log(seeded), log(unseeded), var.equal = TRUE,
       alternative = "greater")                 # t = 2.54, p = 0.007
tt = t.test(log(seeded), log(unseeded), var.equal = TRUE)  # two-sided
tt$conf.int                                     # 0.241  2.047

# interpretation after a log transformation
exp(tt$estimate[1] - tt$estimate[2])            # 3.14
exp(tt$conf.int)                                # 1.27  7.74

# conclusion: t-test on the original scale
t.test(seeded, unseeded, var.equal = TRUE)      # original scale: p = 0.051

######################################################################
# 6. Cognitive load: Wilcoxon rank-sum test
######################################################################

cog = case0402
stripchart(Time ~ Treatment, data = cog, method = "stack")

# the idea
cog$rank = rank(cog$Time)                       # ties: average ranks
sum(cog$rank[cog$Treatment == "Modified"])      # T = 137

# results (mean and SD of T under H0; not shown as code on the slides)
14 * mean(cog$rank)                             # mean of T: 203
sd(cog$rank) * sqrt(14 * 14 / 28)               # SD of T: 21.7
wilcox.test(Time ~ Treatment, data = cog, alternative = "greater",
            exact = FALSE, correct = FALSE)     # W = 164, p = 0.0012
# "greater": first group (conventional) takes longer

######################################################################
# 7. Schizophrenia: paired t-test, signed-rank, sign test
######################################################################

sz = case0202
d = sz$Unaffected - sz$Affected                 # differences
sum(d > 0)                                      # 14 of 15 positive
stripchart(d, method = "stack"); abline(v = 0, lty = 2)

# paired t-test
mean(d); sd(d)                                  # 0.199  0.238
t.test(d)                          # t = 3.23, p = 0.006, CI 0.067 0.331
t.test(sz$Unaffected, sz$Affected, paired = TRUE)   # the same

# why pairing matters: the (incorrect) two-sample t-test
t.test(sz$Unaffected, sz$Affected, var.equal = TRUE)  # p-value = 0.056

# nonparametric alternatives for paired data
wilcox.test(d, exact = FALSE)                   # signed-rank: p = 0.004
binom.test(sum(d > 0), length(d))               # sign test: p = 0.001

######################################################################
# 8. Recipe: two-sample t-test (equal SDs), sparrow data
######################################################################

y1 = perished; y2 = survived           # data of groups 1, 2 (sparrows)
boxplot(list(y1, y2)); sd(y1) / sd(y2) # check outliers, skewness, SDs
t.test(y2, y1, var.equal = TRUE)       # two-sided; 95% CI for mu2 - mu1
t.test(y2, y1, var.equal = TRUE, alternative = "greater")  # or "less"
t.test(y2, y1, var.equal = TRUE, conf.level = 0.99)        # 99% CI

######################################################################
# THE END
######################################################################
