######################################################################
# STAT 7000 - Experimental Statistics I
# Chapter 02: Statistical inference for one variable
# Peng Zeng @ Auburn University
# 2026-12-20
######################################################################

url = "https://www.auburn.edu/~zengpen/teaching/STAT-7000/datasets/"
body    = read.csv(paste0(url, "bodymeasure.csv"))
dropout = read.table(paste0(url, "dropout.txt"), header = TRUE)

adult = subset(body, age >= 20)           # keep the adults only

######################################################################
# 1. One categorical variable (NHANES adults)
######################################################################

nrow(body); nrow(adult)
table(body$marital == "")                 # missing marital = children

lev = c("married", "living with partner", "never married",
        "divorced", "separated", "widowed")
adult$marital = factor(adult$marital, levels = lev)

freq = table(adult$marital)               # frequency table
round(100 * prop.table(freq), 1)          # percents

par(mar = c(4.5, 8, 0.5, 1), las = 1)
barplot(rev(freq), horiz = TRUE, col = "steelblue", xlab = "Count")

######################################################################
# 2. One numerical variable (Alabama dropout rates)
######################################################################

y = dropout$rate                          # the 67 dropout rates

# histogram
hist(y, breaks = seq(20, 65, by = 5), col = "lightblue", main = "",
     xlab = "Dropout rate (%)", ylab = "Number of counties")

# common shapes (simulated)
set.seed(7000)
par(mfrow = c(1, 4))
sh = list("symmetric"    = rnorm(1000),
          "right-skewed" = rgamma(1000, 2),
          "left-skewed"  = -rgamma(1000, 2),
          "bimodal"      = c(rnorm(500, 0), rnorm(500, 4)))
for (k in names(sh))
  hist(sh[[k]], breaks = 25, col = "gray85", border = "gray50",
       main = k, xlab = "", ylab = "", axes = FALSE)
par(mfrow = c(1, 1))

# measures of center
length(y)                                 # 67
mean(y); median(y)                        # 40.39  38.9

# measures of spread
sd(y); var(y)                             # 7.58  57.53
range(y); IQR(y)                          # 24.4 60.4  10.1

# percentiles and quartiles
quantile(y)                               # 24.40 34.55 38.90 44.65 60.40
summary(y)                                # min, Q1, median, mean, Q3, max

# outliers: 1.5 IQR rule
q = quantile(y, c(0.25, 0.75))
lower = q[1] - 1.5 * IQR(y); upper = q[2] + 1.5 * IQR(y)
c(lower, upper)                           # 19.4  59.8
dropout[y < lower | y > upper, ]          # Russell 60.4

# boxplot
boxplot(y, horizontal = TRUE, col = "lightblue", xlab = "Dropout rate (%)")

######################################################################
# 3. Normal distribution: heights of adult women
######################################################################

pnorm(c(1, 2, 3)) - pnorm(c(-1, -2, -3))  # 68-95-99.7: 0.683 0.954 0.997

women = subset(adult, gender == "F")
h = na.omit(women$height)                 # remove missing values
mean(h); sd(h)                            # 160.7  7.3

hist(h, breaks = 40, prob = TRUE, col = "gray90", border = "gray60",
     main = "", xlab = "Height of adult women (cm)", ylab = "Density")
curve(dnorm(x, mean = 160.7, sd = 7.3), add = TRUE, col = "red", lwd = 2)

# normal probabilities
z = (175 - 160.7) / 7.3                   # z = 1.96
1 - pnorm(175, mean = 160.7, sd = 7.3)    # model: P(Y > 175) = 0.025
1 - pnorm(z)                              # the same, using N(0, 1)
mean(h > 175)                             # data: 0.026

######################################################################
# 4. Sampling distribution and CLT (simulation)
######################################################################

set.seed(7000)
B = 5000

# normal population: N(100, 15^2); sample means for n = 1, 4, 16
# SD of the sample means = 15 / sqrt(n) = 15, 7.5, 3.75
par(mfrow = c(1, 3))
for (nn in c(1, 4, 16)) {
  m = replicate(B, mean(rnorm(nn, 100, 15)))
  hist(m, breaks = 40, xlim = c(40, 160), col = "lightblue", border = "gray50",
       main = bquote(n == .(nn) ~ "  SD of means" %~~% .(round(sd(m), 1))),
       xlab = "sample mean", ylab = "", yaxt = "n")
}

# right-skewed population (exponential with mean 10)
par(mfrow = c(1, 4))
curve(dexp(x, 1/10), 0, 50, lwd = 2, col = "red", main = "population",
      xlab = "y", ylab = "", yaxt = "n")
for (nn in c(2, 10, 30)) {
  m = replicate(B, mean(rexp(nn, 1/10)))
  hist(m, breaks = 40, col = "lightblue", border = "gray50",
       main = paste("means, n =", nn), xlab = "sample mean",
       ylab = "", yaxt = "n")
}

######################################################################
# 5. t distribution
######################################################################

par(mfrow = c(1, 1))
curve(dnorm(x), -4, 4, lwd = 2, ylab = "density", xlab = "")
curve(dt(x, 2), add = TRUE, lwd = 2, col = "red", lty = 2)
curve(dt(x, 5), add = TRUE, lwd = 2, col = "blue", lty = 3)
legend("topright", c("N(0, 1)", "t, df = 5", "t, df = 2"),
       col = c("black", "blue", "red"), lty = c(1, 3, 2), lwd = 2, bty = "n")

qt(0.975, df = c(5, 10, 30, 100))         # 2.571 2.228 2.042 1.984
qnorm(0.975)                              # 1.960

######################################################################
# 6. Confidence interval: meaning (simulation of 50 intervals)
######################################################################

set.seed(2027)
mu0 = 100; s0 = 15; nn = 25; K = 50
ci = t(replicate(K, {
  x = rnorm(nn, mu0, s0)
  mean(x) + c(-1, 1) * qt(0.975, nn - 1) * sd(x) / sqrt(nn)
}))
miss = ci[, 1] > mu0 | ci[, 2] < mu0
sum(miss)                                 # 3 intervals miss mu

plot(NA, xlim = range(ci), ylim = c(1, K), xlab = "", ylab = "",
     yaxt = "n")
segments(ci[, 1], 1:K, ci[, 2], 1:K, col = ifelse(miss, "red", "gray40"),
         lwd = ifelse(miss, 2.5, 1.5))
abline(v = mu0, col = "blue", lwd = 2)
mtext(expression(mu == 100), side = 1, line = 2.5, at = mu0, col = "blue")

######################################################################
# 7. One-sample inference: waist circumference of adult men
######################################################################

men = subset(adult, gender == "M")
w = na.omit(men$waist)                    # waist of adult men
n = length(w); ybar = mean(w); s = sd(w)  # 2637  101.55  15.48

hist(w, breaks = 40, col = "lightblue", border = "gray50", main = "",
     xlab = "Waist circumference of adult men (cm)",
     ylab = "Number of men")
abline(v = 102, col = "red", lwd = 2, lty = 2)   # the 102 cm cutoff

# 95% confidence interval
se = s / sqrt(n)                          # 0.301
tstar = qt(0.975, df = n - 1)             # 1.961
ybar + c(-1, 1) * tstar * se              # 95% CI: 100.96  102.14

# test H0: mu = 102
tstat = (ybar - 102) / se                 # -1.49
2 * pt(-abs(tstat), df = n - 1)           # two-sided p-value: 0.136

# p-value picture
xx = seq(-4, 4, length = 400)
plot(xx, dt(xx, n - 1), type = "l", lwd = 2, axes = FALSE, xlab = "", ylab = "")
axis(1, at = c(-4, round(tstat, 2), 0, -round(tstat, 2), 4))
L = xx <= tstat; R = xx >= -tstat
polygon(c(-4, xx[L], tstat), c(0, dt(xx[L], n - 1), 0), col = "salmon", border = NA)
polygon(c(-tstat, xx[R], 4), c(0, dt(xx[R], n - 1), 0), col = "salmon", border = NA)
lines(xx, dt(xx, n - 1), lwd = 2)
pv = 2 * pt(-abs(tstat), n - 1)
text(-3, 0.12, sprintf("area = %.3f", pv / 2), col = "red")
text( 3, 0.12, sprintf("area = %.3f", pv / 2), col = "red")

# one-sided p-value, Ha: mu < 102
pt(tstat, df = n - 1)                     # lower tail: 0.068

# the one-sample t-test in R
t.test(w, mu = 102)                       # two-sided test and 95% CI
t.test(w, mu = 102, alternative = "less") # Ha: mu < 102, p = 0.068

######################################################################
# 8. Checking normality
######################################################################

set.seed(7000)
par(mfrow = c(2, 4))
sh = list("normal"       = rnorm(200),
          "right-skewed" = rgamma(200, 2),
          "left-skewed"  = -rgamma(200, 2),
          "heavy tails"  = rt(200, 3))
for (k in names(sh))
  hist(sh[[k]], breaks = 20, col = "gray85", border = "gray50",
       main = k, xlab = "", ylab = "", axes = FALSE)
for (k in names(sh)) {
  qqnorm(sh[[k]], main = "", xlab = "", ylab = "", pch = 16, cex = 0.6,
         axes = FALSE); box()
  qqline(sh[[k]], col = "red", lwd = 2)
}

par(mfrow = c(1, 2))
qqnorm(dropout$rate, main = "Dropout rates (n = 67)", pch = 16, cex = 0.7)
qqline(dropout$rate, col = "red", lwd = 2)
qqnorm(w, main = "Waist of men (n = 2637)", pch = 16, cex = 0.4)
qqline(w, col = "red", lwd = 2)

shapiro.test(dropout$rate)                # W = 0.984, p-value = 0.547
shapiro.test(w)                           # W = 0.983, p-value < 2.2e-16

######################################################################
# 9. Recipe: one-sample t-test
######################################################################

y = w; mu0 = 102                          # data and mu0 (waist example)
qqnorm(y); qqline(y)                      # check normality (and outliers)
t.test(y, mu = mu0)                       # two-sided test and 95% CI
t.test(y, mu = mu0, alternative = "greater")   # or "less"
t.test(y, mu = mu0, conf.level = 0.99)    # 99% CI

######################################################################
# THE END
######################################################################
