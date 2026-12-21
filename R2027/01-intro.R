######################################################################
# STAT 7000 - Experimental Statistics I
# Chapter 01: Introduction
# Peng Zeng @ Auburn University
# 2026-12-20
######################################################################

library(Sleuth3)

######################################################################
# Case studies from Ramsey and Schafer (2013), Chapter 1
# case0101: Motivation and creativity (randomized experiment)
######################################################################

str(case0101)
aggregate(Score ~ Treatment, data = case0101,
          FUN = function(x) c(n = length(x), mean = mean(x), sd = sd(x)))

par(mar = c(4.5, 6, 1, 1), las = 1)
boxplot(Score ~ Treatment, data = case0101, horizontal = TRUE,
        col = c("lightblue", "lightgreen"),
        xlab = "Creativity score", ylab = "")
stripchart(Score ~ Treatment, data = case0101, add = TRUE,
           method = "jitter", pch = 19, cex = 0.7)

######################################################################
# Case studies from Ramsey and Schafer (2013), Chapter 1
# case0102: Sex discrimination in employment (observational study)
######################################################################

str(case0102)
aggregate(Salary ~ Sex, data = case0102,
          FUN = function(x) c(n = length(x), mean = mean(x), sd = sd(x)))

par(mar = c(4.5, 6, 1, 1), las = 1)
boxplot(Salary ~ Sex, data = case0102, horizontal = TRUE,
        col = c("pink", "lightblue"),
        xlab = "Starting salary (US dollars)", ylab = "")
stripchart(Salary ~ Sex, data = case0102, add = TRUE,
           method = "jitter", pch = 19, cex = 0.7)

######################################################################
# THE END
######################################################################
