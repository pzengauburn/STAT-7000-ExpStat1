######################################################################
# STAT 7000 Experimental Statistics I
# Lab 1 - Introduction to R Programming
# R codes used in the lab handout, run line by line:
#   Ctrl+Enter (RStudio, Windows), Cmd+Return (Mac), Ctrl+R (R GUI, Windows)
######################################################################

######################################################################
# 2. R as a calculator
######################################################################

3 / 2 + 4.2 - 5 * 2e-1 + 3^2

# use parentheses to avoid confusion
3 / 2 + 4.2 - 5 * (2e-1) + 3^2

3^2               # = 9, 3 to the power of 2
10 %% 3           # = 1, remainder of 10 divided by 3
10 %/% 3          # = 3, integer division

sqrt(256)         # = 16, square root
exp(1)            # = 2.718282, exponential function
log(10)           # = 2.302585, natural logarithm (base e)
log10(100)        # = 2, logarithm with base 10
log(8, base = 2)  # = 3, logarithm with base 2
abs(-3.7)         # = 3.7, absolute value
round(3.14159, 2) # = 3.14, round to 2 decimal places
sin(pi / 2)       # = 1, pi is a built-in constant

help(sqrt)        # open the documentation of sqrt()
?log              # same as help(log)

# types of numbers
typeof(3)         # "double": a real (floating-point) number
typeof(3L)        # "integer"
3.1e+2            # = 310, scientific notation
sqrt(-1)          # NaN with a warning: R works with real numbers
sqrt(-1 + 0i)     # 0+1i, complex number

######################################################################
# 3. Variables and vectors
######################################################################

# create variables
a = 4             # create a numeric variable
b <- "Auburn"     # create a character variable ("<-" works like "=")
a * 5             # = 20
a = a + 5         # = 9, update the value of a variable
a

# create vectors
x = c(2, 4, 3.5, 5.1, 7, 0)                 # a numeric vector
pets = c("Tom", "Jerry", "Spike", "Tyke")   # a character vector

1:10                           # integers from 1 to 10
seq(0, 1, by = 0.25)           # 0.00 0.25 0.50 0.75 1.00
rep(c("A", "B"), times = 3)    # "A" "B" "A" "B" "A" "B"
rep(c("A", "B"), each = 3)     # "A" "A" "A" "B" "B" "B"
length(x)                      # = 6, number of elements

# index a vector
x[2]            # value of the 2nd element
x[2:4]          # the 2nd to 4th elements
x[c(1, 3, 5)]   # the 1st, 3rd, 5th elements
x[-3]           # all elements except the 3rd
x[-c(1, 3, 5)]  # all elements except the 1st, 3rd, 5th

x[3] = 10.3        # change the value of the 3rd element
pets[-1] = "N/A"   # change all elements except the 1st
pets

# vectorization
a = c(1, 2, 3, 4, 5)
b = c(-5, -4, -3, -2, -1)

a + 5           # add 5 to each element
a + b           # element-wise addition
a * b           # element-wise multiplication
a^2             # square each element
exp(a)          # exp() is applied to each element

# functions that summarize a vector
sum(a)          # = 15
mean(a)         # = 3
sd(a)           # = 1.581139, standard deviation
var(a)          # = 2.5, variance
min(a)          # = 1
max(a)          # = 5
median(a)       # = 3

# comparison and logical operators
3 == 2               # FALSE
4 >= 3               # TRUE
4 != 3               # TRUE
!(4 > 3)             # FALSE
(4 > 3) && (5 > 2)   # TRUE, both are TRUE
(4 > 3) || (5 < 2)   # TRUE, at least one is TRUE

a > 2.5                  # a logical vector
(a > 2.5) & (a < 4.5)    # element-wise "and"
(a < 2)   | (a > 4)      # element-wise "or"
sum(a > 2.5)             # = 3, TRUE counts as 1 and FALSE as 0

# (a > 2.5) && (a < 4.5) # ERROR in R >= 4.3: && needs single values

# logical indexing
a[a > 2.5]               # elements larger than 2.5
a[a > 2.5] = 0           # replace elements larger than 2.5 by 0
a

# missing values
y = c(3, NA, 5, 8)
mean(y)                  # NA, because one value is missing
mean(y, na.rm = TRUE)    # = 5.333333, remove NA first
is.na(y)                 # FALSE TRUE FALSE FALSE
sum(is.na(y))            # = 1, number of missing values

######################################################################
# 4. R packages
######################################################################

# install once on each computer: remove the leading "#" and run the line below
# install.packages("Sleuth3")
library(Sleuth3)               # load each time you start R

?case0101                      # description of the data set
head(case0101)                 # the first 6 rows of the data set

######################################################################
# THE END
######################################################################
