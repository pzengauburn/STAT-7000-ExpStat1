######################################################################
# STAT 7000 Experimental Statistics I
# Lab 2 - Working with Data Frames
# Solutions to exercises
######################################################################

######################################################################
# Question 1
######################################################################

# (a) create data frame
state      = c("Alabama", "Florida", "Georgia", "Mississippi")
capital    = c("Montgomery", "Tallahassee", "Atlanta", "Jackson")
population = c(5024279, 21538187, 10711908, 2961279)
year       = c(1819, 1845, 1788, 1817)
states = data.frame(state, capital, population, year)
states

# (b) sort according to population in descending order
states[order(states$population, decreasing = TRUE), ]

# (c) sort according to year in ascending order
states[order(states$year), ]

# (d) states with population more than 5 million
states[states$population > 5000000, ]

######################################################################
# Question 2
######################################################################

# (a) create data frame
datapath = "http://www.auburn.edu/~zengpen/teaching/STAT-7000/datasets/"
children = read.csv(paste0(datapath, "children.csv"))
str(children)

# (b) number of observations and variables
dim(children)

# (c) sort according to sex, height, weight in ascending order
children[order(children$sex, children$height, children$weight), ]

# (d) mean and standard deviation of height and weight
mean(children$height)
sd(children$height)
mean(children$weight)
sd(children$weight)

# (e) define new variable bmi
children$bmi = (children$weight * 703) / (children$height * children$height)
children$bmi[1:10]

# (f) five observations with the smallest bmi
children[order(children$bmi), ][1:5, ]

# (g) mean and standard deviation of bmi
mean(children$bmi)
sd(children$bmi)

# (h) define new variable dummy
children$dummy = ifelse(children$sex == "male", 1, 0)
sum(children$dummy)          # number of boys

# (i) create a new data frame for girls
girls = children[children$sex == "female", ]
nrow(girls)

# (j) mean and standard deviation of height, weight, and bmi of girls
mean(girls$height)
sd(girls$height)
mean(girls$weight)
sd(girls$weight)
mean(girls$bmi)
sd(girls$bmi)

######################################################################
# Question 3
######################################################################

# (a) load the package and check the data set
library(Sleuth3)
?case0101
dim(case0101)

# (b) number of writers in each group
sum(case0101$Treatment == "Intrinsic")
sum(case0101$Treatment == "Extrinsic")

# (c) mean and standard deviation of scores for each group
intrinsic = subset(case0101, Treatment == "Intrinsic")
extrinsic = subset(case0101, Treatment == "Extrinsic")
mean(intrinsic$Score)
sd(intrinsic$Score)
mean(extrinsic$Score)
sd(extrinsic$Score)

# (d) difference between the two group means
mean(intrinsic$Score) - mean(extrinsic$Score)

# (e) three writers with the highest scores
case0101[order(case0101$Score, decreasing = TRUE), ][1:3, ]

######################################################################
# THE END
######################################################################
