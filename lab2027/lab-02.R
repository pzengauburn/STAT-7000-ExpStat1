######################################################################
# STAT 7000 Experimental Statistics I
# Lab 2 - Working with Data Frames
# R codes used in the lab handout, run line by line:
#   Ctrl+Enter (RStudio, Windows), Cmd+Return (Mac), Ctrl+R (R GUI, Windows)
######################################################################

######################################################################
# 1. Data frames
######################################################################

# create a data frame from vectors
name  = c("aa", "bb", "cc", "dd", "ee", "ff", "gg")
sex   = c("M", "F", "F", "M", "F", "M", "F")
exam1 = c(43, 67, 83, 57, 74, 52, 80)
exam2 = c(70, 93, 90, 76, 48, 82, 89)
exam3 = c(81, 95, 50, 92, 67, 92, 75)
grades = data.frame(name, sex, exam1, exam2, exam3)

# check the contents of a data frame
grades          # display the whole data frame
head(grades)    # the first 6 rows
tail(grades)    # the last 6 rows
str(grades)     # structure: number of rows, type of each variable
dim(grades)     # number of rows and columns
nrow(grades)    # number of rows (observations)
ncol(grades)    # number of columns (variables)
names(grades)   # names of variables
# View(grades)  # open a spreadsheet-like viewer

# index a data frame
grades$exam1                   # one variable, as a vector
grades[2, 3]                   # 2nd row, 3rd column
grades[2, ]                    # the 2nd row
grades[, 3]                    # the 3rd column
grades[1:3, c("name", "exam1")]  # a subset of rows and columns

grades[grades$sex == "M", ]    # all male students
grades[grades$exam1 > 70, ]    # all students with exam1 > 70
mean(grades$exam1)             # = 65.14286

# add new variables
grades$total = grades$exam1 + grades$exam2 + grades$exam3
grades$pass  = ifelse(grades$total >= 210, "yes", "no")
grades

# sort a data frame
grades[order(grades$total), ]                     # increasing order
grades[order(grades$total, decreasing = TRUE), ]  # decreasing order
grades[order(grades$sex, grades$exam1), ]         # by sex, then exam1

######################################################################
# 2. Reading data from a csv file
######################################################################

datapath = "http://www.auburn.edu/~zengpen/teaching/STAT-7000/datasets/"
blood = read.csv(paste0(datapath, "blood-pressure.csv"))
str(blood)
head(blood)

# blood = read.csv("blood-pressure.csv")  # file in working directory
# getwd()                                 # show working directory

# summary statistics
summary(blood)             # summary of every variable
summary(blood$systolic)    # summary of one variable
mean(blood$systolic)       # = 121.2727
sd(blood$systolic)         # = 14.28346

# new variables
blood$ave  = (blood$systolic + blood$diastolic) / 2
blood$high = ifelse(blood$systolic >= 140 | blood$diastolic >= 90, "yes", "no")
blood[blood$high == "yes", ]       # patients with high blood pressure

# sort: systolic increasing; for ties, diastolic decreasing
blood[order(blood$systolic, -blood$diastolic), ]

######################################################################
# 3. Example: NHANES body measures
######################################################################

body = read.csv(paste0(datapath, "bodymeasure.csv"))
dim(body)                  # 9759 rows and 17 columns
names(body)

# boys aged 2 to 5 (inclusive)
boys = body[body$gender == "M" & body$age >= 2 & body$age <= 5, ]
nrow(boys)                          # = 468
mean(boys$height)                   # NA, because of missing values
sum(is.na(boys$height))             # = 10 missing heights
mean(boys$height, na.rm = TRUE)     # = 102.0448
mean(boys$weight, na.rm = TRUE)     # = 17.59052

# girls aged 10 to 15 (inclusive) and not taller than 150 cm
girls = subset(body, gender == "F" & age >= 10 & age <= 15 & height <= 150)
nrow(girls)                         # = 136
mean(girls$height)                  # = 142.539
mean(girls$weight)                  # = 39.65

# compare: [ ] keeps rows where the condition is NA (as rows of NA)
girls2 = body[body$gender == "F" & body$age >= 10 & body$age <= 15 &
              body$height <= 150, ]
nrow(girls2)                        # = 139, includes 3 rows of NA

######################################################################
# 4. Data sets in the Sleuth3 package
######################################################################

library(Sleuth3)               # load the package
?case0101                      # description of the data set
str(case0101)                  # 47 observations and 2 variables
summary(case0101)

intrinsic = subset(case0101, Treatment == "Intrinsic")
nrow(intrinsic)                # = 24
mean(intrinsic$Score)          # = 19.88333
# data(package = "Sleuth3")    # list all data sets in the package

######################################################################
# THE END
######################################################################
