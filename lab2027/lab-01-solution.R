######################################################################
# STAT 7000 Experimental Statistics I
# Lab 1 - Introduction to R Programming
# Solutions to exercises
######################################################################

######################################################################
# Question 1
######################################################################

day  = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
temp = c(52, 48, 61, 65, 58, 44, 50)

# (a) convert to Celsius
celsius = (temp - 32) * 5 / 9
round(celsius, 1)

# (b) mean, standard deviation, minimum, maximum (Fahrenheit)
mean(temp)
sd(temp)
min(temp)
max(temp)

# (c) days with high temperature above 55 F
day[temp > 55]
sum(temp > 55)

# (d) correct the temperature on Saturday
temp[6] = 46
mean(temp)

######################################################################
# Question 2
######################################################################

height = c(64, 70, NA, 68, 72, 66, 61, 69, 75, 67)

# (a) convert to centimeters
round(height * 2.54, 1)

# (b) number of students and number of missing values
length(height)
sum(is.na(height))

# (c) mean, standard deviation, maximum, ignoring the missing value
mean(height, na.rm = TRUE)
sd(height, na.rm = TRUE)
max(height, na.rm = TRUE)

# (d) students taller than 68 inches
sum(height > 68, na.rm = TRUE)
height[height > 68]                     # NA appears, since NA > 68 is NA
height[!is.na(height) & height > 68]    # remove NA

# (e) replace the missing value and recalculate the mean
height[3] = 71
mean(height)

######################################################################
# THE END
######################################################################
