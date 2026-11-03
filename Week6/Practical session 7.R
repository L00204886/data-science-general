# MTCARS lab practical 7 ---------------------------------
# Refer to notes on Blackboard for further info
# --------------------------------------------------------

# Copy the dataset into a data frame
cars <- mtcars
str(cars)










# Check for missing data
incomplete_data <- cars[!complete.cases(cars),]
incomplete_data

# Initial investigation of data variables
library(psych)

# Initial investigation
str(cars)

# VS is a categorical variable so needs to be converted to factor
# am is a categorical variable
# COnvert data
# First label = 0, second label = 1 etc
cars$vs <- factor(cars$vs, labels = c("V-shaped", "straight"))
cars$am <- factor(cars$am, labels = c("automatic", "manual"))

#summary(cars)

# summary data can be used to show general summary of data
#Descriptive statitics
summary(cars)

# vs has 18 v-shaped, 14 straight
# am has 19 automatic and 13 manual

# Examine the pairs of data
#windows(16,10)
options(repr.plot.width = 16, repr.plot.height = 10)
pairs.panels(cars,
             smooth = FALSE,      # If TRUE, draws loess smooths
             scale = FALSE,      # If TRUE, scales the correlation text font
             density = TRUE,     # If TRUE, adds density plots and histograms
             ellipses = FALSE,    # If TRUE, draws ellipses
             method = "spearman",# Correlation method (also "pearson" or "kendall")
             pch = 21,           # pch symbol
             lm = FALSE,         # If TRUE, plots linear fit rather than the LOESS (smoothed) fit
             cor = TRUE,         # If TRUE, reports correlations
             jiggle = FALSE,     # If TRUE, data points are jittered
             factor = 2,         # Jittering factor
             hist.col = 4,       # Histograms color
             stars = TRUE,       # If TRUE, adds significance level with stars
             ci = TRUE)          # If TRUE, adds confidence intervals




# examining 
# Does car weight have an effect on mpg?
# 2 vars
# wt = num (independent) 
# mpg = num (dependent) 

##Descriptive statistics
range(cars$mpg)
mean(beavers_data$mpg)
median(beavers_data$mpg)
var(beavers_data$mpg)


## Normality test
#1. Histogram
#H0
#H1
#windows(16,10)
options(repr.plot.width = 16, repr.plot.height = 10)

hist(beavers_data$temp,xlab='temp', ylab='count')



# Q2
attach(cars)


#str(cars)
#windows(20,10)
options(repr.plot.width = 20, repr.plot.height = 10)

par(mfrow = c(1, 2))

# this line represents normal distribution

qqnorm(wt,  main = "Normal Q-Q plot of weight data", 
            xlab = "weight (1000 lbs)",
            ylab =  "Frquency")
qqline(wt,col = "red")


qqnorm(cars$mpg, main = "Normal Q-Q plot of mpg data", 
                 xlab = "MPG",
                 ylab =  "Frquency")
qqline(mpg,col = "red")


# Check wt for normality
# We can see that the distribution is generally bell shaped
# which is typical of data that is normally distributed
#windows(20,10)
options(repr.plot.width = 20, repr.plot.height = 10)
# arrange plots in 1 rows and 2 column
par(mfrow = c(1, 2))

hist(cars$wt, col = "red", main = "distribution of car weight")
hist(cars$mpg, col = "red", main = "Distribution of car MPG")


# Formal test of normality
# provided through widely used Shapiro-Wilks test
normality_test <- shapiro.test(cars$wt)
normality_test
normality_test$p.value
# p-value tells us the chances that the sample comes 
# from a normal distribution 
# In this example, p-value is clearly more than 0.05 (0.09)
# so normally distributed

# Formal test of normality
# provided through widely used Shapiro-Wilks test
normality_test <- shapiro.test(cars$mpg)
normality_test$p.value
# p-value tells us the chances that the sample comes 
# from a normal distribution 
# In this example, p-value is clearly more than 0.05 (0.12)
# so normally distributed




# After consulting the chart, I am examining
# a dependent continuous parametric variable (mpg)
# with an independent continuous parametric variable (weight)
# so I use the Pearsons correlation  test

cor.test(cars$wt, cars$mpg, method = "pearson")
# results show that the pearsons correlation
# is -0.86.
# Since the p-value is below my alpha level (0.05), 
# I will reject the null hypothesis and accept the alternative hypothesis. 
# In other words, there is a significant (negative) correlation 
# between the weight and mpg of cars.

# -------------------------------------------------------------------
#examine whether there is a link between the Transmission  of cars and their Gross horsepower

# Transmission = independent variable 
# hp = dependent variable
# H0: 

# 
library("lattice")

attach(cars)
windows(16,10)
histogram(~hp | am, 
          data = cars, 
          main = "Horse power distribution by transmission type", 
          xlab = "Horsepower (bhp)", 
          ylab = "No of cars")
detach(cars)

# Add normality line 
# to the plot to evaluate normality
# for active period = no
windows(20,10)



# arrange plots in 1 rows and 2 column
par(mfrow = c(1, 2))
with(cars, {
  qqnorm(hp[am == "manual"], 
         main = "Manual transmission")
  qqline(hp[am == "manual"])
})

with(cars, {
  qqnorm(hp[am == "automatic"], 
         main = "Automatic transmission")
  qqline(hp[am == "automatic"])
})

tapply(hp, am, shapiro.test)
# >0.05 = normally distributed
# Automatic p-value = 0.5 = normally distributed
# Manual p-value = 0.00288 = not normally distributed
# One variable is not normally distributed

View(cars)
shapiro.test(cars$hp)

# p-value for hp = 0.04 = not normally distributed

# Summary
# Transmission = dependent categorical variable (y-axis) = not normally distributed
# horse power = independent continuous variable (x-axis) = not normally distributed
# running chi-squared test as the dependent variable is categorical. We check dependent
# variable as this is the most important check
# also refer to the web link to verify this choice

# depend

library(rstatix)
attach(cars)
wilcox.test(hp~am)





# -------------------------------------------------------------------
#examine whether there is a link between the horsepower of cars 
#and the type of gearbox fitted to them.

# Gearbox = independent variable 
# hp = dependent variable
# H0: 


cars <- mtcars 
str(cars)
range(cars$gear)

View(cars)

cars$gear <- factor(cars$gear)

#Check for normality
attach(cars)
windows(16,10)
library("lattice")
histogram(~hp | gear, 
          data = cars, 
          main = "Horse power distribution by number of gears", 
          xlab = "Horsepower (bhp)", 
          ylab = "No of cars")
detach(cars)

# Add normality line 
# to the plot to evaluate normality
# for active period = no
windows(20,10)
# arrange plots in 1 rows and 2 column
par(mfrow = c(1, 2))

tapply(hp, gear, shapiro.test)
# >0.05 = normally distributed




# Summary
# gear = independent categorical variable 
# horse power = dependent continuous variable (x-axis) = normally distributed
# 
# variable as this is the most important check
# also refer to the web link to verify this choice

# depend


attach(cars)
summary(aov(hp~gear,data=cars))
#kruskal.test(hp~gear)

library(rstatix)
cohens_d(cars, hp~gear)

# -------------------------------------------------------------------
#examine whether there is a link between shape of the engine 
#and the type of gearbox fitted to them.
#depedent : shape of the engine
#independent: type of gearbox fitted

cars <- mtcars 
library("lattice")
str(cars)
range(cars$gear)

View(cars)

cars$gear <- factor(cars$gear)
attach(cars)
windows(16,10)
histogram(~vs | gear, 
          data = cars, 
          main = "shape of the engine distribution by number of gears", 
          xlab = "Horsepower (bhp)", 
          ylab = "No of cars")
detach(cars)

# normality check
tapply(vs, gear, shapiro.test)

# >0.05 = normally distributed

shapiro.test(cars$vs)

# p-value for hp = 0.04 = not normally distributed
attach (cars)
chisq.test(vs, gear)
# p-value is above 0.05 (0.189) so this proves
# that the horsepower is not affected by the transmission





