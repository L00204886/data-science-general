# Practical 6 --------------------------------------------------------
# Refer to notes on Blackboard
# --------------------------------------------------------------------


# Using statistical methods to examine
# the relationships between variables of interest

?beavers
str(beaver1)
View(beaver1)


# The beaver dataset contains data on body temp of 4 beavers
# every 10 mins over a day for demo purposes 
# We want to examine the difference in average body temp
# during periods of activity to evaluate whether
# body temperature is affected by activity


# H0: Body temperate is not affected by activity
# H1: Body temperature is affected by activity

# I'm copying the data to a data frame
# This is not a necessary step
beavers_data <- beaver1
beavers_data
str(beavers_data)
View(beavers_data)

# First we need to ensure that data is in correct format
# Activ should be a factor
# Temp is numerical
# eg 0 = no, 1 = yes
beavers_data$activ <- factor(beavers_data$activ, labels = c("no", "yes"))
beavers_data
str(beavers_data)


##Descriptive statistics
range(beavers_data$temp)
mean(beavers_data$temp)
median(beavers_data$temp)
var(beavers_data$temp)


## Normality test
#1. Histogram
#H0
#H1
#windows(16,10)
options(repr.plot.width = 16, repr.plot.height = 10)
hist(beavers_data$temp,xlab='temp', ylab='count')


# We can split the activity data into 2 subsets
# and then use the histogram() function

# The histogram uses a 1 sided formula, so we
# dont specify anything on left side of ~
# and on right side we specify which variable is in the histogram
# ie temp.
# After the vertical line we show the factor by which the data
# is split ie "activ"
library("lattice")
attach(beavers_data)
#windows(20,10)
options(repr.plot.width = 20, repr.plot.height = 10)
histogram(~temp | activ, 
          data = beavers_data, 
          main = "Distribution of beaver activity data", 
          xlab = "Temperature (degrees)", 
          ylab = "Activity %")
detach(beavers_data)


#dev.off()
# Lets look at the correlation between both of these variables
# to evaluate the strength of the relationship
# and whether it is negative or positive

install.packages("psych")
library(psych)

# Using the default pairs() option first
# to examine correlations between variables
#windows(16,10)
options(repr.plot.width = 16, repr.plot.height = 10)
plot(beavers_data)
pairs(beavers_data, labels = colnames(beavers_data),
      main = "Beavers dataset correlation plot")


# Seems there could be a positive correlation between 
# temp and activ
#More detailed correlation analysis using pairs.panels
#windows(16,10)
options(repr.plot.width = 16, repr.plot.height = 10)
pairs.panels(beavers_data,
             smooth = TRUE,      # If TRUE, draws less smooths
             scale = FALSE,      # If TRUE, scales the correlation text font
             density = TRUE,     # If TRUE, adds density plots and histograms
             ellipses = TRUE,    # If TRUE, draws ellipses
             method = "spearman",# Correlation method (also "pearson" or "kendall")
             pch = 21,           # pch symbol
             lm = FALSE,         # If TRUE, plots linear fit rather than the smoothed fit
             cor = TRUE,         # If TRUE, reports correlations
             jiggle = FALSE,     # If TRUE, data points are jittered
             factor = 2,         # Jittering factor
             hist.col = 4,       # Histograms color
             stars = TRUE,       # If TRUE, adds significance level with stars
             ci = TRUE)          # If TRUE, adds confidence intervals

# Before carrying any analysis, summarise the 
# medians and interquartile range by group.
# 

# summary data can be used to show this as well
# Shows the temperature details for no and yes answers
#IQR

tapply(temp, activ, summary)



# ----------------------------------------------------------------
# Selecting the appropriate test
# ----------------------------------------------------------------
# We need to make sure whether the data is normally distributed or not

# Quantile-quantile plot allows us to check if the
# data is distributed normally
# Compare the quantiles of both samples 
# We use square brackets to select the cases we want


##Q-Q plot
attach(beavers_data)
#windows(16,10)
options(repr.plot.width = 16, repr.plot.height = 10)
qqnorm(temp)
# this line represents normal distribution
qqline(temp, col = "red")


# arrange plots in 1 rows and 2 column
#windows(16,10)
options(repr.plot.width = 16, repr.plot.height = 10)
par(mfrow = c(1, 2))

with(beavers_data, {
  qqnorm(temp[activ == "yes"], 
         main = "Beavers active data")
  qqline(temp[activ == "yes"])
})

with(beavers_data, {
  qqnorm(temp[activ == "no"], 
         main = "Beavers inactive data")
  qqline(temp[activ == "no"])
})



# Formal test of normality
# provided through widely used Shapiro-Wilks test
normality_test <- shapiro.test(beavers_data$temp)
normality_test$p.value
# p-value tells us the chances that the sample comes 
# from a normal distribution 
# In this example, p-value is clearly lower than 0.05
# so not normally distributed


Norm1<-beavers_data %>% group_by(activ) %>% summarise(shapiro.test(temp)$p.value)
t(Norm1)
Norm2<-beavers_data %>% group_by(activ) %>% summarise(Sample=n(),
                                               Mean = round(mean(temp),1), 
                                               Median = round(median(temp),1), 
                                               Skewness=round(skew(temp),2),
                                               p_value= shapiro.test(temp)$p.value,
                                               Normally_distributed=ifelse(shapiro.test
                                                        (temp)$p.value>0.05,"Yes","No"))
t(Norm2)

# We can check the normality in each variable
# using the tapply() function instead

tapply(temp, activ, shapiro.test)
#or
#with(beavers_data, tapply(temp, activ, shapiro.test))



# a dependent continuous variable (temp)
# with an independent categorical variable (activity)
# so I use the Mann-Whitney test
# this is also known as the "wilcox test" in R
# Format = wilcox.test(dependent~independent)
wilcox.test(temp~activ)

# p-value is < 0.05 so we reject H0 and conclude that 
# beaver body temperature is affected by activity (p = .0001199)
