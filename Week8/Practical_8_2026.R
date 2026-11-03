# Insurance dataset 
# Load the dataset into a data frame first
# refer to notes on Blackboard for discusisons on 
# dummy variables and how they are generated

insurance_data <- read.csv("Week8/insurance.csv", na = "")
View(insurance)
str(insurance_data)

# several variables need to be converted
# sex - male = 0, female = 1
# Smoker - yes = 1, no = 0
# Region contains 4 categories
# N = 4, so we need n-1 indicator variables
# = 3 indicator variables
# Code variables in alphabetical order
head(insurance_data$region, 15)

# Convert variables as described above

attach(insurance_data)

insurance_data$sex <- factor(sex,
                             levels = c("male", "female"), 
                             ordered = FALSE)

insurance_data$smoker <- factor(smoker, 
                                levels = c("yes", "no"), 
                                ordered = FALSE)

insurance_data$region <- factor(region,  
                                levels = c("northeast", "northwest", "southeast", "southwest"), 
                                ordered = FALSE)

str(insurance_data)

# View the split of categorical variables within the data frame
# to examine balance
table(insurance_data$sex)
table(insurance_data$smoker)
table(insurance_data$region)


# Initial investigation of data variables
# and their correlations
# Be careful of your interpretation of this chart
#windows(20,10)
options(repr.plot.width = 20, repr.plot.height = 10)
pairs(insurance_data)
#install.packages("psych")
library(psych)

# Seems there could be a positive correlation between 
# smoker and charges, perhaps charges and age
# and BMI and charges
pairs.panels(insurance_data,
             smooth = FALSE,      # If TRUE, draws loess smooths
             scale = FALSE,      # If TRUE, scales the correlation text font
             density = TRUE,     # If TRUE, adds density plots and histograms
             ellipses = FALSE,    # If TRUE, draws ellipses
             method = "pearson",# Correlation method (also "pearson" or "kendall")
             pch = 21,           # pch symbol
             lm = FALSE,         # If TRUE, plots linear fit rather than the LOESS (smoothed) fit
             cor = TRUE,         # If TRUE, reports correlations
             jiggle = FALSE,     # If TRUE, data points are jittered
             factor = 2,         # Jittering factor
             hist.col = 4,       # Histograms color
             stars = TRUE,       # If TRUE, adds significance level with stars
             ci = TRUE)          # If TRUE, adds confidence intervals

# if we build the model now, R will automatically split the
# factor variables
# Alternatively we will control this process

# in linear regression, model represented by:
# y = b0 + B1x1 + B2x2 + B3x3..... + e
# where y = insurance charges
# x1 = age of the person
# x2  sex of the person
# x3 = bmi of the person
# x4 = children
# x5 = smoker
# x6 = region
# It is clear that x1, and x3 are continuous and x2, x4, x5, x6 are categorical
# therefore we need to create dummy variables for the categorical
# variables
# Eg for the smoker variable x5
# x5 = 1 if person is smoker
# x5 = 0 if person is non-smoker




# Examine linearity in more detail using scatter plots

#windows(20,12)
options(repr.plot.width = 20, repr.plot.height = 12)
par(mfrow= c(3,2))
str(insurance_data)
scatter.smooth(x = insurance_data$age ,
               y = insurance_data$charges,
               xlab = "Age(years)",
               ylab = "Insurance amount", main = "Correlation of Insurance Amount ~ Age")

scatter.smooth(x = insurance_data$sex ,
               y = insurance_data$charges,
               xlab = "Gender",
               ylab = "Insurance amount", main = "Correlation of Insurance Amount ~ Gender")


scatter.smooth(x = insurance_data$bmi ,
               y = insurance_data$charges,
               xlab = "BMI",
               ylab = "Insurance amount", main = "Correlation of Insurance Amount ~ BMI")


scatter.smooth(x = insurance_data$children ,
               y = insurance_data$charges,
               xlab = "Number of children",
               ylab = "Insurance amount", main = "Correlation of Insurance Amount ~ Number of children")


scatter.smooth(x = insurance_data$smoker ,
               y = insurance_data$charges,
               xlab = "smoker",
               ylab = "Insurance amount", main = "Correlation of Insurance Amount ~ smoker")


scatter.smooth(x = insurance_data$region ,
               y = insurance_data$charges,
               xlab = "smoker",
               ylab = "Insurance amount", main = "Correlation of Insurance Amount ~ smoker")




# Examining correlation between murder and Independent variables


#cor(insurance_data)

attach(insurance_data)
str(insurance_data)
# Examining the other variables
paste("Correlation for Charges and Age: ", round(cor(charges, age),2))
paste("Correlation for Charges and BMI: ", round(cor(charges, bmi),2))




# Check for outliers


#windows(20,10)
options(repr.plot.width = 20, repr.plot.height = 10)
par(mfrow = c(1, 3)) 
attach(insurance_data)

boxplot(charges,
        main = "Charges") 

boxplot(age,
        main = "Age") 

boxplot(bmi,
        main = "bmi") 




# Skewness function to examine normality
# install.packages("e1071")
library(e1071)
##windows(30,20)
options(repr.plot.width = 30, repr.plot.height = 10)
par(mfrow = c(1,3)) 

# skewness of < -1 or > 1 = highly skewed
# -1 to -0.5 and 0.5 to 1 = moderately skewed
# Skewness of -0.5 to 0.5 = approx symetrical


plot(density(insurance_data$charges),
     main = "Density plot : charges",
     ylab = "Amount", xlab = "Charges",
     sub = paste("Skewness : ", round(e1071::skewness(insurance_data$charges), 2)))
polygon(density(insurance_data$charges), col = "red")


plot(density(insurance_data$age),
     main = "Density plot : Population",
     ylab = "Frequency", xlab = "Population",
     sub = paste("Skewness : ", round(e1071::skewness(insurance_data$age), 2)))
polygon(density(insurance_data$age), col = "red")

plot(density(insurance_data$bmi),
     main = "Density plot : Income",
     ylab = "Frequency", xlab = "Income",
     sub = paste("Skewness : ", round(e1071::skewness(insurance_data$bmi), 2)))
polygon(density(insurance_data$bmi), col = "red")




# NB a skewness value <-1 or >1 = highly skewed. 
# Skewness -1 to -.05 and 0.5 to 1 = moderately skewed. 
# And skewness -0.5 to 0.5 = approx symetric.

paste("Skewness for Charges : ", round(e1071::skewness(insurance_data$charges), 2))
paste("Skewness for age : ", round(e1071::skewness(insurance_data$age), 2))
paste("Skewness for bmi : ", round(e1071::skewness(insurance_data$bmi), 2))

# Check normality of all variables using normality test
library(dplyr)
shapiro.test(insurance_data$charges)
shapiro.test(insurance_data$age) 
shapiro.test(insurance_data$bmi)
t(insurance_data %>% group_by(sex) %>% summarise( "Normally distributed"=ifelse(shapiro.test(charges)$p.value>0.05,"Yes","No"),
                                                "p-value"=shapiro.test(charges)$p.value))


# Initial build of th MLR model
# Dummy varaibles created automatically by R


attach(insurance_data)
model_1 <- lm(charges ~ 
              age + 
              sex + 
              bmi + 
              children + 
              smoker + 
              region, 
            data = insurance_data)

model_1
summary(model_1)

saveRDS(model_1, "./mode1_1.rds")
model_2 <- lm(charges ~ 
              age + 
              bmi + 
              children + 
              smoker, 
            data = insurance_data)

model_2
summary(model_2)
saveRDS(model_2, "./model_2.rds")
#readRDS(model_1,"./model_2.rds")

# AIC and BIC
paste('AIC of First model', AIC(model_1))
paste('AIC of second model',AIC(model_2))

paste('BIC of First model',BIC(model_1))



##use format %f, %e, %g or %a for numeric objects

sprintf('BIC of second model %f', BIC(model_2))






#****************************************************************************************************************
#**************************************************************************************************************
#train -test split for data
# sample chooses a random sample
# from 1:all records from cars, 80% of rows

set.seed(1)
nrow(insurance_data)

no_of_records <- sample(1:nrow(insurance_data), 0.8 * nrow (insurance_data))

str(no_of_records)


# model training data
training_data <-   insurance_data[ no_of_records,]
training_data
nrow(training_data)

# test data
testing_data <- insurance_data[-no_of_records,]
testing_data
nrow(testing_data)

# Build the model on training data
mlr_model_1 <- lm( charges ~ 
                  age + 
                  bmi + 
                  children + 
                  smoker, 
                  data = training_data)

mlr_model_1
summary(mlr_model_1)

# charges~
# 

# predict charges from testing data
charges_predicted <- predict( mlr_model_1 , testing_data )

charges_predicted




# make actuals_predicteds dataframe
actuals_preds <- data.frame (cbind 
                             (actuals = testing_data$charges,
                               predicted = charges_predicted))


actuals_preds
head(actuals_preds)

#correlation_accuracy
#attach(actuals_preds)
correlation_accuracy <- cor (actuals_preds$actuals,actuals_preds$predicted)
correlation_accuracy

correlation_accuracy_1 <- cor (actuals_preds)
correlation_accuracy_1



# MAPE -- Mean Absolute Percentage Error
attach(actuals_preds)
mape <- mean(abs(predicted - actuals ) / actuals )
mape

# save a model
saveRDS(mlr_model_1, "./cars_model.rds")



## you can create mlr_model_2 for 70:30 split

