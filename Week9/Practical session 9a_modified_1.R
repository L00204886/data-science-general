# Practical 9

# Q2
states <- as.data.frame(state.x77)
str(states)


# Renaming Life Exp and HS Grad variables as "Life_Exp" and "HS_Grad"

colnames(states)[colnames(states) == "Life Exp"] <- "Life_Exp"
colnames(states)[colnames(states) == "HS Grad"] <- "HS_Grad"

# Q3a
# Examine initial linearity between variables in the dataset

library(psych)
windows(20,10)

pairs.panels(states,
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



# Examine linearity in more detail using scatter plots

windows(20,12)
par(mfrow= c(4,2))

scatter.smooth(x = states$Population,
               y = states$Murder,
               xlab = "Population (,000)",
               ylab = "Murder %", main = "Correlation of murder ~ population")

scatter.smooth(x = states$Income ,
               y = states$Murder,
               xlab = "Income  (,000)",
               ylab = "Murder %", main = "Correlation of murder ~ Income ")


scatter.smooth(x = states$Illiteracy,
               y = states$Murder,
               main = "Correlation of Murder ~ Illiteracy",
               xlab = "Illiteracy %",
               ylab = "Murder %")

scatter.smooth(x = states$Life_Exp ,
               y = states$Murder,
               main = "Correlation of Murder ~ Life_Exp ",
               xlab = "Life_Exp ",
               ylab = "Murder %")

scatter.smooth(x = states$HS_Grad ,
               y = states$Murder,
               main = "Correlation of Murder ~ HS_Grad ",
               xlab = "HS_Grad ",
               ylab = "Murder %")

scatter.smooth(x = states$Frost,
               y = states$Murder,
               main = "Correlation of Murder ~ Frost",
               xlab = "Frost",
               ylab = "Murder %")

scatter.smooth(x = states$Area,
               y = states$Murder,
               main = "Correlation of Murder ~ Area",
               xlab = "Area",
               ylab = "Murder %")


# Examining correlation between murder and Independent variables


cor(states)

attach(states)
# Examining the other variables
paste("Correlation for Murder and Population: ", round(cor(Murder, Population),2))
paste("Correlation for Murder and Income: ", round(cor(Murder, Income),2))
paste("Correlation for Murder and Illiteracy: ", round(cor(Murder, Illiteracy),2))
paste("Correlation for Murder and Life Exp: ", round(cor(Murder, Life_Exp),2))
paste("Correlation for Murder and HS Grad: ", round(cor(Murder, HS_Grad),2))
paste("Correlation for Murder and Frost: ", round(cor(Murder, Frost),2))
paste("Correlation for Murder and Area: ", round(cor(Murder, Area),2))

# It appears that the variables 'income' and 'Area' have very low correlation with Murder. 
# if needed  we can remove it from the model( not mandatory). 


# Q3b
# Check for outliers


windows(20,10)
par(mfrow = c(4, 2)) # divide graph area in 3 rows by 2 columns
attach(states)

boxplot(Murder,
        main = "Murder") # box plot for 'murder'

boxplot(Income,
        main = "Income") # box plot for 'Income'

boxplot(Population,
        main = "Population") # box plot for 'Population'

boxplot(Illiteracy,
        main = "Illiteracy") # box plot for 'Illiteracy'


boxplot(Life_Exp,
        main = "Life Exp") # box plot for 'Life_Exp'


boxplot(HS_Grad,
        main = "Graduation") # box plot for 'HS Grad'


boxplot(Frost,
        main = "Frost") # box plot for 'Frost level'

boxplot(Area,
        main = "Area") # box plot for 'Area'



# Check : Population variable contains outliers.
# Use boxplot.stats() function to generate relevant outliers
outlier_values <- boxplot.stats(Population)$out # outlier values.
paste("Population outliers: ", paste(outlier_values, sep =", "))


# Remove population outliers
states <- subset(states,
                 states$Population != 21198
                 & states$Population != 11197
                 & states$Population != 18076
                 & states$Population != 11860
                 & states$Population != 12237)


# Check: Population variable contains outliers.
# Use boxplot.stats() function to generate relevant outliers#
outlier_values <- boxplot.stats(states$Population)$out # outlier values.
paste("Population outliers: ", paste(outlier_values, sep =", "))


# Remove population outliers
states <- subset(states,
                 states$Population != 9111
                 & states$Population != 10735)



# Check: Population variable contains outliers.
# Use boxplot.stats() function to generate relevant outliers#
outlier_values <- boxplot.stats(states$Population)$out # outlier values.
paste("Population outliers: ", paste(outlier_values, sep =", "))




### Check : Income variable contains outliers.
# Use boxplot.stats() function to generate relevant outliers
outlier_values <- boxplot.stats(Income)$out # outlier values.
paste("Income outliers: ", paste(outlier_values, sep =", "))

# Remove Income outliers
states <- subset(states,
                 states$Income != 6315)


# Check : Income variable contains outliers.
# Use boxplot.stats() function to generate relevant outliers#
outlier_values <- boxplot.stats(states$Income)$out # outlier values.
paste("Income outliers: ", paste(outlier_values, sep =", "))



# Check : Area variable contains outliers.

### Area variable contains outliers.
# Use boxplot.stats() function to generate relevant outliers#
outlier_values <- boxplot.stats(states$Area)$out # outlier values.
paste("Area outliers: ", paste(outlier_values, sep =", "))

#Remove Area outliers
#states <- subset(states, states$Area != 156361 & states$Area != 145587 & states$Area != 262134)

# Use boxplot.stats() function to generate relevant outliers#
#outlier_values <- boxplot.stats(states$Area)$out # outlier values.
#paste("Area outliers: ", paste(outlier_values, sep =", "))



# Q3c
# Check for normality






# Skewness function to examine normality
# install.packages("e1071")
library(e1071)
windows(30,20)
par(mfrow = c(4,2)) # divide graph area into 1 row x 2 cols

# skewness of < -1 or > 1 = highly skewed
# -1 to -0.5 and 0.5 to 1 = moderately skewed
# Skewness of -0.5 to 0.5 = approx symetrical


plot(density(states$Murder),
     main = "Density plot : Murder",
     ylab = "Frequency", xlab = "Murder",
     sub = paste("Skewness : ", round(e1071::skewness(states$Murder), 2)))
     polygon(density(states$Murder), col = "red")


plot(density(states$Population),
     main = "Density plot : Population",
     ylab = "Frequency", xlab = "Population",
     sub = paste("Skewness : ", round(e1071::skewness(states$Population), 2)))
     polygon(density(states$Population), col = "red")

plot(density(states$Income),
      main = "Density plot : Income",
      ylab = "Frequency", xlab = "Income",
      sub = paste("Skewness : ", round(e1071::skewness(states$Income), 2)))
      polygon(density(states$Income), col = "red")
     
     
plot(density(states$Illiteracy),
     main = "Density plot : Illiteracy",
     ylab = "Frequency", xlab = "Illiteracy",
     sub = paste("Skewness : ", round(e1071::skewness(states$Illiteracy), 2)))
     polygon(density(states$Illiteracy), col = "red")
     
     
plot(density(states$Life_Exp),
      main = "Density plot : Life_Exp",
      ylab = "Frequency", xlab = "Life_Exp",
      sub = paste("Skewness : ", round(e1071::skewness(states$Life_Exp), 2)))
      polygon(density(states$Life_Exp), col = "red")
     

plot(density(states$HS_Grad),
     main = "Density plot : HS grade",
     ylab = "Frequency", xlab = "HS grade",
     sub = paste("Skewness : ", round(e1071::skewness(states$HS_Grad), 2)))
     polygon(density(states$HS_Grad), col = "red")

     
plot(density(states$Area),
     main = "Density plot : Area",
     ylab = "Frequency", xlab = "Area",
     sub = paste("Skewness : ", round(e1071::skewness(states$Area), 2)))
     polygon(density(states$Area), col = "red")


plot(density(states$Frost),
     main = "Density plot : Frost",
     ylab = "Frequency", xlab = "Frost",
     sub = paste("Skewness : ", round(e1071::skewness(states$Frost), 2)))
     polygon(density(states$Frost), col = "red")



# Minimal skewness = -0.11 - slightly skewed to the left. 
# NB a skewness value <-1 or >1 = highly skewed. 
# Skewness -1 to -.05 and 0.5 to 1 = moderately skewed. 
# And skewness -0.5 to 0.5 = approx symetric.

paste("Skewness for murder : ", round(e1071::skewness(states$Murder), 2))
paste("Skewness for population : ", round(e1071::skewness(states$Population), 2))
paste("Skewness for Income : ", round(e1071::skewness(states$Income), 2))
paste("Skewness for illiteracy : ", round(e1071::skewness(states$Illiteracy), 2))
paste("Skewness for income : ", round(e1071::skewness(states$Life_Exp), 2))
paste("Skewness for HS grad : ", round(e1071::skewness(states$HS_Grad), 2))
paste("Skewness for Area : ", round(e1071::skewness(states$Area), 2))
paste("Skewness for frost : ", round(e1071::skewness(states$Frost), 2))


     
# Population = .74 => moderatly skewed
# Illiteracy = 0.8 => moderatly skewed
# all other variables seem okay


# It seems that population must be converted
# Data is visually skewed to the right
windows(16,10)
par(mfrow=c(1,2))


#Check linearity using histogram
hist(states$Population)
hist(states$Illiteracy)



# Check normality of all variables using normality test
shapiro.test(states$Murder)
shapiro.test(states$Population) 
shapiro.test(states$Income)
shapiro.test(states$Illiteracy)
shapiro.test(states$Life_Exp) 
shapiro.test(states$HS_Grad)
shapiro.test(states$Area)
shapiro.test(states$Frost)

# If p-value < 0.05 then variable is not normally distributed

# Murder is normally distributed (p-value = 0.052)
# population is not normally distributed (p-value = .008)
# Income is normally distributed (p-value = 0.414)
# Illiteracy is not normally distributed (p-value = 0.00014)
# Life_Exp is normally distributed (p-value =  0.312)
# HS_grad is not normally distributed (p-value = 0.019)
# Area is normally distributed (p-value = 0.187)
# Frost is normally distributed (p-value = 0.1061)


# create an MLR model

model_1 <- lm( Murder ~ 
                 Population + 
                 Income +
                 Illiteracy + 
                 Life_Exp + 
                 HS_Grad +
                 Area+
                 Frost, 
               data= states)


summary(model_1)




#Population, Income, Illiteracy, HS_Grad, Area and Frost have p-value >.05


## Normalise variables
# If p-value < 0.05 then variable is not normally distributed
# Murder is normally distributed (p-value = 0.072)
# population is not normally distributed (p-value = 2.753e-06)
# Income is normally distributed (p-value = 0.1871)
# Illiteracy is not normally distributed (p-value = 0.000159)
# Life_Exp is normally distributed (p-value =  0.3618)
# HS_grad is not normally distributed (p-value = 0.04065)
# Area is normally distributed (p-value = 0.1637)
# Frost is normally distributed (p-value = 0.1153)

# Need to transform illiteracy, HS_grad and populaiton
attach(states)
library(MASS)
View(states)
box_cox_transform <- boxcox(Murder~Population)
box_cox_transform
windows(20,10)
lamda <-box_cox_transform$x[which.max(box_cox_transform$y)]
lamda
normalised_population <-(Murder^lamda-1)/lamda
normalised_population
hist(normalised_population)
shapiro.test(normalised_population)

##Modify the variable Population
states$Population_new <- normalised_population
shapiro.test(states$Population_new)

View(states)

# Need to transform illiteracy
attach(states)
box_cox_transform <- boxcox(Murder~Illiteracy)
windows(20,10)
lamda <-box_cox_transform$x[which.max(box_cox_transform$y)]
lamda
normalised_illiteracy <-(Murder^lamda-1)/lamda
normalised_illiteracy
hist(normalised_illiteracy)
shapiro.test(normalised_illiteracy)

##Modify the variable Population
states$Illiteracy_new <- normalised_illiteracy
shapiro.test(states$Illiteracy_new)


# Need to transform HS_grad 
attach(states)
box_cox_transform <- boxcox(Murder ~ HS_Grad)
box_cox_transform
windows(20,10)
lamda <-box_cox_transform$x[which.max(box_cox_transform$y)]
lamda
normalised_HS_grad <-(Murder^lamda-1)/lamda
normalised_HS_grad
hist(normalised_HS_grad)
shapiro.test(normalised_HS_grad)

##Modify the variable Population
states$HS_Grad_new <- normalised_HS_grad
shapiro.test(states$HS_Grad_new)



# check multicollinearity
cor(states)
#HS_Grad_new has high correlation to Illiteracy_new
str(states)
attach(states)
model_2 <- lm( Murder ~ 
                 Population_new + 
                 Income +
                 Illiteracy_new + 
                 Life_Exp + 
                 HS_Grad_new +
                 Area+
                 Frost, 
               data= states)


summary(model_2)

#Income, Life_Exp, Area and Frost have p-value >.05

attach(states)

model_3 <- lm( Murder ~ 
              Population_new + 
              Illiteracy_new +
                HS_Grad_new, 
              data=states)
             

model_3
summary(model_3)

AIC(model_1)
AIC(model_2)
AIC(model_3)
BIC(model_1)
BIC(model_2)
BIC(model_3)


##residuals normally distributed
#H0: Residuals are normally distributed
shapiro.test(residuals(model_3))

##residuals diffrent from zero
#H0: Mean of residuals equal to zero
t.test(residuals(model_3),mu=0) 


# randomness of residuals (autocorrelation) -- Durbin-Watson test
#install.packages("lmtest")
library(lmtest)
dwtest(model_3)

#Check for multi_collinearity
library(faraway)
v1 <-vif(model_3)
v1

