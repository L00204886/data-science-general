install.packages("rlang")
install.packages("ggplot2")



library(readxl)
DF <- read_excel("~/Documents/ATU/datascience/data-science-general/Week6/W6_Dataset_2026.xlsx", 
                          sheet = "IQ")
View(DF)



# apply the three checks, followed with test
# 1: histogram is bell-shaped

library(psych) # required for skew()
library(dplyr)
library(rstatix)

library(ggplot2)




range(DF$IQ) #determining the spread of the data

hist(DF$IQ)
#windows(20,10)
options(repr.plot.width = 20, repr.plot.height = 10)
ggplot(DF,aes(x=IQ))+
       geom_histogram(breaks=seq(70,140,10))+
      theme_bw()+
      labs(x = "IQ score", y = "Frequency")+
      scale_y_continuous(breaks=seq(0,20,2))+
      scale_x_continuous(breaks=seq(70,140,10))+
      theme(text = element_text(size=15))


# H0: data is normally distributed
# H1: data is not normally distributed

Norm<-shapiro.test(DF$IQ)
Norm

# data is normally distributed, we failed to 


# go with t-test as its normally distributed

#one sample t-test
(result<-t.test(DF$IQ,mu=50)) #2-tailed test
# by assigning output to 'result', it is possible to select attributes of the output. E.g.,
(result$conf.int)



t.test(DF$IQ,mu=50,alternative = "less") #left-tailed test

t.test(DF$IQ,mu=50,alternative = "greater") #right-tailed test

#if the single measurement is not normally distributed

wilcox_test(DF,IQ~1,mu=50,conf.level = 0.95,detailed=T)
?wilcox.test




################################################# OPEN NEW SCRIPT################


library(readxl)
DF <- read_excel("~/Documents/ATU/datascience/data-science-general/Week6/W6_Dataset_2026.xlsx", 
                          sheet = "Brakes")
View(DF)
str (DF)

# apply the three checks, followed with test
# 1: histogram is bell-shaped

library(psych) # required for skew()
library(dplyr)
library(rstatix)
library(ggplot2)
library(magrittr)

range(DF$Diameter) #determining the spread of the data
ggplot(DF,aes(x=Diameter))+geom_histogram()+theme_bw()

ggplot(DF,aes(x=Diameter))+
  geom_histogram(breaks=seq(321.95,322.05,.010))+
  theme_bw()+
  labs(x = "Diameter score", y = "Frequency")+
  scale_y_continuous(breaks=seq(0,60,10))



Norm<-shapiro.test(DF$Diameter)
Norm
#one sample t-test
(result<-t.test(DF$Diameter,mu=322)) #2-tailed test
result$p.value
result$conf.int 


#one sample t-test
(result<-t.test(DF$Diameter,mu=322, alternative = "less")) #2-tailed test
result$p.value
result$conf.int 

#one sample t-test
(result<-t.test(DF$Diameter,mu=322, alternative = "greater")) #2-tailed test
result$p.value
result$conf.int 











########################## OPEN NEW SCRIPT
# Import Independent t-test
library(readxl)
Indep <- read_excel("~/Documents/ATU/datascience/data-science-general/Week6/W6_Dataset_2026.xlsx", 
                              sheet = "Independent t-test")
View(Indep)
str(Indep)
# properties
is.factor(Indep$Group) # returns FALSE
Indep$Group<-factor(Indep$Group,levels=c("Placebo","Caffeine")) # set as factor and specify order of levels
is.numeric(Indep$Score) # returns TRUE

# explore the data
#windows(20,10)
options(repr.plot.width = 20, repr.plot.height = 10)

##Normality
hist(Indep$Score)
# normality
Norm<-shapiro.test(Indep$Score)
Norm

##pipe operator (%>%) in R is used to chain together a sequence of operations,
##making the code more readable and concise
library(dplyr)
Norm1<-Indep %>% group_by(Group) %>% 
        summarise(shapiro.test(Score)$p.value)
t(Norm1)





Norm2<-Indep %>% group_by(Group) %>% 
      summarise(Sample=n(),
      Mean = round(mean(Score),1), 
      Median = round(median(Score),1), 
      p_value= shapiro.test(Score)$p.value,
      Normally_distributed=ifelse
      (shapiro.test(Score)$p.value>0.05,"Yes","No"))
t(Norm2)

# explore the data
#windows(20,10)
options(repr.plot.width = 20, repr.plot.height = 10)
par(mfrow = c(1, 2))

boxplot(Indep$Score)

boxplot( Score ~ Group , data = Indep,
        xlab = "Group",
        ylab = "Score")


# outliers are present ... through investigation outliers are found to be typos

min(Indep$Score[Indep$Group=="Caffeine"]) # locating exact value of the outlier
Indep$Score[Indep$Score == 2] <- 11.9 # let us say this is a typo and should have been 12
max(Indep$Score[Indep$Group=="Placebo"]) # locating exact value of the outlier
Indep$Score[Indep$Score == 20] <- 9.2 # let us say this is a typo and should have been 12


#rerun the boxplot
#boxplot(Indep$Score)
#windows(20,10)
options(repr.plot.width = 20, repr.plot.height = 10)
boxplot( Score ~ Group , data = Indep,
         xlab = "Group",
         ylab = "Score")

# normality


Norm1<-Indep %>% group_by(Group) %>% summarise(shapiro.test(Score)$p.value)
t(Norm1)
Norm_2<-Indep %>% 
  group_by(Group) %>% 
  summarise(Sample=n(),
  Mean = round(mean(Score),1), 
  Median = round(median(Score),1), 
  p_value= shapiro.test(Score)$p.value,
  Normally_distributed=ifelse
  (shapiro.test(Score)$p.value>0.05,"Yes","No"))
t(Norm_2)

# test for homogeneity of variances
#all comparison groups have the same variance. 
library(car)
(leveneTest(Score ~ Group,center=mean, data=Indep))

#A t-test is an inferential statistical test that’s used to determine if there’s a 
#significant difference between the means of two groups and how they’re related.

# independent t-test (IF measurements are normally distributed and variances equal)

#The t-value, or t-score, is a ratio of the difference between the
#mean of the two sample sets and the variation that exists within the sample sets.
#A t-value of 0 indicates that the sample results exactly equal the null hypothesis. 

# t.test(Score ~ Group, var.equal=TRUE,data=Indep) # gives same output

t.test(Indep$Score ~ Indep$Group, var.equal=TRUE)


t.test(Indep$Score ~ Indep$Group, var.equal=TRUE,alternative= 'greater')
####t.test(Indep$Score ~ Indep$Group, var.equal=TRUE,alternative= 'less')


##t.test(Group  ~ Score, var.equal=TRUE, data=Indep) won't work

# Mann-Whitney U test (IF measurements are not normally distributed)
library(rstatix)
wilcox_test(Indep,Score~Group,conf.level = 0.95,paired=F,detailed=T)

# independent t-test (IF measurements are normally distributed), but equal variances are not assumed
t.test(Indep$Score ~ Indep$Group, var.equal=FALSE)

# effect size for shooting accuracy ...standardised difference
#library(rstatix)
#cohens_d(Indep,Score~Group,paired=F) # IF data is normally distributed
#wilcox_effsize(Indep,Score~Group,paired=F) # IF data is not normally distributed




########################## OPEN NEW SCRIPT
#  paired t-test

# test and effect size
t.test(Paired2$Height ~ Paired2$Type, paired=TRUE)
wilcox_test(Paired2,Height~Type,conf.level = 0.95,paired=T,detailed=T)
cohens_d(Paired2,Height~Type,paired=T) # IF normally distributed
wilcox_effsize(Paired2,Height~Type,paired=T) # IF not normally distributed
