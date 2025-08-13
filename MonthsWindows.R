#####Choose the Temperature and precipitation months models###
#################################################
# Load necessary packages
library(openxlsx)
library(GGally) #for correlate graphs
library(lme4)
library(car)
library(dplyr)

#Correlation Pearson ###
##To check what months are more correlated with DOY ###

#Load Data set
data <- read.xlsx("data1.xlsx", rowNames = FALSE)
summary(data)
data$MAP_1895_2022 <- as.numeric(data$MAP_1895_2022)
summary(data)
#Clasic correlation graph temperature months and DOY
ggpairs(data[, c(7,13,14,15,16,17,19,20,21,22,23,24,25)])
#Well. Todo se correlaciona con tod jaja y en similar magnitud#

##Firs option: Multiple regression to look which temperature months actually can explain DOY
library(MASS)
mod1 <- glm.nb(DOY~ TmJanuary+TmFebruary+TmMarch+TmApril+TmMay+TmJune+TmJuly+TmAugust+TmSeptember+TmOctober+TmNovember+TmDecember, data=data)
summary(mod1)
Anova(mod1)
#Good: Spring temperatures are the best.

#Clasic correlation graph precipitation months and DOY
ggpairs(data[, c(7,41,42,43,44,45,47,48,49,50,51,52,53)]) #Not clarify anything.
##Firs option: Multiple regression to look which temperature months actually can explain DOY
library(MASS)
mod2 <- glm.nb(DOY~ ppJanuary+ppFebruary+ppMarch+ppApril+ppMay+ppJune+ppJuly+ppAugust+ppSeptember+ppOctober+ppNovember+ppDecember, data=data)
summary(mod2)
Anova(mod2)
#NOT CONSISTENTTTTT ALERTTT
mod3 <- glm.nb(DOY~ MAT_1895_2022+MAP_1895_2022, data = data)
summary(mod3)

#Correlation betwwen t and pp.
ggpairs(data[, c(7,41,42,43,44,45,52,53,13,14,23,24,25)]) #Not clarify anything.
