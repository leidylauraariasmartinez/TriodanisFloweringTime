#####Description and models###
#################################################
# Load necessary packages
library(openxlsx)
library(ggplot2)
library(GGally) #for correlate graphs
library(lme4)
library(car)
library(dplyr)
library(AER)
library(MASS)
library(emmeans)
#Load Data set
data <- read.xlsx("data1.xlsx", rowNames = FALSE)
summary(data)
str(data)
data <- data[, c("Record", "DOY", "MeAnSpring", "Categoria")]
summary(data)
str(data)
#Look the relationships
ggplot(data, aes(x=MeAnSpring, y=DOY, color=Categoria)) + 
  geom_point()

##Look Normality of DOY##
########################
hist(data$DOY, xlab="DOY", ylab="frecuence", col="lightblue", border="black")
qqnorm(data$DOY)
qqline(data$DOY, col = 2)
#Ho=Normal vS Ha=No Normal
shapiro<- shapiro.test(data$DOY)
shapiro #DOY is not a normal variable.

#####################################################
#INTERANNUAL VARIATION AND INTRASPECIE VARIATION#####
#####################################################
#####################################################
#Poisson distribution
mod1<-glm(DOY~MeAnSpring+Categoria+MeAnSpring*Categoria,family="poisson", data=data)
summary(mod1)
Anova(mod1)
#Dispersion of the model
dis <- deviance(mod1) / df.residual(mod1)
dis
#test to know if dispersion number is significant >1
dispersiontest(mod1, trafo=1)#Model over dispersed.
#Negative Binomial distribution to correct the over dispersion.
mod2 <- glm.nb(DOY~MeAnSpring+Categoria+MeAnSpring*Categoria, data=data)
summary(mod2)
Anova(mod2)
#Poisson Vs Binomial negative
#mod 1 --> AIC:14476
#mod 2 --> AIC:13352  THE BEST DISTRIBUTION FOR OUR DATA
#pseudo R-cuadrado de McFadden,
#Pseudo R-cuadrado de McFadden = 1 - (Residual Deviance / Null Deviance) =0.50

#Graph model with IC 95%
newdata <- data.frame(MeAnSpring = data$MeAnSpring, Categoria = data$Categoria)
predic <- predict(mod2, newdata = newdata, type = "link", se.fit = TRUE)
#Original scale (because I used type = "link")
newdata$fit <- predic$fit
newdata$se <- predic$se.fit
newdata$DOY <- exp(newdata$fit)
newdata$lower <- exp(newdata$fit - 1.96 * newdata$se)
newdata$upper <- exp(newdata$fit + 1.96 * newdata$se)
ggplot(newdata, aes(x = MeAnSpring, y = DOY, color = Categoria, fill = Categoria)) +
  geom_line() +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, color = NA) +
  labs(x = "MeAnSpring",y = "DOY") +
  theme_minimal()


#Graph with points####
newdata <- expand.grid(
  MeAnSpring = seq(min(data$MeAnSpring, na.rm = TRUE),
                   max(data$MeAnSpring, na.rm = TRUE),
                   length.out = 100),
  Categoria = levels(factor(data$Categoria))
)
pred <- predict(mod2, newdata = newdata, type = "link", se.fit = TRUE)
newdata$fit <- pred$fit
newdata$se <- pred$se.fit
newdata$DOY <- exp(newdata$fit)
newdata$lower <- exp(newdata$fit - 1.96 * newdata$se)
newdata$upper <- exp(newdata$fit + 1.96 * newdata$se)

ggplot() +
  
  geom_point(data = data, aes(x = MeAnSpring, y = DOY, color = Categoria), alpha = 0.5) +
  geom_line(data = newdata, aes(x = MeAnSpring, y = DOY, color = Categoria), size = 1.2) +
  geom_ribbon(data = newdata, aes(x = MeAnSpring, ymin = lower, ymax = upper, fill = Categoria), alpha = 0.2) +
  scale_color_manual(values = c(
    "Warmer" = "#E41A1C",  
    "Cooler" = "#377EB8", 
    "Mean" = "#4DAF4A"  
  )) +
  scale_fill_manual(values = c(
    "Warmer" = "#E41A1C",
    "Cooler" = "#377EB8",
    "Mean" = "#4DAF4A"
  )) +
  labs(x = "MeAnSpring", y = "DOY") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),        
    axis.line = element_line(),          
    panel.border = element_blank(),       
    axis.text = element_text(size = 16),       
    axis.title = element_text(size = 16, face = "bold")
    )
 
#Post Hoc Test####
###################
emtrends(mod2, pairwise ~ Categoria, var = "MeAnSpring", type = "response")

 