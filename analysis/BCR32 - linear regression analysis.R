library(tidyverse)
library(broom)

##phi.med = Adult Survival Probability (according to data dictionary)

##fit BCR32 data to the linear regression model, how does density affect adult survival probability 
BCR32_fit <- lm(phi.med ~ density, data = BCR32)

##evidence to test hypothesis
summary(BCR32_fit)
##p-value = 0.0595 (no significant relationship)
##positive slope = positive relationship (174.95)

##view confidence interval values
BCR32_output <- tidy(BCR32_fit, conf.int = "TRUE")
View(BCR32_output)
##confidence interval does overlap zero, no support for positive relationship 

##look at fitted values by model as well as the difference between the fitted and observed values
BCR32_predictions <- augment(BCR32_fit)
View(BCR32_predictions)

##obtain r squared value as a measure of goodness of fit
glance(BCR32_fit)
##r squared = 0.140, 14% of variance in adult survival probability is explained by density

##updated script 2