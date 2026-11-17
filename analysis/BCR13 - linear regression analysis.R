library(tidyverse)
library(broom)

##phi.med = Adult Survival Probability (according to data dictionary)

##fit BCR13 data to the linear regression model, how does density affect adult survival probability 
BCR13_fit <- lm(phi.med ~ density, data = BCR13)

##evidence to test hypothesis
summary(BCR13_fit)
##p-value = 0.0413 (significant relationship)
##positive slope = positive relationship (567.91)

##view confidence interval values
BCR13_output <- tidy(BCR13_fit, conf.int = "TRUE")
View(BCR13_output)
##confidence interval does not overlap zero, support positive relationship 

##look at fitted values by model as well as the difference between the fitted and observed values
BCR13_predictions <- augment(BCR13_fit)
View(BCR13_predictions)

##obtain r squared value as a measure of goodness of fit
glance(BCR13_fit)
##r squared = 0.162, 16% of variance in adult survival probability is explained by density

##updated script 2