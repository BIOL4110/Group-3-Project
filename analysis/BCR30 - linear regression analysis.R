library(tidyverse)
library(broom)

##phi.med = Adult Survival Probability (according to data dictionary)

##fit BCR30 data to the linear regression model, how does density affect adult survival probability 
BCR30_fit <- lm(phi.med ~ density, data = BCR30)

##evidence to test hypothesis
summary(BCR30_fit)
##p-value = 0.0102 (significant relationship)
##negative slope = negative relationship (-345.28)

##view confidence interval values
BCR30_output <- tidy(BCR30_fit, conf.int = "TRUE")
View(BCR30_output)
##confidence interval does not overlap zero, support negative relationship 

##look at fitted values by model as well as the difference between the fitted and observed values
BCR30_predictions <- augment(BCR30_fit)
View(BCR30_predictions)

##obtain r squared value as a measure of goodness of fit
glance(BCR30_fit)
##r squared = 0.245, 25% of variance in adult survival probability is explained by density

##updated script 2