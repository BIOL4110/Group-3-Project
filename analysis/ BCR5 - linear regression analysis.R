library(tidyverse)
library(broom)

##phi.med = Adult Survival Probability (according to data dictionary)

##fit BCR5 data to the linear regression model, how does density affect adult survival probability 
BCR5_fit <- lm(phi.med ~ density, data = BCR5)

##evidence to test hypothesis
summary(BCR5_fit)
##p-value = 0.0245 (significant relationship)
##negative slope = negative relationship (-472.28)

##view confidence interval values
BCR5_output <- tidy(BCR5_fit, conf.int = "TRUE")
View(BCR5_output)
##confidence interval does not overlap zero, support negative relationship 

##look at fitted values by model as well as the difference between the fitted and observed values
BCR5_predictions <- augment(BCR5_fit)
View(BCR5_predictions)

##obtain r squared value as a measure of goodness of fit
glance(BCR5_fit)
##r squared = 0.194, 19% of variance in adult survival probability is explained by density

##updated script 2
