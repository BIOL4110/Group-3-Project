library(tidyverse)
library(broom)

fit <- lm(mpg ~ wt, data = mtcars)

##evidence to test hypothesis 
##estimate std (wt) = slope
##estimate std (intercept) = y-intercept
summary(fit)

output <- tidy(fit, conf.int = "TRUE")
View(output)
##confidence interval does not overlap zero, support negative relationship (full interval within negative numbers) -- evaluate support using this method 

predictions <- augment(fit)
View(predictions)
##fitted value = model predicted value, fitted line over scatterplot
##residual = difference between fitted and observed 

glance(fit)
##r squared (0 - 1) = measure of goodness of fit, how much variance in data is explained by model, low = almost none, 0.75 = 75% of variance in mpg is explained by weight

mtcars |>
  ggplot(aes(x = wt, y = mpg)) +
  geom_point() +
  geom_line(aes(x = wt, y = .fitted), data = predictions)





