##linear mixed effects model##

install.packages("lme4")
install.packages("lmerTest")
install.packages("performance")
library(lme4)
library(lmerTest)
library(tidyverse)
library(performance)

##scale density and pi_med(residency probability)
DataFinal <- DataFinal %>%
  mutate(
    density_scaled = as.numeric(scale(density)),
    pi_scaled = as.numeric(scale(pi.med))
  )

##get rid of any N/A in data set
DataFinal <- DataFinal %>% drop_na(phi.med, pi.med, density, Year, BCR)

##fit linear mixed effects model
model1 <- lmer(phi.med ~ density_scaled * pi_scaled + (1 | BCR), data = DataFinal)
summary(model1)

##r squared value
r2(model1)

##confidence intervals
confint(model1, method = "Wald")

##pi.med has statistically significent positive relationship with phi.med, density does not
##no statistically significant evidence of an interaction between density and pi.med 
##there is variation in baseline phi.med between BCRs
##marginal r squared = 0.126, 13% of the variation in adult survival is explained by density, pi.med and their interaction
##conditional r squared = 0.509, 51% of the variation in adult survival is explained by the entire model (including BCR random effects)
##the confidence interval for residency probability do not overlap zero, support for positive relationship
