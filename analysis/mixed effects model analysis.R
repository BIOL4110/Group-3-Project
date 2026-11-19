install.packages("lme4")
install.packages("lmerTest")
library(lme4)
library(lmerTest)
library(tidyverse)

##model1 <- glmer(phi.med ~ density + pi.med (1 | BCR), data = data