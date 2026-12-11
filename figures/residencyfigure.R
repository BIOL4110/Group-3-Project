
# Load dataset
temporal <- read_csv("data/MAPS_explorer_results_2026-10-08 15-46-01/IBP-MAPS-data-exploration-temporal_results.csv")

# Create DataFinal
DataFinal <- temporal %>%
  mutate(
    density = N_individuals / 205000
  )

#Load packages
library(tidyverse)
library(lme4)
library(lmerTest)
library(performance)

#Prepare data
DataFinal <- DataFinal %>%
  drop_na(phi.med, pi.med, density, Year, BCR) %>%
  mutate(
    density_scaled = as.numeric(scale(density)),
    pi_scaled = as.numeric(scale(pi.med))
  )

#Fit linear mixed-effects model
model1 <- lmer(
  phi.med ~ density_scaled * pi_scaled + (1 | BCR),
  data = DataFinal
)

#View model results
summary(model1)

#R-squared
r2(model1)

#Confidence intervals
confint(model1, method = "Wald")

#Generate residency probability predictions
#Hold density at its average (scaled value = 0)

residency_predictions <- data.frame(
  pi_scaled = seq(
    min(DataFinal$pi_scaled, na.rm = TRUE),
    max(DataFinal$pi_scaled, na.rm = TRUE),
    length.out = 100
  ),
  density_scaled = 0
)

#Predict survival probability using fixed effects
residency_predictions$fit <- predict(
  model1,
  newdata = residency_predictions,
  re.form = NA
)

#Calculate 95% confidence intervals
fixed_vcov <- as.matrix(vcov(model1))

X <- model.matrix(
  ~ density_scaled * pi_scaled,
  data = residency_predictions
)

residency_predictions$se <- sqrt(
  diag(X %*% fixed_vcov %*% t(X))
)

residency_predictions <- residency_predictions %>%
  mutate(
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )

#Convert scaled residency values back to original values
residency_predictions <- residency_predictions %>%
  mutate(
    pi.med = pi_scaled * sd(DataFinal$pi.med) +
      mean(DataFinal$pi.med)
  )

#Create final graph
residency_plot <- ggplot(DataFinal, aes(x = pi.med, y = phi.med)) +
  
  # Observed data points
  geom_point(
    color = "darkgreen",
    size = 2,
    alpha = 0.7
  ) +
  
  # 95% confidence interval
  geom_ribbon(
    data = residency_predictions,
    aes(
      x = pi.med,
      ymin = lower,
      ymax = upper
    ),
    inherit.aes = FALSE,
    fill = "black",
    alpha = 0.2
  ) +
  
  # Model-predicted regression line
  geom_line(
    data = residency_predictions,
    aes(
      x = pi.med,
      y = fit
    ),
    inherit.aes = FALSE,
    color = "darkgreen",
    linewidth = 1
  ) +
  
  # Graph labels and formatting
  labs(
    title = "Residency Probability and Survival of Downy Woodpeckers",
    subtitle = "Predictions from a Linear Mixed-Effects Model",
    x = "Residency Probability",
    y = "Adult Survival Probability"
  ) +
  
  theme_bw()

# Save graph at high resolution
ggsave(
  filename = "figures/residency_survival.png",
  plot = residency_plot,
  width = 8,
  height = 6,
  units = "in",
  dpi = 300
)



