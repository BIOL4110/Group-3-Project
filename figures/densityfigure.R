
# Load packages
library(tidyverse)
library(lme4)
library(lmerTest)
library(performance)

# Load dataset
temporal <- read_csv("data/MAPS_explorer_results_2026-10-08 15-46-01/IBP-MAPS-data-exploration-temporal_results.csv")

# Create DataFinal
DataFinal <- temporal %>%
  mutate(
    density = N_individuals / 205000
  )

# Prepare data
DataFinal <- DataFinal %>%
  drop_na(phi.med, pi.med, density, Year, BCR) %>%
  mutate(
    density_scaled = as.numeric(scale(density)),
    pi_scaled = as.numeric(scale(pi.med))
  )

# Recreate mixed-effects model
model1 <- lmer(
  phi.med ~ density_scaled * pi_scaled + (1 | BCR),
  data = DataFinal
)

# Generate density predictions
# Hold residency probability at its average (scaled value = 0)

density_predictions <- data.frame(
  density_scaled = seq(
    min(DataFinal$density_scaled, na.rm = TRUE),
    max(DataFinal$density_scaled, na.rm = TRUE),
    length.out = 100
  ),
  pi_scaled = 0
)

# Predict survival using fixed effects
density_predictions$fit <- predict(
  model1,
  newdata = density_predictions,
  re.form = NA
)

# Calculate 95% confidence intervals
fixed_vcov <- as.matrix(vcov(model1))

X <- model.matrix(
  ~ density_scaled * pi_scaled,
  data = density_predictions
)

density_predictions$se <- sqrt(
  diag(X %*% fixed_vcov %*% t(X))
)

density_predictions <- density_predictions %>%
  mutate(
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )

# Convert scaled density back to original values
density_predictions <- density_predictions %>%
  mutate(
    density = density_scaled * sd(DataFinal$density) +
      mean(DataFinal$density)
  )

# Create final graph
density_plot <- ggplot(DataFinal, aes(x = density, y = phi.med)) +
  
  # Observed data points from all four BCRs
  geom_point(
    color = "darkgreen",
    size = 2,
    alpha = 0.7
  ) +
  
  # 95% confidence interval
  geom_ribbon(
    data = density_predictions,
    aes(
      x = density,
      ymin = lower,
      ymax = upper
    ),
    inherit.aes = FALSE,
    fill = "black",
    alpha = 0.2
  ) +
  
  # Model-predicted regression line
  geom_line(
    data = density_predictions,
    aes(
      x = density,
      y = fit
    ),
    inherit.aes = FALSE,
    color = "darkgreen",
    linewidth = 1
  ) +
  
  # Graph labels and formatting
  labs(
    title = "Density and Survival of Downy Woodpeckers",
    subtitle = "Predictions from a Linear Mixed-Effects Model",
    x = "Density",
    y = "Adult Survival Probability"
  ) +
  
  theme_bw()

# Save graph at high resolution
ggsave(
  filename = "figures/density_survival.png",
  plot = density_plot,
  width = 8,
  height = 6,
  units = "in",
  dpi = 300
)
