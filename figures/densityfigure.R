library(tidyverse)
library(broom)
library(dplyr)
library(ggplot2)

# Load data
temporal <- read_csv("data/MAPS_explorer_results_2026-10-08 15-46-01/IBP-MAPS-data-exploration-temporal_results.csv")

# Create BCR 5 density dataset
BCR5D <- temporal %>%
  filter(BCR == 5) %>%
  mutate(density = N_individuals / 205000) %>%
  select(Year, density, phi.med)

# Fit linear regression model
BCR5_fit <- lm(phi.med ~ density, data = BCR5D)

# Generate density values for predictions
BCR5D_predictions <- data.frame(
  density = seq(
    min(BCR5D$density, na.rm = TRUE),
    max(BCR5D$density, na.rm = TRUE),
    length.out = 100
  )
)

# Generate model predictions and confidence intervals
BCR5D_predictions <- cbind(
  BCR5D_predictions,
  as.data.frame(
    predict(
      BCR5_fit,
      newdata = BCR5D_predictions,
      interval = "confidence"
    )
  )
)

# Plot
ggplot(BCR5D, aes(x = density, y = phi.med)) +
  geom_point(color = "darkgreen", size = 3) +
  geom_ribbon(
    data = BCR5D_predictions,
    aes(x = density, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    fill = "black",
    alpha = 0.2
  ) +
  geom_line(
    data = BCR5D_predictions,
    aes(x = density, y = fit),
    inherit.aes = FALSE,
    color = "darkgreen",
    linewidth = 1
  ) +
  labs(
    title = "Density and Survival of Downy Woodpeckers",
    subtitle = "Northern Pacific Rainforest (BCR 5)",
    x = "Density",
    y = "Adult Survivability Probability"
  ) +
  theme_bw()


