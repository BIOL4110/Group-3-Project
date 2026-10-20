read.csv("IBP-MAPS-data-exploration-results")

woodpecker <-read.csv("IBP-MAPS-data-exploration-results.csv")

phi.med = Adult Surivability Prob.
pi.med = Adult Residency Prob.

select(woodpecker, phi.med, pi.med)

woodpecker %>%
  ggplot(aes(x = phi.med, y = pi.med)) +
  geom_line() +
  xlab ("Adult Survivability Prob.") +
  ylab ("Adult Residency Prob.")

### Proposal
library(dplyr)
library(ggplot2)

temporal <- read.csv("IBP-MAPS-data-exploration-temporal_results.csv")

proposaltest <- temporal %>%
  filter(BCR == 5) %>%
  mutate(density = N_individuals) %>%
  select(BCR, density, phi.med)

ggplot(proposaltest,
       aes(x = density, y = phi.med)) +
  geom_point(color = "steelblue", size = 3) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "darkred"
  ) +
  labs(
    title = "Density and Survival of Downy Woodpeckers",
    subtitle = "Northern Pacific Rainforest (BCR 5)",
    x = "Density",
    y = "Adult Survivability Probability"
  ) +
  theme_bw()

### Potential Next step for final project

Density of BCR 5 "Northern Pacific Rainforest" - 205,000 km²