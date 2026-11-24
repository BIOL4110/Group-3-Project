### Proposal
library(dplyr)
library(ggplot2)

temporal <- read.csv("IBP-MAPS-data-exploration-temporal_results.csv")

## phi.med = Adult Surivability Prob.

## pi.med = Residency Probability

## BCR 5 Density

BCR5D <- temporal %>%
  filter(BCR == 5) %>%
  mutate(density = N_individuals / 205000) %>%
  select(Year, density, phi.med)

ggplot(BCR5D,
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

## BCR 32

BCR32D <- temporal %>%
  filter(BCR == 32) %>%
  mutate(density = N_individuals / 167000) %>%
  select(Year, density, phi.med)

ggplot(BCR32D,
       aes(x = density, y = phi.med)) +
  geom_point(color = "steelblue", size = 3) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "darkred"
  ) +
  labs(
    title = "Density and Survival of Downy Woodpeckers",
    subtitle = "Northern Pacific Rainforest (BCR 32)",
    x = "Density",
    y = "Adult Survivability Probability"
  ) +
  theme_bw()

## BCR 30

BCR30D <- temporal %>%
  filter(BCR == 30) %>%
  mutate(density = N_individuals / 98900) %>%
  select(Year, density, phi.med)

ggplot(BCR30D,
       aes(x = density, y = phi.med)) +
  geom_point(color = "steelblue", size = 3) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "darkred"
  ) +
  labs(
    title = "Density and Survival of Downy Woodpeckers",
    subtitle = "Northern Pacific Rainforest (BCR 30)",
    x = "Density",
    y = "Adult Survivability Probability"
  ) +
  theme_bw()

## BCR 13

BCR13D <- temporal %>%
  filter(BCR == 13) %>%
  mutate(density = N_individuals / 201300) %>%
  select(Year, density, phi.med)

ggplot(BCR13D,
       aes(x = density, y = phi.med)) +
  geom_point(color = "steelblue", size = 3) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "darkred"
  ) +
  labs(
    title = "Density and Survival of Downy Woodpeckers",
    subtitle = "Northern Pacific Rainforest (BCR 13)",
    x = "Density",
    y = "Adult Survivability Probability"
  ) +
  theme_bw()

## FUll Dataset 

Datatest <- temporal %>%
  filter(BCR == 5) %>%
  mutate(density = N_individuals / 205000) %>%
  select(Year, density, phi.med, pi.med)

BCR_areas <- tibble(
  BCR = c(5, 32, 30, 13),
  area = c(205000, 117000, 98900, 201300)
)

DataFinal <- temporal %>%
  filter(BCR %in% c(5, 32, 30, 13)) %>%
  left_join(BCR_areas, by = "BCR") %>%
  mutate(density = N_individuals / area) %>%
  select(BCR, Year, density, phi.med, pi.med)

## Possible addition? ->   arrange(match(BCR, c(5, 32, 30, 13)), Year)


### Chosen BCRs

5, 32 = West

30, 13 = East

Total Area (km²) of BCR 5 "Northern Pacific Rainforest" - 205,000 km² (Canada side only)
Total Area (km²) of BCR 32 "Coastal California" - 167,000 km²
Total Area (km²) of BCR 30 "New England / Mid-Atlantic Coast" - 98,900 km²
Total Area (km²) of BCR 13 "Lower Great Lakes / St. Lawrence Plain" - 201,300 km²
