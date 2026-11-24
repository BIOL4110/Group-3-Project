##organizing raw data into cleaned data##
library(dplyr)

temporal <- read.csv("data/IBP-MAPS-data-exploration-temporal_results.csv")

## phi.med = Adult Surivability Prob.

## BCR 5

BCR5 <- temporal %>%
  filter(BCR == 5) %>%
  mutate(density = N_individuals / 205000) %>%
  select(Year, density, phi.med)

## BCR 32

BCR32 <- temporal %>%
  filter(BCR == 32) %>%
  mutate(density = N_individuals / 167000) %>%
  select(Year, density, phi.med)

## BCR 30

BCR30 <- temporal %>%
  filter(BCR == 30) %>%
  mutate(density = N_individuals / 98900) %>%
  select(Year, density, phi.med)

## BCR 13

BCR13 <- temporal %>%
  filter(BCR == 13) %>%
  mutate(density = N_individuals / 201300) %>%
  select(Year, density, phi.med)



## Chosen BCRs

## 5, 32 = West
## 30, 13 = East

## Total Area (km²) of BCR 5 "Northern Pacific Rainforest" - 205,000 km² (Canada side only)
## Total Area (km²) of BCR 32 "Coastal California" - 167,000 km²
## Total Area (km²) of BCR 30 "New England / Mid-Atlantic Coast" - 98,900 km²
## Total Area (km²) of BCR 13 "Lower Great Lakes / St. Lawrence Plain" - 201,300 km²


##data frame including all the BCRs
##new BCR and area columns
BCR_areas <- tibble(
  BCR = c(5, 32, 30, 13),
  area = c(205000, 117000, 98900, 201300)
)

##create data set including all BCRs
DataFinal <- temporal %>%
  filter(BCR %in% c(5, 32, 30, 13)) %>%
  left_join(BCR_areas, by = "BCR") %>%
  mutate(density = N_individuals / area) %>%
  select(BCR, Year, density, phi.med, pi.med)
