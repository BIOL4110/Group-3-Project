### Final Dataset Code
library(dplyr)
library(ggplot2)

temporal <- read.csv("IBP-MAPS-data-exploration-temporal_results.csv")

## phi.med = Adult Surivability Prob.

## pi.med = Residency Probability

### Chosen BCRs

5, 32 = West

30, 13 = East

Total Area (km²) of BCR 5 "Northern Pacific Rainforest" - 205,000 km² (Canada side only)
Total Area (km²) of BCR 32 "Coastal California" - 155,159 km²
Total Area (km²) of BCR 30 "New England / Mid-Atlantic Coast" - 98,857 km²
Total Area (km²) of BCR 13 "Lower Great Lakes / St. Lawrence Plain" - 201,300 km²

## FUll Dataset 

BCR_areas <- tibble(
  BCR = c(5, 32, 30, 13),
  area = c(205000, 155159, 98857, 201300)
)

DataFinal <- temporal %>%
  filter(BCR %in% c(5, 32, 30, 13)) %>%
  left_join(BCR_areas, by = "BCR") %>%
  mutate(density = N_individuals / area) %>%
  select(BCR, Year, density, phi.med, pi.med)
