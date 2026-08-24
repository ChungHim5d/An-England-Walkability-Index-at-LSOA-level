# An England Walkability Index at LSOA Level

A reproducible England-wide Walkability Index (WI) adapted from the **US EPA National Walkability Index**, using publicly available English data.

The index measures how supportive the built environment is for walking and was developed to support subsequent analysis of the mismatch between **walkability and heat exposure in Birmingham**.



## Method

Analysis is conducted at **2021 LSOA level across England**.

The index contains four components adapted from the EPA methodology:

1. **D3b — Intersection density**  
   Weighted pedestrian and multimodal street intersections per km², derived from OpenStreetMap.

2. **D4a — Proximity to public transport**  
   Walking-network distance from each LSOA population-weighted centroid to the nearest active public transport stop, calculated using a locally hosted OSRM pedestrian-routing engine.

3. **D2b — Employment mix**  
   Normalised entropy across eight employment groups derived from BRES 2021.

4. **D2a — Employment and household mix**  
   Normalised entropy across five employment groups and Census 2021 household counts.

Each component is ranked into 20 quantiles across England and combined using the EPA weighting:

$$
WI =
\frac{D3b}{3}
+
\frac{D4a}{3}
+
\frac{D2a}{6}
+
\frac{D2b}{6}
$$

Higher scores indicate a more **walk-supportive built environment**.

## Data

| Source | Use |
|---|---|
| OpenStreetMap  | Pedestrian and road network for intersection density |
|  NaPTAN | Public transport stops |
| ONS BRES 2021 via NOMIS | Employment mix |
| Census 2021 via NOMIS | Household counts |
| ONS LSOA 2021 boundaries | Analysis geography |
| ONS population-weighted centroids | Origin points for transit accessibility |

## Main code

- `01_d3b_intersection.R` — prepare street-network and calculate intersection density
- `02_d4a_transit_distance.R` — calculate walking distance to nearest transit stop
- `03_d2b_employment_employhh_mix.R` — calculate employment and household mix
- `04_walkability_index.R...` — component ranking and final Walkability Index
- `england_walkability_index.qmd` — quarto report of the analysis

## Output

- England-wide Walkability Index at LSOA level (published under the data/processed folder)


## Requirements

R with packages including `tidyverse`, `sf`, `osmextract`, `sfnetworks`, `spdep`, `tmap`, `nngeo`, `osrm`, `future` and `furrr`.

A locally hosted **OSRM pedestrian-routing server** is used to produce the England-wide D4a network-distance calculation.

## Disclaimer

This index was developed using a rigorous, transparent and reproducible methodology informed by the US EPA National Walkability Index. However, the England adaptation has **not been peer reviewed or independently validated** and should not be considered an official measure of walkability. Results should therefore be interpreted with appropriate caution.

Contains OS data © Crown copyright and database right. Source: Office for National Statistics, licensed under the Open Government Licence v3.0. OpenStreetMap data © OpenStreetMap contributors, available under the Open Database Licence.