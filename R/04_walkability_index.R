setwd("~/R_project/England walkability index/")

#======================================================
#packages
#======================================================
library(sf)
library(dplyr)
library(stringr)
library(tmap)
library(readr)
library(osmextract)
library(tidygraph)
library(sfnetworks)

#======================================================
#load all the calcualted components of walkability index
#======================================================
England_D3b = readRDS("C:/Users/chung/Documents/R_project/Walkability project/data/processed/01_England_D3b.rds")
England_proximity = readRDS("C:/Users/chung/Documents/R_project/Walkability project/data/processed/02_England_proximity.rds")
England_emply_HH_mix = readRDS("C:/Users/chung/Documents/R_project/Walkability project/data/processed/03_England_emply_HH_mix.rds")

#------------------------------------------------------
#rank each component into 20 tiles
#------------------------------------------------------
England_D3b = England_D3b %>% 
  mutate(D3b_rank = ntile(D3b_final, 20)) %>% 
  select(LSOA21CD, LSOA21NM, D3b_rank)

England_proximity = England_proximity %>% 
  mutate(D4a_rank = ntile(desc(d4a_m), 20)) %>% 
  select(LSOA21CD, D4a_rank)

England_emply_HH_mix = England_emply_HH_mix %>% 
  mutate(D2a_EpHHm_rank  = ntile(D2a_EpHHm, 20),
         D2b_E8MixA_rank = ntile(D2b_E8MixA, 20)) %>% 
  select(LSOA21CD = lsoa21cd, D2a_EpHHm_rank, D2b_E8MixA_rank)

#======================================================
#walkability index
#(w/3)+(x/3)+(y/6)+(z/6)
#w = d3b, x=proximity, y=D2b_E8MixA, z=D2a_EpHHm
#======================================================
walk_index = England_D3b %>% 
  left_join(England_proximity, by = "LSOA21CD") %>% 
  left_join(England_emply_HH_mix, by = "LSOA21CD") %>% 
  mutate(across(c(D3b_rank, D4a_rank, D2a_EpHHm_rank, D2b_E8MixA_rank),
                ~ tidyr::replace_na(.x, 1L)),
         w_index              = (D3b_rank/3) + (D4a_rank/3) + (D2a_EpHHm_rank/6) + (D2b_E8MixA_rank/6),
         walkability_category = case_when(
           w_index <= 5.75  ~ "Least walkable (1 – 5.75)",
           w_index <= 10.50 ~ "Below average walkable (5.76 – 10.5)",
           w_index <= 15.25 ~ "Above average walkable (10.51 – 15.25)",
           w_index <= 20    ~ "Most walkable (15.26 – 20)"
         ),
         walkability_category = factor(walkability_category,
                                       c("Least walkable (1 – 5.75)",
                                         "Below average walkable (5.76 – 10.5)",
                                         "Above average walkable (10.51 – 15.25)",
                                         "Most walkable (15.26 – 20)"))) %>% 
  select(-SHAPE, -LSOA21NM)

#======================================================
#attach boundaries
#======================================================
LSOA21EW = read_sf("data/walkability index/boundaries/Lower_layer_Super_Output_Areas_December_2021_Boundaries_EW_BGC_V5.gpkg")

LSOA21E = LSOA21EW %>% 
  filter(str_starts(LSOA21CD, "E"))

walk_index_sf = LSOA21E %>% 
  left_join(walk_index, by = c("LSOA21CD"))

write_rds(walk_index_sf, "data/processed/04_England_walkability_index.rds")

st_write(walk_index_sf,"data/processed/04_England_walkability_index.gpkg",delete_dsn = TRUE)

#======================================================
#map
#======================================================
tmap_mode("plot")

w_map = tm_shape(walk_index_sf) +
  tm_polygons(
    fill       = "walkability_category",
    fill.scale = tm_scale_categorical(
      values = c(
        "Least walkable (1 – 5.75)"              = "#EF8A62",
        "Below average walkable (5.76 – 10.5)"   = "#FDDBC7",
        "Above average walkable (10.51 – 15.25)" = "#92C5DE",
        "Most walkable (15.26 – 20)"             = "#2166AC"
      )
    ),
    col        = "grey90",   # or any fixed colour
    col_alpha  = 0,          # fully transparent border
    lwd        = 0.05,
    fill.legend = tm_legend(title = "Walkability index", frame = FALSE)
  ) +
  tm_layout(
    frame           = FALSE,
    legend.position = c("right", "top"),
    legend.frame    = FALSE,
    inner.margins   = c(0.1, 0.00, 0.03, 0.15)
  ) +
  tm_title("National Walkability Index, England (LSOA 2021)") +
  tm_compass(
    type        = "8star",
    size        = 4,
    position    = c("RIGHT", "bottom"),
    color.light = "white"
  ) +
  tm_credits(
    paste("Contains OS data \u00A9 Crown copyright and database right",
          # Get current year
          format(Sys.Date(), "%Y"),
          ". Source:\nOffice for National Statistics licensed under the Open Government Licence v.3.0."
    ),
    size     = 0.7,
    position = c("LEFT", "BOTTOM")
  )

tmap_save(w_map, "figs/walkability_england.png", dpi = 1600)

w_map




