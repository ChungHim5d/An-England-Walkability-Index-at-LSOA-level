setwd("~/R_project/England walkability index/")

#======================================================
#packages
#======================================================
library(osmextract)
library(sf)
library(dplyr)
library(stringr)
library(tidygraph)
library(sfnetworks)
library(tmap)

#======================================================
#read the england osm extract
#======================================================
england_pbf = "data/walkability index/england-260806.osm.pbf"

roads = oe_read(england_pbf, layer = "lines")

#------------------------------------------------------
#check the highway type
#------------------------------------------------------
roads_uk = roads %>% 
  st_drop_geometry() %>% 
  count(highway, sort = TRUE)

#======================================================
#to decide which type counts
#======================================================
#------------------------------------------------------
#obvious pedestrian / multimodal
#------------------------------------------------------
ped_oriented = c("footway", "pedestrian", "steps")

multi_modal = c("residential", "unclassified", "tertiary", "tertiary_link",
                "secondary", "secondary_link", "primary", "primary_link",
                "living_street", "road")

# roads_uk %>%
#   filter(highway %in% c(ped_oriented ,multi_modal)) %>% 
#   st_geometry() %>%
#   plot()
# 
# roads_uk %>%
#   st_drop_geometry() %>% 
#   count(highway)

#------------------------------------------------------
#these are ambiguos type of road
#------------------------------------------------------
ambiguous_UK_roads = roads %>% 
  filter(highway %in% c("path", "cycleway", "bridleway", "service", "track"))

roads_uk2 = ambiguous_UK_roads %>% 
  mutate(foot         = str_match(other_tags, '"foot"=>"([^"]+)"')[,2],
         access       = str_match(other_tags, '"access"=>"([^"]+)"')[,2],
         service_type = str_match(other_tags, '"service"=>"([^"]+)"')[,2],
         bicycle      = str_match(other_tags, '"bicycle"=>"([^"]+)"')[,2],
         towpath      = str_match(other_tags, '"towpath"=>"([^"]+)"')[,2])

#------------------------------------------------------
#global inclusion criteria
#------------------------------------------------------
inclusion_criteria = c("yes", "designated", "permissive", "permit")

service_exclude = c("parking_aisle", "driveway", "drive-through", "emergency_access",
                    "garages", "access_to_car_park", "parking", "car_wash",
                    "haul road", "HS2 Haul Road", "HS2 haul road")

roads_uk3 = roads_uk2 %>% 
  mutate(network_status = case_when(
    highway == "path"      & !foot %in% c("no", "private") & !access %in% c("no", "private") ~ "include",
    highway == "bridleway" & !foot %in% c("no", "private") & !access %in% c("no", "private") ~ "include",
    highway == "cycleway"  & foot %in% inclusion_criteria                                    ~ "include",
    highway == "track"     & foot %in% inclusion_criteria                                    ~ "include",
    highway == "service"   & service_type %in% service_exclude                               ~ "exclude",
    highway == "service"   & foot %in% inclusion_criteria                                    ~ "include",
    highway == "service"   & service_type == "alley" & !access %in% c("no", "private")       ~ "include",
    TRUE                                                                                     ~ "exclude"
  ))

#------------------------------------------------------
#filter exclude to include those final decision
#------------------------------------------------------
ambiguous_included = roads_uk3 %>% 
  filter(highway %in% c("path", "bridleway", "cycleway", "track", "service"),
         network_status == "include")

obvious_network = roads %>% 
  filter(highway %in% c(ped_oriented, multi_modal)) %>% 
  bind_rows(ambiguous_included %>% select(-foot, -access, -service_type, -bicycle, -towpath, -network_status)) %>% 
  mutate(network_type = case_when(
    highway %in% multi_modal ~ "mm",
    TRUE                     ~ "po"
  ))

obvious_network %>% 
  st_drop_geometry() %>% 
  count(highway, sort = TRUE)

#======================================================
#correction for obvious network
#======================================================
network_corrected = obvious_network %>% 
  mutate(bridge = str_match(other_tags, '"bridge"=>"([^"]+)"')[,2],
         tunnel = str_match(other_tags, '"tunnel"=>"([^"]+)"')[,2],
         layer  = str_match(other_tags, '"layer"=>"([^"]+)"')[,2],
         oneway = str_match(other_tags, '"oneway"=>"([^"]+)"')[,2])

network_corrected %>% 
  st_drop_geometry() %>% 
  count(bridge)

network_corrected %>% 
  st_drop_geometry() %>% 
  count(tunnel, sort = TRUE)

network_corrected %>% 
  st_drop_geometry() %>% 
  count(layer, sort = TRUE)

#------------------------------------------------------
#grade separation and oneway flags
#------------------------------------------------------
network_corrected = network_corrected %>% 
  mutate(layer_num = as.numeric(layer),
         is_bridge = !is.na(bridge) & bridge != "no",
         is_tunnel = !is.na(tunnel) & tunnel != "no",
         network_level = case_when(
           !is.na(layer_num) ~ layer_num,
           is_bridge         ~ 1,
           is_tunnel         ~ -1,
           TRUE              ~ 0
         ),
         is_oneway = oneway %in% c("yes", "-1"))

network_corrected %>% 
  st_drop_geometry() %>% 
  count(network_level, sort = TRUE)

#======================================================
#tile the network for processing
#======================================================
#------------------------------------------------------
#use projected CRS first
#------------------------------------------------------
network_corrected = st_transform(network_corrected, 27700)

england_bbox = st_as_sfc(st_bbox(network_corrected))

grid = st_make_grid(england_bbox, cellsize = 20000, square = TRUE) %>% 
  st_sf(tile_id = seq_along(.), geometry = .)

dir.create("data/walkability index/intersection_tiles", showWarnings = FALSE)

#------------------------------------------------------
#loop tiles, build network, extract intersections
#------------------------------------------------------
i = 830

for(i in 830:957 ) {  #seq_len(nrow(grid))
  
  message("Processing tile ", i, " of ", nrow(grid))
  
  tile = grid[i, ]
  
  # buffer used only for processing
  tile_buffer = st_buffer(tile, 500)
  
  # select lines touching buffered tile
  tile_network = network_corrected[lengths(st_intersects(network_corrected, tile_buffer)) > 0, ]
  
  # skip empty tiles
  if(nrow(tile_network) == 0) next
  
  # build/subdivide network only for this tile
  tile_sfnet = tile_network %>% 
    as_sfnetwork(directed = FALSE) %>% 
    convert(to_spatial_subdivision)
  
  # edges
  tile_edges = tile_sfnet %>% 
    activate("edges") %>% 
    st_as_sf()
  
  edge_table = tile_edges %>% 
    st_drop_geometry()
  
  edge_from = edge_table %>% 
    transmute(node_id = from, network_level, network_type, is_oneway)
  
  edge_to = edge_table %>% 
    transmute(node_id = to, network_level, network_type, is_oneway)
  
  node_edge_levels = bind_rows(edge_from, edge_to)
  
  node_summary = node_edge_levels %>% 
    group_by(node_id, network_level) %>% 
    summarise(degree_level = n(),
              n_mm         = sum(network_type == "mm"),
              n_po         = sum(network_type == "po"),
              n_oneway     = sum(is_oneway),
              n_twoway     = sum(!is_oneway),
              .groups      = "drop") %>% 
    filter(degree_level >= 3) %>% 
    mutate(oneway_weight = case_when(
      n_oneway == 0                ~ 1,
      n_oneway > 0 & n_twoway > 0  ~ 0.5,
      n_oneway > 0 & n_twoway == 0 ~ 0.25,
      TRUE                         ~ 1
    ),
    intersection_type = case_when(
      n_mm > 0             ~ "mm",
      n_mm == 0 & n_po > 0 ~ "po"
    ))
  
  # nodes
  tile_nodes = tile_sfnet %>% 
    activate("nodes") %>% 
    st_as_sf() %>% 
    mutate(node_id = row_number())
  
  tile_intersections = tile_nodes %>% 
    inner_join(node_summary, by = "node_id")
  
  # IMPORTANT:
  # keep only points inside ORIGINAL tile,
  # not the 500m buffer
  tile_intersections = tile_intersections[lengths(st_within(tile_intersections, tile)) > 0, ]
  
  # save immediately
  saveRDS(tile_intersections,
          sprintf("data/walkability index/intersection_tiles/tile_%04d.rds", i))
  
  # remove large temporary objects
  rm(tile_network, tile_sfnet, tile_edges, edge_table, edge_from, edge_to,
     node_edge_levels, node_summary, tile_nodes, tile_intersections)
  
  gc()
}

#------------------------------------------------------
#reassemble the tiles
#------------------------------------------------------
tile_files = list.files("data/walkability index/intersection_tiles",
                        pattern = "\\.rds$", full.names = TRUE)

UK_intersections_corrected = tile_files %>% 
  lapply(readRDS) %>% 
  bind_rows()

nrow(UK_intersections_corrected)

UK_intersections_corrected %>% 
  st_drop_geometry() %>% 
  count(degree_level, intersection_type, sort = TRUE)

UK_intersections_corrected = UK_intersections_corrected %>% 
  mutate(degree_weight = case_when(
    degree_level == 3 ~ 0.667,
    degree_level >= 4 ~ 1
  ))

#======================================================
#load the LSOA21
#======================================================
LSOA21EW = read_sf("data/walkability index/boundaries/Lower_layer_Super_Output_Areas_December_2021_Boundaries_EW_BGC_V5.gpkg")

LSOA21E = LSOA21EW %>% 
  filter(str_starts(LSOA21CD, "E"))

#------------------------------------------------------
#make sure both are in the same CRS
#------------------------------------------------------
st_crs(UK_intersections_corrected)
st_crs(LSOA21E)

LSOA21E = st_transform(LSOA21E, st_crs(UK_intersections_corrected))

LSOA21E = LSOA21E %>% 
  mutate(area_m2  = as.numeric(st_area(.)),
         area_km2 = area_m2 / 1e6)

#------------------------------------------------------
#spatially join
#------------------------------------------------------
UK_intersections_LSOA = st_join(UK_intersections_corrected,
                                LSOA21E %>% select(LSOA21CD),
                                join = st_within,
                                left = TRUE)

saveRDS(UK_intersections_LSOA, "data/processed/England_intersections_with_LSOA.rds")

#------------------------------------------------------
#check assignment
#------------------------------------------------------
UK_intersections_LSOA %>% 
  st_drop_geometry() %>% 
  summarise(total      = n(),
            assigned   = sum(!is.na(LSOA21CD)),
            unassigned = sum(is.na(LSOA21CD)))

check = LSOA21E %>% filter(LSOA21CD %in% c("E01003629", "E01003730"))

tmap_mode("view")
tm_shape(check) + tm_borders(col = "red") +
  tm_shape(UK_intersections_corrected[lengths(st_intersects(UK_intersections_corrected, st_buffer(check, 100))) > 0, ]) +
  tm_dots()

#======================================================
#D3b intersection density
#======================================================
UK_d3b = UK_intersections_LSOA %>% 
  st_drop_geometry() %>% 
  filter(!is.na(LSOA21CD)) %>% 
  group_by(LSOA21CD) %>% 
  summarise(D3bmm3  = sum(oneway_weight[intersection_type == "mm" & degree_level == 3], na.rm = TRUE),
            D3bmm4  = sum(oneway_weight[intersection_type == "mm" & degree_level >= 4], na.rm = TRUE),
            D3bpo3  = sum(oneway_weight[intersection_type == "po" & degree_level == 3], na.rm = TRUE),
            D3bpo4  = sum(oneway_weight[intersection_type == "po" & degree_level >= 4], na.rm = TRUE),
            .groups = "drop") %>% 
  mutate(D3b = D3bmm3*0.0667 + D3bmm4 + D3bpo3*0.667 + D3bpo4) %>% 
  select(-D3bmm3, -D3bmm4, -D3bpo3, -D3bpo4) %>% 
  right_join(LSOA21E, by = "LSOA21CD") %>% 
  mutate(D3b       = ifelse(is.na(D3b), 0, D3b),
         D3b_final = D3b/area_km2)

summary(UK_d3b$D3b_final)

saveRDS(UK_d3b, "data/processed/01_England_D3b.rds")

UK_d3b = readRDS("data/processed/01_England_D3b.rds")

#======================================================
#map
#======================================================
tmap_mode("plot")
map = tm_shape(st_as_sf(UK_d3b)) +
  tm_polygons(
    fill       = "D3b_final",
    fill.scale = tm_scale_intervals(
      breaks = quantile(UK_d3b$D3b_final,
                        probs = c(0, 0.25, 0.5, 0.75, 0.9, 0.95, 0.975, 0.99, 0.999, 1),
                        na.rm = TRUE),
      values = "Blues"
    ),
    col         = "grey90",   # or any fixed colour
    col_alpha   = 0,          # fully transparent border
    lwd         = 0.05,
    fill.legend = tm_legend("Intersection density/km²", frame = FALSE)
  ) +
  tm_layout(
    frame           = FALSE,
    legend.position = c("right", "top"),
    legend.frame    = FALSE,
    inner.margins   = c(0.1, 0.00, 0.03, 0.15)
  ) +
  tm_title("Pedestrian-oriented Street Intersection Density in England") +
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

tmap_save(map, "figs/D3b_england.png", dpi = 1600)
