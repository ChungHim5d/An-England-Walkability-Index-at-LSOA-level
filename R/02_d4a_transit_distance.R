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
#load stops, boundaries and population centroids
#======================================================
transit_stop = read_csv("data/walkability index/transit_stops/Stops.csv")
LSOA_21_EW = read_sf("data/walkability index/boundaries/Lower_layer_Super_Output_Areas_December_2021_Boundaries_EW_BGC_V5.gpkg")
LSOA_21_EWcetriod = read_sf("data/walkability index/transit_stops/LSOA_PopCentroids_EW_2021_V4_.gpkg")

head(transit_stop)
head(LSOA_21_EW)
head(LSOA_21_EWcetriod)

#------------------------------------------------------
#check how many type of transit stop there
#------------------------------------------------------
transit_stop %>% 
  count(StopType, sort = TRUE)

#------------------------------------------------------
#filter entrance
#------------------------------------------------------
transit_stop_filtered = transit_stop %>% 
  filter(StopType %in% c(
    "BCT",  # On-street bus/coach/tram stop
    "BCS",  # Bus/coach station bay
    "BCQ",  # Variable bus/coach station bay
    "BCE",  # Bus/coach station entrance
    "RSE",  # Rail station entrance
    "RLY",  # Rail station access area
    "TMU",  # Tram/metro/underground entrance
    "MET",  # Tram/metro/underground access area
    "FTD",  # Ferry terminal/dock entrance
    "FER"   # Ferry/port access area
  ))

#------------------------------------------------------
#check if they active or not
#------------------------------------------------------
transit_stop_filtered %>% 
  count(Status, sort = TRUE)

#------------------------------------------------------
#filter to active
#------------------------------------------------------
transit_stop_filtered = transit_stop_filtered %>% 
  filter(Status == "active")

#------------------------------------------------------
#into sf object
#------------------------------------------------------
transit_stop_sf = transit_stop_filtered %>% 
  filter(!is.na(Longitude), !is.na(Latitude)) %>% 
  st_as_sf(coords = c("Longitude", "Latitude"), crs = 4326, remove = FALSE)

transit_stop_sf = transit_stop_sf %>% 
  st_transform(27700)

#======================================================
#dist = 1207m is three quarter mile
#0.75mile *1609.34 = 1207m
#======================================================
#------------------------------------------------------
#filter LSOA_21_EWcetriod to england only
#------------------------------------------------------
LSOA_21_Ecetriod = LSOA_21_EWcetriod %>% 
  filter(str_starts(LSOA21CD, "E"))

nearest_idx = st_nearest_feature(LSOA_21_Ecetriod, transit_stop_sf)

start = Sys.time()
candidate_stops = st_distance(st_geometry(LSOA_21_Ecetriod),
                              st_geometry(transit_stop_sf[nearest_idx, ]),
                              by_element = TRUE)
end = Sys.time()

end-start

LSOA_21_Ecetriod = LSOA_21_Ecetriod %>% 
  mutate(d4a          = as.numeric(candidate_stops),
         nearest_stop = transit_stop_sf$CommonName[nearest_idx],
         nearest_type = transit_stop_sf$StopType[nearest_idx])

summary(candidate_stops)

sum(as.numeric(candidate_stops) > 1207)
mean(as.numeric(candidate_stops) > 1207) * 100

#======================================================
#calucalte the nearest 5 points to the centriod instrad of a search
#this will be more efficient
#======================================================
library(nngeo)

knn = st_nn(LSOA_21_Ecetriod, transit_stop_sf, k = 5, returnDist = TRUE, progress = TRUE)

pairs = tibble(
  lsoa_row    = rep(seq_along(knn$nn), lengths(knn$nn)),
  stop_row    = unlist(knn$nn),
  euclid      = unlist(knn$dist),
  LSOA21CD    = LSOA_21_Ecetriod$LSOA21CD[lsoa_row],
  origin_geom = st_geometry(LSOA_21_Ecetriod)[lsoa_row],
  dest_geom   = st_geometry(transit_stop_sf)[stop_row],
  from_x      = st_coordinates(LSOA_21_Ecetriod)[lsoa_row, 1],
  from_y      = st_coordinates(LSOA_21_Ecetriod)[lsoa_row, 2],
  to_x        = st_coordinates(transit_stop_sf)[stop_row, 1],
  to_y        = st_coordinates(transit_stop_sf)[stop_row, 2]
)

#======================================================
#Install/load the current osrm package:
# install.packages("osrm")
#======================================================
library(sf)
library(dplyr)
library(tibble)
library(purrr)
library(osrm)
library(future)
library(furrr)

packageVersion("osrm")

options(osrm.server  = "http://127.0.0.1:5000/",
        osrm.profile = "foot")

#------------------------------------------------------
#Select the first LSOA and its candidate stops
#------------------------------------------------------
library(tibble)

# Minimal candidate-pair table
pair_index = pairs %>% 
  transmute(pair_row = row_number(),
            lsoa_row,
            stop_row,
            LSOA21CD,
            candidate_rank = ave(seq_along(lsoa_row), lsoa_row, FUN = seq_along),
            euclidean_m    = as.numeric(euclid))

# Keep only identifiers and geometry
lsoa_route_pts = LSOA_21_Ecetriod %>% 
  select(LSOA21CD)

stop_route_pts = transit_stop_sf %>% 
  select(ATCOCode, CommonName, StopType)

# Index the five candidate rows belonging to each LSOA
pair_rows_by_lsoa = split(seq_len(nrow(pair_index)), pair_index$lsoa_row)

all_lsoa_rows = sort(unique(pair_index$lsoa_row))

length(all_lsoa_rows)
nrow(pair_index)

#------------------------------------------------------
#route one lsoa to its five candidate stops
#------------------------------------------------------
route_one_lsoa = function(lsoa_row_i) {
  
  pair_rows = pair_rows_by_lsoa[[as.character(lsoa_row_i)]]
  
  candidate_data = pair_index[pair_rows, ]
  stop_rows = candidate_data$stop_row
  
  src = lsoa_route_pts[lsoa_row_i, "LSOA21CD"]
  
  dst = stop_route_pts[stop_rows, c("ATCOCode", "CommonName", "StopType")]
  
  # Convert tibble-based sf objects to base data-frame sf objects
  # because osrmTable uses row names as identifiers
  src = st_as_sf(as.data.frame(src))
  dst = st_as_sf(as.data.frame(dst))
  
  # OSRM requires unique row names
  source_id = as.character(src$LSOA21CD[[1]])
  
  destination_id = as.character(dst$ATCOCode)
  
  missing_id = is.na(destination_id) | destination_id == ""
  
  destination_id[missing_id] = paste0("stop_", stop_rows[missing_id])
  
  destination_id = make.unique(destination_id)
  
  rownames(src) = source_id
  rownames(dst) = destination_id
  
  tryCatch({
    
    table_result = osrmTable(src = src, dst = dst, measure = "distance",
                             osrm.server  = "http://127.0.0.1:5000/",
                             osrm.profile = "foot")
    
    # Distance along the distance-optimised pedestrian network
    network_m = as.numeric(table_result$distances[1, ])
    
    # Convert OSRM's snapped coordinates into British National Grid
    src_snapped = table_result$sources %>% 
      rownames_to_column("id") %>% 
      st_as_sf(coords = c("lon", "lat"), crs = 4326) %>% 
      st_transform(27700)
    
    dst_snapped = table_result$destinations %>% 
      rownames_to_column("id") %>% 
      st_as_sf(coords = c("lon", "lat"), crs = 4326) %>% 
      st_transform(27700)
    
    origin_snap_m = as.numeric(
      st_distance(st_geometry(src), st_geometry(src_snapped), by_element = TRUE)
    )
    
    destination_snap_m = as.numeric(
      st_distance(st_geometry(dst), st_geometry(dst_snapped), by_element = TRUE)
    )
    
    walking_total_m = network_m + origin_snap_m + destination_snap_m
    
    tibble(pair_row           = candidate_data$pair_row,
           lsoa_row           = candidate_data$lsoa_row,
           LSOA21CD           = candidate_data$LSOA21CD,
           candidate_rank     = candidate_data$candidate_rank,
           stop_row           = stop_rows,
           ATCOCode           = as.character(dst$ATCOCode),
           stop_name          = as.character(dst$CommonName),
           stop_type          = as.character(dst$StopType),
           euclidean_m        = candidate_data$euclidean_m,
           network_m          = network_m,
           origin_snap_m      = rep(origin_snap_m, length(pair_rows)),
           destination_snap_m = destination_snap_m,
           walking_total_m    = walking_total_m,
           routing_error      = NA_character_)
    
  }, error = function(e) {
    
    # Retain unsuccessful candidates for later diagnosis
    tibble(pair_row           = candidate_data$pair_row,
           lsoa_row           = candidate_data$lsoa_row,
           LSOA21CD           = candidate_data$LSOA21CD,
           candidate_rank     = candidate_data$candidate_rank,
           stop_row           = stop_rows,
           ATCOCode           = as.character(dst$ATCOCode),
           stop_name          = as.character(dst$CommonName),
           stop_type          = as.character(dst$StopType),
           euclidean_m        = candidate_data$euclidean_m,
           network_m          = NA_real_,
           origin_snap_m      = NA_real_,
           destination_snap_m = NA_real_,
           walking_total_m    = NA_real_,
           routing_error      = conditionMessage(e))
  })
}

d4a_results = LSOA_21_Ecetriod %>% 
  select(LSOA21CD) %>% 
  left_join(d4a_minimum %>% st_drop_geometry(), by = "LSOA21CD")

#------------------------------------------------------
#test on a single lsoa
#------------------------------------------------------
function_test = route_one_lsoa(all_lsoa_rows[[1]])

function_test %>% 
  select(LSOA21CD, stop_name, network_m, origin_snap_m,
         destination_snap_m, walking_total_m, routing_error) %>% 
  arrange(walking_total_m)

#======================================================
# FULL ROUTING RUN
#======================================================
chunk_directory = file.path("output", "d4a_osrm_chunks_k5")

dir.create(chunk_directory, recursive = TRUE, showWarnings = FALSE)

chunk_size = 500L

lsoa_chunks = split(all_lsoa_rows, ceiling(seq_along(all_lsoa_rows) / chunk_size))

length(lsoa_chunks)

plan(multisession, workers = 3)

full_run_start = Sys.time()

for (chunk_number in seq_along(lsoa_chunks)) {
  
  chunk_file = file.path(chunk_directory, sprintf("d4a_chunk_%04d.rds", chunk_number))
  
  if (file.exists(chunk_file)) {
    
    message("Skipping completed chunk ", chunk_number, " of ", length(lsoa_chunks))
    
    next
  }
  
  message("Starting chunk ", chunk_number, " of ", length(lsoa_chunks), " at ", Sys.time())
  
  chunk_result = future_map_dfr(
    lsoa_chunks[[chunk_number]],
    route_one_lsoa,
    .options = furrr_options(packages = c("sf", "dplyr", "tibble", "osrm"))
  )
  
  saveRDS(chunk_result, chunk_file, compress = FALSE)
  
  message("Saved chunk ", chunk_number, " of ", length(lsoa_chunks), " at ", Sys.time())
  
  rm(chunk_result)
  gc()
}

full_run_end = Sys.time()

plan(sequential)

full_run_end - full_run_start

#======================================================
# COMBINE CHECKPOINT FILES
#======================================================
chunk_files = list.files(chunk_directory,
                         pattern = "^d4a_chunk_[0-9]{4}\\.rds$",
                         full.names = TRUE) %>% 
  sort()

candidate_routes = map_dfr(chunk_files, readRDS)

nrow(candidate_routes)
nrow(pair_index)

#======================================================
# SELECT MINIMUM WALKING DISTANCE
#======================================================
d4a_minimum = candidate_routes %>% 
  filter(!is.na(walking_total_m)) %>% 
  group_by(LSOA21CD) %>% 
  slice_min(walking_total_m, n = 1, with_ties = FALSE) %>% 
  ungroup() %>% 
  rename(d4a_m = walking_total_m)

d4a_results = LSOA_21_Ecetriod %>% 
  select(LSOA21CD) %>% 
  left_join(d4a_minimum, by = "LSOA21CD")

write_rds(d4a_results, "data/processed/02_England_proximity")