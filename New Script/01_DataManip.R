rm(list=ls(all=TRUE))

# Run from the repository root or from within New Script
if (basename(getwd()) != "New Script") setwd("New Script")

# Create directories in New Script if they don't already exist
new_dirs <- c("Data", "Output", "Output/Plots")
for (d in new_dirs) {
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
}

####Source Scripts

#Load Library
#This should be move to a 0_source scripts folder along with any stand along functions
library(naturecounts)
library(tidyverse)
library(sf)
library(leaflet)

#Create direcotries in New Scripts folder if they don't already exisit
out.dir <- "Output"
data.dir <- "Data"
plot.dir <- file.path(out.dir, "Plots")

####End Sources Scripts

####
#Load Data from NatureCounts 
MMPBirds <- nc_data_dl(collections = "MMPBIRDS", username = "dethier", info = "Danielle updating MMP codeset", fields_set = "extended")
#Save a copy in the output directory
write_csv(MMPBirds, file.path(data.dir, "MMPBIRDS.csv"))
#Read the saved copy from the data directory
MMPBirds <- read_csv(file.path(data.dir, "MMPBIRDS.csv"))

#Section 1: Build the map the station level data. 

#Assign Route level data to BCR, Basin, and Coastal 

# Route-level coordinates: mean of station coordinates within each route
routes <- MMPBirds |>
  group_by(RouteIdentifier) |>
  summarise(
    latitude = mean(DecimalLatitude),
    longitude = mean(DecimalLongitude),
    n_stations = n_distinct(SiteCode),
    .groups = "drop"
  ) |>
  arrange(RouteIdentifier)

# Station coordinates
station <- MMPBirds |>
  group_by(SiteCode, RouteIdentifier) |>
  summarise(
    latitude = mean(DecimalLatitude),
    longitude = mean(DecimalLongitude),
    .groups = "drop"
  ) |>
  arrange(SiteCode)


# Great Lakes subbasins basemap
basin <- st_read(file.path(data.dir, "greatlakes_subbasins_withStLaw.shp"), quiet = TRUE) |>
  st_transform(4326)
# BCR basemap
bcr <- st_read(file.path(data.dir, "BCR2026.shp"), quiet = TRUE)
# Coastal layers: Great Lakes coastal wetlands and Great Lakes shoreline polygons
wet <- st_read(file.path(data.dir, "glcwc_cwi_polygon.shp"), quiet = TRUE) |>
  st_make_valid() |>
  st_transform(st_crs(bcr))
shore <- st_read(file.path(data.dir, "Great Lakes MAP ALL 5.shp"), quiet = TRUE) |>
  st_make_valid() |>
  st_transform(st_crs(bcr))

# Create ponits layer
pts <- st_as_sf(routes, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
pts_bcr_proj <- st_transform(pts, st_crs(bcr))

pts_station <- st_as_sf(station, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
pts_s <- st_transform(pts_station, st_crs(bcr))

# Assign each route to a subbasin and BCR 
subbasin_match <- pts |>
  st_join(basin |> select(subbasin = merge)) |>
  st_drop_geometry()

bcr_match <- pts_bcr_proj |>
  st_join(bcr |> select(bcr, bcr_name = bcr_name_e)) |>
  st_drop_geometry() |>
  # Routes on shared polygon edges match more than one polygon, always with the same BCR
  distinct(RouteIdentifier, .keep_all = TRUE) |>
  select(RouteIdentifier, bcr, bcr_name) |>
  mutate(bcr_assignment = if_else(is.na(bcr), "nearest polygon", "within polygon"))

# Routes outside every BCR polygon take the nearest polygon
miss <- which(is.na(bcr_match$bcr))
if (length(miss) > 0) {
  miss_pts <- pts_bcr_proj[match(bcr_match$RouteIdentifier[miss], pts_bcr_proj$RouteIdentifier), ]
  nearest <- bcr[st_nearest_feature(miss_pts, bcr), ]
  bcr_match$bcr[miss] <- nearest$bcr
  bcr_match$bcr_name[miss] <- nearest$bcr_name_e
}

routes <- subbasin_match |>
  left_join(bcr_match, by = "RouteIdentifier") |> 
  select(-latitude, -longitude)

# Coastal flag: station within 250 m of the Great Lakes shoreline or a coastal wetland
# Lake polygons: a route inside a lake, or within 250 m of it, counts as coastal

coastal_stations <- tibble(
  SiteCode = pts_s$SiteCode,
  coastal = lengths(st_is_within_distance(pts_s, shore, dist = 250)) > 0 |
    lengths(st_is_within_distance(pts_s, wet, dist = 250)) > 0
)
station <- station |>
  left_join(coastal_stations, by = "SiteCode") |> 
  left_join(routes, by="RouteIdentifier")

write_csv(station, file.path(out.dir, "MMP_station_coordinates.csv"))

## Plots of route level data assignment 
bb <- st_bbox(basin)

station_map <- ggplot() +
  geom_sf(data = basin, fill = "grey90", colour = "grey50", linewidth = 0.2) +
  geom_sf(data = pts_s, colour = "darkgreen", size = 0.8) +
  coord_sf(xlim = c(bb$xmin, bb$xmax), ylim = c(bb$ymin, bb$ymax), expand = FALSE) +
  labs(title = "MMP route locations", caption = "Basemap: Great Lakes subbasins") +
  theme_minimal()
station_map

ggsave(file.path(plot.dir, "MMP_station_map.png"), station_map, width = 8, height = 6, dpi = 200)

bcr_wgs <- st_transform(bcr, 4326)

station_map_bcr <- ggplot() +
  geom_sf(data = bcr_wgs, fill = "grey90", colour = "grey50", linewidth = 0.2) +
  geom_sf(data = pts_s, colour = "darkgreen", size = 0.8) +
  coord_sf(xlim = range(c(bb$xmin, bb$xmax, pts$longitude)), ylim = range(c(bb$ymin, bb$ymax, pts$latitude)), expand = FALSE) +
  labs(title = "MMP station locations", caption = "Basemap: Bird Conservation Regions") +
  theme_minimal()
station_map_bcr

ggsave(file.path(plot.dir, "MMP_station_map_bcr.png"), station_map_bcr, width = 8, height = 6, dpi = 200)

# Coastal map: shoreline and coastal wetland polygons, with routes labelled coastal or inland
wet_wgs <- wet |> select(geometry) |> st_transform(4326)
shore_wgs <- shore |> select(geometry) |> st_transform(4326)
pts_coastal <- pts_s |>
  left_join(station |> select(SiteCode, coastal), by = "SiteCode") |>
  mutate(coastal_label = if_else(coastal, "Coastal", "Inland"))

station_map_coastal <- ggplot() +
  geom_sf(data = shore_wgs, aes(fill = "Great Lakes shoreline"), colour = NA) +
  geom_sf(data = wet_wgs, aes(fill = "Coastal wetland"), colour = NA) +
  geom_sf(data = pts_coastal, aes(colour = coastal_label), size = 0.8) +
  scale_fill_manual(values = c("Great Lakes shoreline" = "lightblue", "Coastal wetland" = "forestgreen"), name = NULL) +
  scale_colour_manual(values = c("Coastal" = "red", "Inland" = "black"), name = NULL) +
  coord_sf(xlim = range(c(bb$xmin, bb$xmax, pts$longitude)), ylim = range(c(bb$ymin, bb$ymax, pts$latitude)), expand = FALSE) +
  labs(title = "MMP Stations: coastal and inland", caption = "Coastal = within 250 m of the shoreline or a coastal wetland.") +
  theme_minimal() +
  theme(legend.position = "bottom")
station_map_coastal

ggsave(file.path(plot.dir, "MMP_station_map_coastal.png"), station_map_coastal, width = 8, height = 6, dpi = 200)

# Interactive coastal map (Leaflet), saved as a standalone HTML file
pts_leaf <- pts_coastal |>
  left_join(station |> select(SiteCode, subbasin, bcr, bcr_name), by = "SiteCode") |>
  mutate(popup = paste0(
    "<b>", SiteCode, "</b><br>",
    "Status: ", coastal_label, "<br>",
    "Subbasin: ", subbasin, "<br>",
    "BCR: ", bcr, " ", bcr_name, "<br>"
  )) |>
  st_transform(4326)
# Simplify in metres (BCR Lambert projection) so the HTML file stays a manageable size
shore_leaf <- shore |> st_simplify(dTolerance = 100, preserveTopology = TRUE) |> st_transform(4326)
wet_leaf <- wet |> st_simplify(dTolerance = 50, preserveTopology = TRUE) |> st_transform(4326)

station_leaf <- leaflet() |>
  addProviderTiles("Esri.WorldImagery", group = "Satellite") |>
  addProviderTiles("CartoDB.Positron", group = "Map") |>
  hideGroup("Map") |>
  addPolygons(data = shore_leaf, fillColor = "lightblue", fillOpacity = 0.6, weight = 0, group = "Great Lakes shoreline") |>
  addPolygons(data = wet_leaf, fillColor = "forestgreen", fillOpacity = 0.6, weight = 0, group = "Coastal wetlands") |>
  addCircleMarkers(data = pts_leaf, radius = 4, stroke = FALSE, fillOpacity = 0.9,
                   color = ~ifelse(coastal, "red", "black"), popup = ~popup, label = ~SiteCode, group = "Station") |>
  addLegend(position = "bottomright", colors = c("red", "black", "lightblue", "forestgreen"),
            labels = c("Coastal route", "Inland route", "Great Lakes shoreline", "Coastal wetland"), opacity = 1) |>
  addLayersControl(baseGroups = c("Map", "Satellite"),
                   overlayGroups = c("Station", "Great Lakes shoreline", "Coastal wetlands"),
                   options = layersControlOptions(collapsed = FALSE))

htmlwidgets::saveWidget(station_leaf, file.path(plot.dir, "MMP_station_map_coastal.html"),
                        selfcontained = TRUE, title = "MMP stations: coastal and inland")
station_leaf

#Section 2: Build and summarize the bird station level data

#Read the saved copy from the data directory
MMPBirds <- read_csv(file.path(data.dir, "MMPBIRDS.csv"))
stations<-read.csv(file.path(out.dir, "MMP_station_coordinates.csv"))

#remove data outside a subbasins 
st<-stations |> filter(!is.na(subbasin))
birds<-MMPBirds |> filter(SiteCode %in% st$SiteCode)

#BCRs that are not well sampled over time include 14, 22, 28, 76, 77
#Will retain BCR 12, 13, 23
st<-st |> filter(bcr %in% c("12", "13", "23"))
birds<-birds |> filter(SiteCode %in% st$SiteCode)

#Create events matrix for zero filling, which is done at the station-year level 
Events<-birds |> 
	select(RouteIdentifier, SiteCode, YearCollected, SurveyAreaShape, SurveyAreaSize, CollectorNumber) |> 
	distinct() |> 
	left_join(st, by=c("RouteIdentifier", "SiteCode"))

#sumarize sampling over time
sum<-Events |> group_by(YearCollected) |> summarize(n_station = n_distinct(SiteCode))

#Create the response data, which is the maximum ObservationCount per station-year. 
#Note that the old script removed stations that were only visited once. 
#It actaully looks like the old script is doing a route level analysis with n_stations as an offset
#There is also a presence/absence component. 
#Need to check with Doug to see what he wants done here. 
dat <- birds |>
  group_by(RouteIdentifier, SiteCode, YearCollected, SpeciesCode) |>
  summarise(maxcount = max(ObservationCount, na.rm = TRUE), .groups = "drop")

#Grouping by `CommonName` splits two species codes into two rows each. 
#`MAWR` appears as "Eastern Marsh Wren" and "Marsh Wren,"
#`WILL` as "Prairie Willet" and "Willet." 
#Group by `SpeciesCode` only, and choose one name per code.
species_names <- birds |> distinct(SpeciesCode, CommonName) |> group_by(SpeciesCode) |> slice(1) |> ungroup()
# Swap the slice(1) for a manual pick if you want a specific name for MAWR and WILL

#Create a occupancy column in the data frame
dat<-dat |> mutate(occupancy = ifelse(maxcount>0, 1, 0))
#Zero-fill the dataframe
dat_full <- crossing(Events, SpeciesCode = unique(birds$SpeciesCode)) |>
  left_join(dat, by = c("RouteIdentifier", "SiteCode", "YearCollected", "SpeciesCode")) |>
  mutate(occupancy = replace_na(occupancy, 0), maxcount = replace_na(maxcount, 0))

# Raw occupancy by basin: proportion of sampled station-years with a detection.
# A species detected on any visit counts once for that station-year.
# This assumes unrecorded species were not detected and does not adjust for detection probability.
basin_station_years <- Events |>
  filter(!is.na(subbasin), !is.na(SiteCode), !is.na(YearCollected)) |>
  distinct(RouteIdentifier, SiteCode, YearCollected, subbasin)

# A station-year must belong to only one basin.
if (any((basin_station_years |>
  distinct(SiteCode, YearCollected, subbasin) |>
  count(SiteCode, YearCollected))$n > 1)) {
  stop("Some station-years are assigned to multiple basins; check Events.")
}

events_by_basin <- basin_station_years |>
  distinct(SiteCode, YearCollected, subbasin) |>
  count(subbasin, name = "n_events")

detections_by_basin <- dat |>
  filter(maxcount > 0) |>
  inner_join(basin_station_years, by = c("RouteIdentifier", "SiteCode", "YearCollected")) |>
  distinct(subbasin, SiteCode, YearCollected, SpeciesCode) |>
  count(subbasin, SpeciesCode, name = "n_detections")

basin_occ <- crossing(events_by_basin, SpeciesCode = sort(unique(birds$SpeciesCode))) |>
  left_join(detections_by_basin, by = c("subbasin", "SpeciesCode")) |>
  mutate(occupancy = replace_na(n_detections, 0L) / n_events) |>
  select(subbasin, n_events, SpeciesCode, occupancy) |>
  pivot_wider(names_from = SpeciesCode, values_from = occupancy) |>
  arrange(subbasin)

