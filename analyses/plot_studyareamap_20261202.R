library(tidyverse)
library(sf)

sf_use_s2(FALSE) # fixes some bugs with projecting and transforming spatial layers

gis_path = "inputs"
plot_dir = file.path("output", "MS_Figures")

PLOT_CRS = "ESRI:102009"

# Read in BBS shapefile and derive Canada and US regions ----

state_province_bcr = st_read(file.path(gis_path, "BCR_New_StateProvince_BBS.shp"))

states_provinces = state_province_bcr %>%
  st_transform(PLOT_CRS) %>%
  dplyr::select(COUNTRY, PROVINCE_S) %>%
  dplyr::filter(COUNTRY %in% c("CANADA", "USA")) %>% # don't need Mexican BCRs for this map
  group_by(COUNTRY, PROVINCE_S) %>%
  summarize

# Read in boreal forest (within Canada) boundary ----

global_boreal = st_read(file.path(gis_path, "Boreal_Forest.shp"))

## Get outline of Canada ----

canada_provinces = states_provinces %>%
  dplyr::filter(COUNTRY == "CANADA")
canada_provinces_cast = canada_provinces %>%
  st_transform(st_crs(global_boreal)) %>%
  st_collection_extract("POLYGON")

# have to transform back and forth because transforming global_boreal to PLOT_CRS right away gives crappy results
boreal_forest_canada = st_intersection(global_boreal, canada_provinces_cast) %>%
  st_transform(PLOT_CRS)

# Read in boreal caribou range polygon ----

boreal_caribou_range = st_read(file.path(gis_path, "boreal_caribou_ranges.gpkg")) %>%
  st_transform(PLOT_CRS)
boreal_caribou_range_cl = st_crop(boreal_caribou_range, boreal_forest_canada)

# Plot ----

## Crop states & provinces file to Canadian range and remove Alaska ----
states_provinces_plot = states_provinces %>%
  dplyr::filter(PROVINCE_S != "ALASKA") %>%
  st_crop(boreal_forest_canada)

province_labels = data.frame(code = c("YT", "NT", "NU", "BC", "AB", "SK", "MB", "ON", "QC", "NL"),
                             lon = c(-1995553, -797023, -161141, -1722266, -1297154, -593397, -36108, 581912, 1507156, 2668177),
                             lat = c(2970689, 2415185, 2229422, 2279435, 1800737, 1790020, 1854323, 1347046, 1497086, 1532810))

p = ggplot() + 
  geom_sf(data = states_provinces_plot, color = "#CCCCCC", fill = "white") +
  geom_sf(data = boreal_forest_canada, color = "white", fill = "#00ac70") +
  geom_sf(data = boreal_caribou_range_cl, color = "black", fill = "#FFFFFF00") +
  geom_text(data = province_labels, aes(label = code, x = lon, y = lat), color = "white", size = 3) + 
  labs(x = "Longitude (degrees)", y = "Latitude (degrees)") + 
  theme_bw()

WRITE = TRUE
TODAY = format(Sys.time(), "%Y%m%d")

if (WRITE) ggsave(plot = p, filename = file.path(plot_dir, paste0("Fig01_studyarea_", TODAY, ".png")), width = 2500, height = 1500, units = "px")
