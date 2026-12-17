library(tidyverse)
library(terra)
library(tidyterra)
library(sf)

sf_use_s2(FALSE) # fixes some bugs with projecting and transforming spatial layers

gis_path = "inputs"
plot_dir = file.path("output", "MS_Figures")

PLOT_CRS = "ESRI:102009"

# Read in all spatial layers required to make the plot ----

## States and provinces ----

state_province_bcr = st_read(file.path(gis_path, "BCR_New_StateProvince_BBS.shp"))

states_provinces = state_province_bcr %>%
  st_transform(PLOT_CRS) %>%
  dplyr::select(COUNTRY, PROVINCE_S) %>%
  dplyr::filter(COUNTRY %in% c("CANADA", "USA")) %>% # don't need Mexican BCRs for this map
  group_by(COUNTRY, PROVINCE_S) %>%
  summarize

## Read in Canadian boreal forest layer ----

global_boreal = st_read(file.path(gis_path, "Boreal_Forest.shp"))

canada_provinces = states_provinces %>%
  dplyr::filter(COUNTRY == "CANADA")
canada_provinces_cast = canada_provinces %>%
  st_transform(st_crs(global_boreal)) %>%
  st_collection_extract("POLYGON")

# have to transform back and forth because transforming global_boreal to PLOT_CRS right away gives crappy results
boreal_forest_canada = st_intersection(global_boreal, canada_provinces_cast) %>%
  st_transform(PLOT_CRS)

states_provinces_plot = states_provinces %>%
  dplyr::filter(PROVINCE_S != "ALASKA") %>%
  st_crop(boreal_forest_canada)
state_province_ext = st_bbox(states_provinces_plot)

## Disturbance layer ----

r_disturb = rast(file.path(gis_path, "modified", "disturbEW2_boreal_projected.tif"))

### Crop to boreal forest extent ----
boreal_forest_canada_v = vect(boreal_forest_canada)

r_disturb_crop = r_disturb %>%
  terra::project(PLOT_CRS) %>%
  crop(boreal_forest_canada_v, mask = TRUE)

# Plot it ----

p_disturb = ggplot() +
  geom_sf(data = states_provinces_plot, color = "#CCCCCC", fill = "white") +
  geom_spatraster(data = r_disturb_crop) +
  coord_sf(x = state_province_ext[c(1, 3)], y = state_province_ext[c(2, 4)], expand = FALSE) +
  scale_fill_viridis_c(option = "F", 
                       na.value = "#FFFFFF00",
                       limits = c(0, 100), 
                       breaks = seq(0, 100, length.out = 5)) +
  labs(x = "Longitude (degrees)", 
       y = "Latitude (degrees)", 
       fill = "Anthropogenic disturbance (% of max. value)") + 
  theme_bw() + 
  theme(legend.position = "bottom")

# Write to file ----
WRITE = TRUE
TODAY = format(Sys.time(), "%Y%m%d")

if (WRITE) {
  ggsave(plot = p_disturb, 
         filename = file.path(plot_dir, paste0("FigA1_1_disturbance_", TODAY, ".png")), 
         height = 1500, width = 2500, units = "px")
}
