library(tidyverse)
library(terra)
library(tidyterra)
library(gridExtra)
library(sf)

sf_use_s2(FALSE) # fixes some bugs with projecting and transforming spatial layers

gis_path = "inputs"
plot_dir = file.path("output", "MS_Figures")
zonation_dir = file.path("output", "zonation_fits")

PLOT_CRS = "ESRI:102009"

# Read all the input layers ----

## States and provinces ----

state_province_bcr = st_read(file.path(gis_path, "BCR_New_StateProvince_BBS.shp"))

states_provinces = state_province_bcr %>%
  st_transform(PLOT_CRS) %>%
  dplyr::select(COUNTRY, PROVINCE_S) %>%
  dplyr::filter(COUNTRY %in% c("CANADA", "USA")) %>% # don't need Mexican BCRs for this map
  group_by(COUNTRY, PROVINCE_S) %>%
  summarize

## Boreal caribou range ----

boreal_caribou_range = st_read(file.path(gis_path, "boreal_caribou_ranges.gpkg")) %>%
  st_transform(PLOT_CRS)

### Read in Canadian boreal forest layer to crop caribou range ----

global_boreal = st_read(file.path(gis_path, "Boreal_Forest.shp"))

canada_provinces = states_provinces %>%
  dplyr::filter(COUNTRY == "CANADA")
canada_provinces_cast = canada_provinces %>%
  st_transform(st_crs(global_boreal)) %>%
  st_collection_extract("POLYGON")

# have to transform back and forth because transforming global_boreal to PLOT_CRS right away gives crappy results
boreal_forest_canada = st_intersection(global_boreal, canada_provinces_cast) %>%
  st_transform(PLOT_CRS)

### Crop boreal caribou range ----

boreal_caribou_range_cl = st_intersection(boreal_caribou_range, boreal_forest_canada)

## Prioritization layers ----

all_scenarios = list.dirs(zonation_dir, full.names = TRUE, recursive = FALSE)
scenario_filter_pattern = "_all_equal_combined_" # only consider scenarios that match this pattern
scenarios_to_plot = all_scenarios[str_detect(all_scenarios, scenario_filter_pattern)]

# Plot ----

states_provinces_plot = states_provinces %>%
  dplyr::filter(PROVINCE_S != "ALASKA") %>%
  st_crop(boreal_forest_canada)

state_province_ext = st_bbox(states_provinces_plot)

scenario_order = data.frame(dir = scenarios_to_plot) %>%
  # remove directory path
  mutate(scen_name = str_split_i(dir, "/", -1),
         ecological_association = str_split_i(scen_name, "_", 2),
         ecol_assoc_name = recode_values(ecological_association,
                                         "borealforest" ~ "Boreal forest species",
                                         "wetland" ~ "Wetland species",
                                         default = "All species"),
         ecol_assoc_fct = factor(ecological_association, levels = c("all", "borealforest", "wetland")),
         prioritization_method = str_split_i(scen_name, "_", 1),
         prior_method_name = recode_values(prioritization_method,
                                           "CAZ" ~ "Representation-focused",
                                           default = "Diversity-focused"),
         prior_method_fct = factor(prioritization_method, levels = c("CAZ", "ABF")),
         cost_included = str_split_i(scen_name, "_", 5),
         cost_name = recode_values(cost_included,
                                   "yes" ~ "with disturbance",
                                   default = "without disturbance"),
         cost_included_fct = factor(cost_included,
                                    levels = c("no", "yes"))) %>%
  # Arrange by plot order; arrangeGrob fills in by one row at a time, so goes a), d), b), e), ...
  arrange(prior_method_fct, cost_included_fct) %>%
  mutate(plot_order = seq_len(n()),
         plot_title = paste0(letters[plot_order], ") ", prior_method_name, ", ", cost_name))

p_all_list = lapply(seq_len(nrow(scenario_order)), function(index) {
  
  scen = scenario_order$dir[index]
  
  message("beginning ", scen)
  
  scen_name = scenario_order$scenario_name[index]
  this_ecol_assoc = scenario_order$ecological_association[index]
  this_prioritization_method = scenario_order$prioritization_method[index]
  this_plot_title = scenario_order$plot_title[index]
  raster_path = file.path(scen, "output", "rankmap.tif")
  
  r_prioritization = rast(raster_path) %>%
    terra::project(PLOT_CRS)
  
  ggplot() +
    geom_sf(data = states_provinces_plot, color = "#CCCCCC", fill = "white") +
    geom_spatraster(data = r_prioritization) +
    geom_sf(data = boreal_caribou_range_cl, color = "black", fill = "#FFFFFF00") +
    coord_sf(x = state_province_ext[c(1, 3)], y = state_province_ext[c(2, 4)], expand = FALSE) +
    scale_fill_viridis_c(option = "D", direction = -1, na.value = "#FFFFFF00", limits = c(0, 1), breaks = seq(0, 1, by = 1 / 5)) +
    labs(x = "Longitude (degrees)", y = "Latitude (degrees)", title = this_plot_title, fill = "Conservation priority") + 
    theme_bw() + 
    theme(legend.position = "none")
  
})

## Arrange and write ----

plot_with_legend_grob = ggplotGrob(p_all_list[[1]] + theme(legend.position = "bottom", 
                                                           legend.box = "horizontal",
                                                           legend.key.width = unit(3, "cm"),
                                                           legend.title = element_text(size = 14)))
shared_legend = plot_with_legend_grob$grobs[[grep("^guide-box", sapply(plot_with_legend_grob$grobs, \(x) x$name))[1]]]

p_combined = arrangeGrob(grobs = p_all_list, ncol = 2)
p_combined_with_legend = arrangeGrob(grobs = list(p_combined, shared_legend), nrow = 2, heights = c(length(p_all_list) * 1.5, 1))

WRITE = TRUE
TODAY = format(Sys.time(), "%Y%m%d")

if (WRITE) {
  ggsave(plot = p_combined_with_legend, 
         filename = file.path(plot_dir, paste0("Fig5_disturb_maps_", TODAY, ".png")), 
         height = 2000, width = 3000, units = "px")
}
