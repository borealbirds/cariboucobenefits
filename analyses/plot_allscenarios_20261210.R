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

# Load in all the necessary input layers ----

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

states_provinces_plot = states_provinces %>%
  dplyr::filter(PROVINCE_S != "ALASKA") %>%
  st_crop(boreal_forest_canada)
state_province_ext = st_bbox(states_provinces_plot)

### Crop boreal caribou range ----

boreal_caribou_range_cl = st_intersection(boreal_caribou_range, boreal_forest_canada)

# Get the list of prioritization files we want to plot ----

all_prioritization_runs = list.dirs(zonation_dir, full.names = TRUE, recursive = FALSE)

prioritization_files = data.frame(dir = all_prioritization_runs) %>%
  mutate(prioritization_name = str_split_i(dir, "/", -1),
         method = str_split_i(prioritization_name, "_", 1),
         ecol_assoc = str_split_i(prioritization_name, "_", 2),
         atrisk_priority = str_split_i(prioritization_name, "_", 3),
         admin_units = str_split_i(prioritization_name, "_", 4),
         cost = str_split_i(prioritization_name, "_", 5),
         ea_label = recode_values(ecol_assoc,
                                  "borealforest" ~ "Boreal forest species",
                                  "wetland" ~ "Wetland species",
                                  default = "All species"),
         plot_title = paste0(ea_label,
                             "; ",
                             method,
                             ifelse(atrisk_priority == "higher", " + P", ""),
                             ifelse(admin_units == "byprovince", " + A", ""),
                             ifelse(cost == "yes", " + D", ""))) %>%
  # sort for right order when plotting
  arrange(ea_label,
          desc(method),
          atrisk_priority,
          desc(admin_units),
          cost) %>%
  mutate(plot_order = seq_len(n()))

# Plot all (making a giant list) ----

## Helper function to read priority rasters when the administrative unit setting is enabled ----
read_priority_raster = function(dir) {
  
  all_sub_dirs = list.dirs(dir, recursive = FALSE, full.names = FALSE)
  area_dirs = str_detect(all_sub_dirs, "^area")
  
  if (any(area_dirs)) {
    area_dirs_only = all_sub_dirs[area_dirs]
    all_subregion_paths = file.path(dir, area_dirs_only, "output", "merged_rankmap.tif")
    all_subregion_rasters = do.call(c, lapply(all_subregion_paths, rast))
    r = sum(all_subregion_rasters, na.rm = TRUE)
  } else {
    r = rast(file.path(dir, "output", "rankmap.tif"))
  }
  
  r
  
}

## Plotting ----
all_prior_plots = lapply(seq_len(nrow(prioritization_files)), function(row) {
  
  this_prioritization = prioritization_files[row, ]
  this_plot_title = this_prioritization$plot_title
  
  r_this = read_priority_raster(this_prioritization$dir)
  
  ggplot() +
    geom_sf(data = states_provinces_plot, color = "#CCCCCC", fill = "white") +
    geom_spatraster(data = r_this) +
    geom_sf(data = boreal_caribou_range_cl, color = "black", fill = "#FFFFFF00") +
    coord_sf(x = state_province_ext[c(1, 3)], y = state_province_ext[c(2, 4)], expand = FALSE) +
    scale_fill_viridis_c(option = "D", direction = -1, na.value = "#FFFFFF00", limits = c(0, 1), breaks = seq(0, 1, by = 1 / 5)) +
    labs(x = "Longitude (degrees)", y = "Latitude (degrees)", title = this_plot_title, fill = "Conservation priority") + 
    theme_bw() + 
    theme(legend.position = "none")
  
})

# Write plots to PNG as batches of 8 maps ----

## Get shared legend ----
plot_with_legend_grob = ggplotGrob(all_prior_plots[[1]] + theme(legend.position = "bottom", 
                                                                legend.box = "horizontal",
                                                                legend.key.width = unit(3, "cm"),
                                                                legend.title = element_text(size = 14)))
shared_legend = plot_with_legend_grob$grobs[[grep("^guide-box", sapply(plot_with_legend_grob$grobs, \(x) x$name))[1]]]

## One page at a time, write files
WRITE = TRUE
TODAY = format(Sys.time(), "%Y%m%d")

n_plots_per_page = 8

n_plots = length(all_prior_plots)
n_pages = ceiling(n_plots / n_plots_per_page)

for (pg in seq_len(n_pages)) {
  
  these_plot_inds = seq(n_plots_per_page * (pg - 1) + 1, min(pg * n_plots_per_page, n_plots))
  
  these_plots_combined = arrangeGrob(grobs = all_prior_plots[these_plot_inds], ncol = 2)
  these_combined_w_legend = arrangeGrob(grobs = list(these_plots_combined, shared_legend), 
                                        nrow = 2, heights = c(n_plots_per_page * 1.5, 1))
  
  if (WRITE) {
    ggsave(plot = these_combined_w_legend, 
           filename = file.path(plot_dir, paste0("FigA2_1_allmaps_pg", pg, "_", TODAY, ".png")), 
           height = 3250, width = 2500, units = "px")
  }
  
}
