library(tidyverse)
library(terra)
library(gridExtra)
library(data.table)
library(sf)
library(tidyterra)

sf_use_s2(FALSE)

gis_path = "inputs"
plot_dir = file.path("output", "MS_Figures")
number_dir = file.path("output", "MS_Numbers")
zonation_dir = file.path("output", "zonation_fits")
input_biodiv_dir = "bam_species"

PLOT_CRS = "ESRI:102009"

# Read in the boreal caribou range file ----

boreal_caribou_range = st_read(file.path(gis_path, "boreal_caribou_ranges.gpkg")) %>%
  st_transform(PLOT_CRS)

## Read in states & provinces ----

state_province_bcr = st_read(file.path(gis_path, "BCR_New_StateProvince_BBS.shp"))

states_provinces = state_province_bcr %>%
  st_transform(PLOT_CRS) %>%
  dplyr::select(COUNTRY, PROVINCE_S) %>%
  dplyr::filter(COUNTRY %in% c("CANADA", "USA")) %>% # don't need Mexican BCRs for this map
  group_by(COUNTRY, PROVINCE_S) %>%
  summarize

canada_provinces = state_province_bcr %>%
  st_transform(PLOT_CRS) %>%
  dplyr::select(COUNTRY, PROVINCE_S) %>%
  dplyr::filter(COUNTRY == "CANADA") %>% # don't need Mexican BCRs for this map
  group_by(COUNTRY, PROVINCE_S) %>%
  summarize

## Read in boreal forest file and crop to Canadian extent only ----
global_boreal = st_read(file.path(gis_path, "Boreal_Forest.shp"))

canada_provinces_cast = canada_provinces %>%
  st_transform(st_crs(global_boreal)) %>%
  st_collection_extract("POLYGON")

boreal_forest_canada = st_intersection(global_boreal, canada_provinces_cast) %>%
  st_transform(PLOT_CRS)

## Crop to only retain parts within Canadian boreal forest ---- 
boreal_caribou_range_cl = st_intersection(boreal_caribou_range, boreal_forest_canada)

## Convert to terra::SpatVector so we can use it with the rasters in subsequent steps ----
r_out_example = rast(file.path(zonation_dir, "CAZ_all_equal_combined_no", "output", "rankmap.tif"))
boreal_caribou_range_cl_v = vect(boreal_caribou_range_cl) %>%
  terra::project(r_out_example)

# Find all the necessary prioritization rasters ----

all_prioritization_runs = list.dirs(zonation_dir, full.names = TRUE, recursive = FALSE)

prioritization_files = data.frame(dir = all_prioritization_runs) %>%
  mutate(prioritization_name = str_split_i(dir, "/", -1),
         method = str_split_i(prioritization_name, "_", 1),
         ecol_assoc = str_split_i(prioritization_name, "_", 2),
         atrisk_priority = str_split_i(prioritization_name, "_", 3),
         admin_units = str_split_i(prioritization_name, "_", 4),
         cost = str_split_i(prioritization_name, "_", 5),
         n_extra_options = (atrisk_priority == "higher") + (admin_units == "byprovince") + (cost == "yes"),
         treatment = paste0(atrisk_priority, "_", admin_units, "_", cost),
         method_label = factor(recode_values(method,
                                             "CAZ" ~ "Representation-focused",
                                             default = "Diversity-focused"), 
                               levels = c("Representation-focused", "Diversity-focused")),
         ea_label = factor(recode_values(ecol_assoc,
                                         "borealforest" ~ "Boreal forest species",
                                         "wetland" ~ "Wetland species",
                                         default = "All species"),
                           levels = c("All species", "Boreal forest species", "Wetland species"))) %>%
  arrange(ea_label)

ecol_assocs = unique(prioritization_files$ea_label)

# Generate violin plots ----

# Helper function to read priority rasters when the administrative unit setting is enabled. I may move this to its own file eventually if it proves useful for other purposes.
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

states_provinces_plot = states_provinces %>%
  dplyr::filter(PROVINCE_S != "ALASKA") %>%
  st_crop(boreal_forest_canada)

state_province_ext = st_bbox(states_provinces_plot)

GGPLOT_DODGE = position_dodge(0.75)
MAX_SD = 0.5 # limit needs to stay the same for all st. dev. plots - sqrt(2) / 2 is technically the largest value it can be but I may eventually make it smaller

meansd_by_habitat = lapply(ecol_assocs, function(ea) {
  
  these_prioritizations = prioritization_files %>%
    dplyr::filter(ea_label == ea)
  
  all_priority_rasters = do.call(c, lapply(these_prioritizations$dir, read_priority_raster))
  mean_priority_raster = mean(all_priority_rasters, na.rm = TRUE)
  sd_priority_raster = stdev(all_priority_rasters, na.rm = TRUE)
  
  plot_index = which(ecol_assocs == ea)
  mean_plot_title = paste0(letters[1 + 2 * (plot_index - 1)], ") ", ea, ", mean")
  sd_plot_title = paste0(letters[2 * plot_index], ") ", ea, ", st. dev.")
  
  plot_mean = ggplot() +
    geom_sf(data = states_provinces_plot, color = "#CCCCCC", fill = "white") +
    geom_spatraster(data = mean_priority_raster) +
    geom_sf(data = boreal_caribou_range_cl, color = "black", fill = "#FFFFFF00") +
    coord_sf(x = state_province_ext[c(1, 3)], y = state_province_ext[c(2, 4)], expand = FALSE) +
    scale_fill_viridis_c(option = "D", direction = -1, na.value = "#FFFFFF00", limits = c(0, 1)) +
    labs(x = "Longitude (degrees)", y = "Latitude (degrees)", title = mean_plot_title, fill = "Mean conservation priority") + 
    theme_bw() + 
    theme(legend.position = "none")
  
  plot_sd = ggplot() +
    geom_sf(data = states_provinces_plot, color = "#CCCCCC", fill = "white") +
    geom_spatraster(data = sd_priority_raster) +
    geom_sf(data = boreal_caribou_range_cl, color = "black", fill = "#FFFFFF00") +
    coord_sf(x = state_province_ext[c(1, 3)], y = state_province_ext[c(2, 4)], expand = FALSE) +
    scale_fill_viridis_c(option = "A", direction = 1, na.value = "#FFFFFF00", limits = c(0, MAX_SD)) +
    labs(x = "Longitude (degrees)", y = "Latitude (degrees)", title = sd_plot_title, fill = "Standard deviation") + 
    theme_bw() + 
    theme(legend.position = "none")
  
  list(mean = plot_mean, sd = plot_sd)
  
})

# Group together and write ----

mean_with_legend_grob = ggplotGrob(meansd_by_habitat[[1]]$mean + theme(legend.position = "bottom", 
                                                                       legend.box = "horizontal",
                                                                       legend.key.width = unit(1, "cm"),
                                                                       legend.text = element_text(size = 12)))
mean_legend = mean_with_legend_grob$grobs[[grep("^guide-box", sapply(mean_with_legend_grob$grobs, \(x) x$name))[1]]]

sd_with_legend_grob = ggplotGrob(meansd_by_habitat[[1]]$sd + theme(legend.position = "bottom", 
                                                                   legend.box = "horizontal",
                                                                   legend.key.width = unit(1, "cm"),
                                                                   legend.text = element_text(size = 12)))
sd_legend = sd_with_legend_grob$grobs[[grep("^guide-box", sapply(sd_with_legend_grob$grobs, \(x) x$name))[1]]]

p_combined = arrangeGrob(grobs = do.call(c, meansd_by_habitat), ncol = 2)
legends_combined = arrangeGrob(grobs = list(mean_legend, sd_legend), ncol = 2)

p_combined_with_legend = arrangeGrob(grobs = list(p_combined, legends_combined), nrow = 2, heights = c(length(p_combined) * 2, 1))

WRITE = TRUE
TODAY = format(Sys.time(), "%Y%m%d")

if (WRITE) ggsave(plot = p_combined_with_legend, filename = file.path(plot_dir, paste0("Fig6_meansdplots_", TODAY, ".png")), width = 2500, height = 2500, units = "px")
