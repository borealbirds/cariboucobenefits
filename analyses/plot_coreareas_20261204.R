library(tidyverse)
library(terra)
library(tidyterra)
library(gridExtra)
library(sf)

sf_use_s2(FALSE)

gis_path = "inputs"
plot_dir = file.path("output", "MS_Figures")
number_dir = file.path("output", "MS_Numbers")
zonation_dir = file.path("output", "zonation_fits")

PLOT_CRS = "ESRI:102009"

# Read in necessary spatial layers ----

## Canadian provinces extent ----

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

states_provinces_plot = states_provinces %>%
  dplyr::filter(PROVINCE_S != "ALASKA") %>%
  st_crop(boreal_forest_canada)

state_province_ext = st_bbox(states_provinces_plot)

## Boreal caribou range ----

boreal_caribou_range = st_read(file.path(gis_path, "boreal_caribou_ranges.gpkg")) %>%
  st_transform(PLOT_CRS)

boreal_caribou_range_cl = st_intersection(boreal_caribou_range, boreal_forest_canada)

## Convert to terra::SpatVector so we can use it with the rasters in subsequent steps ----
r_out_example = rast(file.path(zonation_dir, "CAZ_all_equal_combined_no", "output", "rankmap.tif"))
boreal_caribou_range_cl_v = vect(boreal_caribou_range_cl) %>%
  terra::project(r_out_example)

# Read in the list of prioritization files we want ----

all_prioritization_runs = list.dirs(zonation_dir, full.names = TRUE, recursive = FALSE)

prioritization_files = data.frame(dir = all_prioritization_runs) %>%
  mutate(prioritization_name = str_split_i(dir, "/", -1),
         method = str_split_i(prioritization_name, "_", 1),
         ecol_assoc = str_split_i(prioritization_name, "_", 2),
         atrisk_priority = str_split_i(prioritization_name, "_", 3),
         admin_units = str_split_i(prioritization_name, "_", 4),
         cost = str_split_i(prioritization_name, "_", 5),
         ea_label = factor(recode_values(ecol_assoc,
                                         "borealforest" ~ "Boreal forest species",
                                         "wetland" ~ "Wetland species",
                                         default = "All species"),
                           levels = c("All species", "Boreal forest species", "Wetland species"))) %>%
  arrange(ea_label)

prioritization_files_plot = prioritization_files %>%
  dplyr::filter(atrisk_priority == "equal",
                admin_units == "combined",
                cost == "no") %>%
  arrange(ea_label)

ecol_assocs = unique(prioritization_files_violins$ea_label)

# Generate plots for core area within each species ----

P_CORE = 0.25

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

plot_colors = c("#ededed", "#1cbf8f", "#69abee", "#e3f700")

core_area_maps = lapply(ecol_assocs, function(ea) {
  
  these_prioritizations = prioritization_files_plot %>%
    dplyr::filter(ea_label == ea)
  
  all_priority_rasters = do.call(c, lapply(these_prioritizations$dir, read_priority_raster)) # should just be two files - CAZ and ABF
  all_priority_core = all_priority_rasters >= (1 - P_CORE)
  r_core_sum_overlap = as.factor(sum(all_priority_core * c(1, 2), na.rm = TRUE))
  
  plot_index = which(ecol_assocs == ea)
  plot_title = paste0(letters[plot_index], ") ", ea)
  
  ggplot() +
    geom_sf(data = states_provinces_plot, color = "#CCCCCC", fill = "white") +
    geom_spatraster(data = r_core_sum_overlap) +
    geom_sf(data = boreal_caribou_range_cl, color = "black", fill = "#FFFFFF00") +
    coord_sf(x = state_province_ext[c(1, 3)], y = state_province_ext[c(2, 4)], expand = FALSE) +
    scale_fill_manual(values = plot_colors, na.value = "#FFFFFF00") +
    labs(x = "Longitude (degrees)", y = "Latitude (degrees)", title = plot_title) + 
    theme_bw() + 
    theme(legend.position = "none")
  
})

# Calculate overlaps between core areas and caribou range ----

method_values = c("Representation-focused",
                  "Diversity-focused",
                  "Both (overlap)")

core_bar_chart_data = expand_grid(ea_label = ecol_assocs,
                                  method = factor(method_values, levels = method_values)) %>%
  # so the next line returns everything in the right order
  arrange(ea_label) %>%
  mutate(overlap_value = do.call(c, lapply(ecol_assocs, function(ea) {
    
    these_prioritizations = prioritization_files_plot %>%
      dplyr::filter(ea_label == ea)
    
    all_priority_rasters = do.call(c, lapply(these_prioritizations$dir, read_priority_raster)) # should just be two files - CAZ and ABF
    all_priority_core = all_priority_rasters >= (1 - P_CORE)
    r_core_sum_overlap = as.factor(sum(all_priority_core * c(1, 2), na.rm = TRUE))
    n_levels_this = global(r_core_sum_overlap, max, na.rm = TRUE)[1, 1]
    
    sapply(seq(1, n_levels_this), function(val) {
      
      this_value = r_core_sum_overlap == val
      this_value_cropped_caribou = crop(this_value, boreal_caribou_range_cl_v, mask = TRUE)
      global(this_value_cropped_caribou, sum, na.rm = TRUE)[1, 1] / global(this_value, sum, na.rm = TRUE)[1, 1]
      
    })
    
  })))

# Generate bar chart ----

mean_caribou_overlap = readRDS(file.path(number_dir, "boreal_caribou_overlap.rds"))

core_bar_chart = ggplot(core_bar_chart_data, aes(x = method, y = overlap_value, fill = method)) + 
  geom_bar(stat = "identity") + 
  geom_hline(yintercept = mean_caribou_overlap, linetype = 2) +
  scale_fill_manual(values = plot_colors[-1]) +
  scale_y_continuous(expand = 0, limits = c(0, 1)) +
  facet_wrap(. ~ ea_label, scales = "free_x") + 
  labs(title = "d) Core area overlaps with boreal caribou range", 
       y = "Overlap between core area and caribou",
       x = "Prioritization method",
       fill = "Prioritization method") + 
  theme_bw() +
  theme(legend.position = "none",
        axis.text.x = element_blank())

# Combine and save ----

map_with_legend_grob = ggplotGrob(core_bar_chart + theme(legend.position = "bottom", 
                                                         legend.direction = "horizontal",
                                                         legend.text = element_text(size = 12)))
shared_legend = map_with_legend_grob$grobs[[grep("^guide-box", sapply(map_with_legend_grob$grobs, \(x) x$name))[1]]]

p_combined = arrangeGrob(grobs = c(core_area_maps, core_bar_chart), ncol = 2)

p_combined_with_legend = arrangeGrob(grobs = list(p_combined, shared_legend), nrow = 2, heights = c(length(p_combined) * 2, 1))

WRITE = TRUE
TODAY = format(Sys.time(), "%Y%m%d")

if (WRITE) ggsave(plot = p_combined_with_legend, filename = file.path(plot_dir, paste0("Fig8_coreareamaps_", TODAY, ".png")), width = 3000, height = 2000, units = "px")
