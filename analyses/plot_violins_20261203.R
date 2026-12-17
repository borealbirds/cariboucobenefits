library(tidyverse)
library(terra)
library(gridExtra)
library(data.table)
library(sf)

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

prioritization_files_violins = prioritization_files %>%
  # remove runs with >1 additional option as those are not plotted in the figure
  dplyr::filter(n_extra_options <= 1) %>%
  mutate(treatment_name_violins = factor(recode_values(treatment,
                                                       "equal_combined_yes" ~ "Disturbance",
                                                       "equal_byprovince_no" ~ "Geographic\nstratification",
                                                       "higher_combined_no" ~ "Conservation\nstatus",
                                                       default = "Base"),
                                         levels = c("Base", "Disturbance", "Geographic\nstratification", "Conservation\nstatus")))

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

GGPLOT_DODGE = position_dodge(0.75)

violins_by_habitat = lapply(ecol_assocs, function(ea) {
  
  these_prioritizations = prioritization_files_violins %>%
    dplyr::filter(ea_label == ea)
  
  all_priority_rasters = lapply(these_prioritizations$dir, read_priority_raster)
  all_priority_rasters_clipped = lapply(all_priority_rasters, crop, boreal_caribou_range_cl_v, mask = TRUE)
  
  all_priority_raster_values = lapply(all_priority_rasters_clipped, values, mat = FALSE, na.rm = TRUE) # hopefully this isn't too massive of an object; otherwise, will use spatSample
  
  all_raster_value_data = rbindlist(lapply(seq_along(all_priority_raster_values), function(ind) {
    cbind(these_prioritizations[ind, ], data.frame(value = all_priority_raster_values[[ind]]))
  }))
  
  plot_index = which(ecol_assocs == ea)
  plot_title = paste0(letters[plot_index], ") ", ea)
  
  ggplot(data = all_raster_value_data, aes(x = treatment_name_violins, y = value, fill = method_label)) +
    geom_violin(position = GGPLOT_DODGE, alpha = 0.5) + 
    geom_boxplot(position = GGPLOT_DODGE, width = 0.2) +
    geom_hline(yintercept = 0.5, linetype = 3) +
    scale_y_continuous(limits = c(0, 1)) + 
    scale_fill_manual(values = c("#56B4E9", "#009E73")) +
    labs(x = "", y = "Prioritization score", fill = "Prioritization algorithm", title = plot_title) + 
    theme_bw() + 
    theme(legend.position = "none")
  
})

# Put performance curve data together ----

performance_data = rbindlist(lapply(seq_len(nrow(prioritization_files)), function(ind) {
  
  this_dir = prioritization_files$dir[ind]
  
  this_curve_data = read_table(file.path(this_dir, "output", "summary_curves.csv"))
  
  this_curve_data_final = this_curve_data %>%
    mutate(p_area = 1 - `"rank"`) %>%
    dplyr::select(p_area,
                  p_density = `"weighted_mean_positive"`)
  
  cbind(prioritization_files[ind, ], this_curve_data_final)
  
}))

# Plot performance curve ----

caribou_area_overlap = readRDS(file.path(number_dir, "boreal_caribou_overlap.rds"))

performance_curve = ggplot(data = performance_data, aes(x = p_area, y = p_density, group = dir, color = ea_label, linetype = method_label)) + 
  geom_vline(xintercept = 0.25, linetype = 2) + 
  geom_vline(xintercept = caribou_area_overlap, linetype = 2) +
  geom_abline(linetype = 3) + 
  geom_line() +
  scale_color_manual(values = c("black", "#CCCC00", "#FF00FF")) +
  scale_linetype_manual(values = c(1, 2)) + 
  labs(x = "Proportion of boreal borest protected", 
       y = "Mean proportion of bird species density protected", 
       title = "d) Performance curve",
       color = "",
       linetype = "") +
  theme_bw() + 
  theme(legend.position = "none",
        axis.text.x = element_text(size = 10))

# Group together and write ----

violin_with_legend_grob = ggplotGrob(violins_by_habitat[[1]] + theme(legend.position = "bottom", 
                                                                     legend.direction = "vertical",
                                                                     legend.text = element_text(size = 12)))
shared_legend_violins = violin_with_legend_grob$grobs[[grep("^guide-box", sapply(violin_with_legend_grob$grobs, \(x) x$name))[1]]]

perf_with_legend_grob = ggplotGrob(performance_curve + theme(legend.position = "bottom", 
                                                             legend.box = "vertical",
                                                             legend.text = element_text(size = 12)))
performance_legend = perf_with_legend_grob$grobs[[grep("^guide-box", sapply(perf_with_legend_grob$grobs, \(x) x$name))[1]]]

p_combined = arrangeGrob(grobs = c(violins_by_habitat, performance_curve), ncol = 2)
legends_combined = arrangeGrob(grobs = list(shared_legend_violins, performance_legend), ncol = 2)

p_combined_with_legend = arrangeGrob(grobs = list(p_combined, legends_combined), nrow = 2, heights = c(length(p_combined) * 2, 1))

WRITE = TRUE
TODAY = format(Sys.time(), "%Y%m%d")

if (WRITE) ggsave(plot = p_combined_with_legend, filename = file.path(plot_dir, paste0("Fig4_violinplots_", TODAY, ".png")), width = 3500, height = 2500, units = "px")
