library(tidyverse)
library(terra)
library(sf)

sf_use_s2(FALSE) # fixes some bugs with projecting and transforming spatial layers

gis_path = "inputs"
plot_dir = file.path("output", "MS_Figures")
number_dir = file.path("output", "MS_Numbers")
zonation_dir = file.path("output", "zonation_fits")

PLOT_CRS = "ESRI:102009"

# Read in necessary spatial inputs ----

## Canadian provinces extent ----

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

## Boreal caribou range ----

boreal_caribou_range = st_read(file.path(gis_path, "boreal_caribou_ranges.gpkg")) %>%
  st_transform(PLOT_CRS)

boreal_caribou_range_cl = st_intersection(boreal_caribou_range, boreal_forest_canada)

## Convert to terra::SpatVector so we can use it with the rasters in subsequent steps ----
r_out_example = rast(file.path(zonation_dir, "CAZ_all_equal_combined_no", "output", "rankmap.tif"))
boreal_caribou_range_cl_v = vect(boreal_caribou_range_cl) %>%
  terra::project(r_out_example)

# Calculate overlaps between core priority areas and boreal caribou range ----

CORE_PERCENTAGES = c(0.05, 0.10, 0.17, 0.25)

## Get list of prioritization files ----

all_prioritization_runs = list.dirs(zonation_dir, full.names = TRUE, recursive = FALSE)

prioritization_files = data.frame(dir = all_prioritization_runs) %>%
  mutate(prioritization_name = str_split_i(dir, "/", -1),
         method = str_split_i(prioritization_name, "_", 1),
         method_label = factor(recode_values(method,
                                             "CAZ" ~ "a) Representation-focused (CAZ)",
                                             default = "b) Diversity-focused (ABF)"),
                               levels = c("a) Representation-focused (CAZ)", "b) Diversity-focused (ABF)")),
         ecol_assoc = str_split_i(prioritization_name, "_", 2),
         ea_label = factor(recode_values(ecol_assoc,
                                         "borealforest" ~ "Boreal forest species",
                                         "wetland" ~ "Wetland species",
                                         default = "All species"),
                           levels = c("All species", "Boreal forest species", "Wetland species")),
         atrisk_priority = str_split_i(prioritization_name, "_", 3),
         admin_units = str_split_i(prioritization_name, "_", 4),
         cost = str_split_i(prioritization_name, "_", 5))

## For each combination of file and percentage, calculate the amount of land protected at that percentage that falls within caribou overlap range ----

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

core_area_caribou_overlaps = expand_grid(dir = prioritization_files$dir,
                                         p_protected = CORE_PERCENTAGES) %>%
  left_join(prioritization_files, by = join_by(dir == dir)) %>%
  mutate(perc_ea = factor(paste0(sprintf("%02d", p_protected * 100), "_", as.integer(ea_label))),
         caribou_overlap = mapply(function(path, prop) {
           
           r_this = read_priority_raster(path)
           
           # convert to a [0, 1] raster representing areas that are protected or not
           r_this_protected = r_this >= (1 - prop)
           
           # crop to caribou range
           r_this_protected_caribou = crop(r_this_protected, boreal_caribou_range_cl_v, mask = TRUE)
           
           # determine the proportion of protected area that's within the caribou range
           global(r_this_protected_caribou, sum, na.rm = TRUE)[1, 1] / global(r_this_protected, sum, na.rm = TRUE)[1, 1]
           
         }, path = dir, prop = p_protected))

# Plot ----

mean_caribou_overlap = readRDS(file.path(number_dir, "boreal_caribou_overlap.rds"))
plot_x_labels = unlist(lapply(CORE_PERCENTAGES, function(x) c("", paste0(x * 100, "%"), "")))

n_categories = length(plot_x_labels)
ribbon_boundaries = seq(0.5, n_categories + 0.5)

plot_ribbons = data.frame(x_min = ribbon_boundaries[-length(ribbon_boundaries)],
                          x_max = ribbon_boundaries[-1],
                          y_min = 0,
                          y_max = 1,
                          y_mid = 0.5,
                          percentage = as.character(rep(sprintf("%03d", CORE_PERCENTAGES * 100), each = n_categories / length(CORE_PERCENTAGES)))) %>%
  mutate(x_mid = (x_min + x_max) / 2)

p = ggplot() +
  geom_rect(data = plot_ribbons, aes(x = x_mid, y = y_mid, xmin = x_min, xmax = x_max, ymin = y_min, ymax = y_max, fill = percentage), alpha = 0.5) +
  geom_hline(yintercept = mean_caribou_overlap, linetype = 3) +
  geom_point(data = core_area_caribou_overlaps, aes(x = perc_ea, y = caribou_overlap, shape = ea_label)) +
  facet_wrap(. ~ method_label) +
  scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
  scale_x_discrete(labels = plot_x_labels) + 
  scale_fill_manual(values = c("#effe95", "#ebd970", "#e8b176", "#88b3dd"), guide = "none") +
  labs(x = "Percentage of area protected", y = "Percentage of protected area that overlaps with caribou range", shape = "") + 
  theme_bw() + 
  theme(legend.position = "bottom",
        axis.ticks.x = element_blank())

WRITE = TRUE
TODAY = format(Sys.time(), "%Y%m%d")

if (WRITE) ggsave(plot = p, filename = file.path(plot_dir, paste0("Fig7_corecaribouoverlaps_", TODAY, ".png")), width = 2000, height = 1500, units = "px")
