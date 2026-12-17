library(tidyverse)
library(terra)
library(sf)
library(ZonationR)
library(Zonation5RData)
library(withr)
library(gridExtra)

sf_use_s2(FALSE) # fixes some bugs with projecting and transforming spatial layers

print(sessionInfo())

FIR = str_detect(getwd(), "^/project/")

# Read in data ----

gis_path = "inputs" # eventually, would like to change this to a Google Drive filepath for easy access across local devices. For now, storing the files on my local. Will hopefully update later.
plot_dir = file.path("output", "MS_Figures")
number_dir = file.path("output", "MS_Numbers")

## BAM model outputs (bird population density) ----

bam_model_outputs_dir = ifelse(FIR, "", "G:/Shared drives/BAM_NationalModels5/output/11_packaged")
input_biodiv_dir = "bam_species"
input_biodiv_dir_full = file.path(getwd(), input_biodiv_dir)
MODEL_YEAR = 2020
MODEL_REGION = "Canada" # the figures from Teegan's original paper only show Canada, not Lower48 or Alaska, so leaving it as this for now but offering flexibility just in case

all_species = list.files(bam_model_outputs_dir, full.names = FALSE)

# copy files over
for (sp in all_species) {
  
  sp_file_path = file.path(bam_model_outputs_dir, sp, MODEL_REGION, paste0(sp, "_", MODEL_REGION, "_", MODEL_YEAR, ".tif"))
  output_biodiv_raster_path = file.path(input_biodiv_dir, paste0(sp, ".tif"))
  
  if (file.exists(sp_file_path) && !file.exists(output_biodiv_raster_path)) {
    # I think they should all exist, but just in case
    message("Beginning file copying for ", sp, "...")
    
    r_sp = rast(sp_file_path)
    
    # clip to extent of boreal region
    r_sp_clip = crop(r_sp$mean, boreal_forest_canada_v, mask = TRUE)
    
    # only write if there is some density within the clipped region - otherwise remove
    if (global(r_sp_clip, sum, na.rm = TRUE)[1, 1] > 0) writeRaster(r_sp_clip, output_biodiv_raster_path, overwrite = TRUE)
  } else if (file.exists(sp_file_path)) {
    message("The output file for ", sp, " has already been generated.")
  } else {
    message("There is no file for ", sp, " in ", MODEL_REGION, ".")
  }
  
}

# for getting extent and resolution
r_bird_example = rast(list.files(input_biodiv_dir, pattern = "\\.tif", full.names = TRUE)[1])

## Anthropogenic disturbance map (for cost layer in some Zonation runs) ----

# Need to check with Teegan and make sure this is the right file
r_disturb = rast(file.path(gis_path, "disturbEW2_boreal.tif")) %>%
  terra::project(r_bird_example)

r_disturb_path = file.path(gis_path, "modified", "disturbEW2_boreal_projected.tif")
writeRaster(r_disturb, r_disturb_path, overwrite = TRUE)

## Canadian provinces shapefile (turn into raster for hierarchic mask layer) ----

state_province_bcr = st_read(file.path(gis_path, "BCR_New_StateProvince_BBS.shp"))

canada_provinces = state_province_bcr %>%
  dplyr::select(COUNTRY, PROVINCE_S) %>%
  dplyr::filter(COUNTRY == "CANADA") %>%
  group_by(PROVINCE_S) %>%
  summarize %>%
  mutate(id = seq_len(n())) # for rasterization

# write to file because Zonation wants it as a filepath
v_canada_provinces = vect(canada_provinces) %>%
  terra::project(r_bird_example)
r_canada_provinces = as.int(rasterize(v_canada_provinces, r_bird_example, field = "id", fun = "mean", na.rm = TRUE))

canada_outline = st_union(canada_provinces)

## Boreal region shapefile ----

# the one I have currently covers the entire globe (i.e., comes uncropped). So have to update manually.
global_boreal = st_read(file.path(gis_path, "Boreal_Forest.shp"))

boreal_forest_canada = st_crop(global_boreal, st_transform(canada_outline, st_crs(global_boreal)))
boreal_forest_canada_v = vect(boreal_forest_canada) %>%
  terra::project("EPSG:3978") # CRS of BAM model layers

r_canada_provinces_boreal = crop(r_canada_provinces, boreal_forest_canada_v, mask = TRUE)

canada_provinces_path = file.path(gis_path, "Canada_Provinces_Territories_Boreal.tif")
writeRaster(r_canada_provinces_boreal, canada_provinces_path, overwrite = TRUE) # overwrite existing layer

## Boreal caribou range ----

boreal_caribou_range = st_read(file.path(gis_path, "boreal_caribou_ranges.gpkg"))

### clip to boreal forest extent ----

boreal_caribou_range_cl = st_crop(boreal_caribou_range, st_transform(boreal_forest_canada, st_crs(boreal_caribou_range)))

### Species groupings (boreal forest, wetland, etc) and conservation priority ranks (1-4) ----

# MISSING PRIORITY RANKS FOR: BANS, BWWA, CLSW, DUNL, EUST, HOWR, RBWO, RHWO, ROPI, SPGR, WITU, YBCU. Can of course assume the introduced species have a rank of 1, though.
species_groups = read_csv(file.path("inputs", "species_groups.csv"))

# Estimate overlap between caribou range and bird populations across the boreal region ----

## How much of the boreal forest in Canada is covered by boreal range? Should be 0.44 ----
caribou_range_within_boreal = st_intersection(boreal_caribou_range_cl, st_transform(boreal_forest_canada, st_crs(boreal_caribou_range_cl)))
caribou_area_overlap = as.vector(sum(st_area(caribou_range_within_boreal)) / sum(st_area(boreal_forest_canada)))
message("Overlap between caribou range and boreal forest: ", round(caribou_area_overlap, 2))
saveRDS(caribou_area_overlap, file.path(number_dir, "boreal_caribou_overlap.rds"))

## How does each species (within the boreal) overlap with the caribou range? ----

boreal_caribou_range_cl_v = vect(boreal_caribou_range_cl) %>%
  terra::project(r_bird_example)

all_species_run = list.files(input_biodiv_dir, full.names = TRUE)

all_species_overlaps = sapply(all_species_run, function(path) {
  
  message('beginning ', path)
  r = rast(path)
  r_caribou = crop(r, boreal_caribou_range_cl_v, mask = TRUE)
  global(r_caribou, sum, na.rm = TRUE)[1, 1] / global(r, sum, na.rm = TRUE)[1, 1]
  
})

overlaps_df = data.frame(directory = all_species_run,
                         overlap_borealcaribou = all_species_overlaps) %>%
  mutate(species_code = str_extract(directory, "[A-Z]{4}"), .after = directory) %>%
  left_join(species_groups, by = join_by(species_code == species_code)) %>%
  mutate(section = "All species")

PANEL_LABEL_SIZE = 4

### Plot by habitat ----

overlaps_df_boreal_only = overlaps_df %>%
  dplyr::filter(borealforest == 1) %>%
  mutate(section = "Boreal forest \nspecies")
overlaps_df_wetland_only = overlaps_df %>%
  dplyr::filter(wetland == 1) %>%
  mutate(section = "Wetland \nspecies")

overlaps_by_group = rbind(overlaps_df,
                          overlaps_df_boreal_only,
                          overlaps_df_wetland_only) %>%
  group_by(section) %>%
  mutate(mean_overlap = mean(overlap_borealcaribou)) %>%
  ungroup

p_habitat = ggplot(overlaps_by_group, aes(x = section)) +
  geom_hline(yintercept = caribou_area_overlap, linetype = 3) +
  geom_boxplot(aes(y = overlap_borealcaribou), fill = "#00ac70") + 
  geom_point(aes(y = mean_overlap), shape = 15, size = 2) +
  geom_text(label = "a)", x = 2 / 3, y = max(overlaps_by_group$overlap_borealcaribou), size = PANEL_LABEL_SIZE) +
  labs(x = "", y = "Proportion of breeding pop. \nw/in boreal caribou range") +
  theme_bw()

### Plot by conservation status ----

priority_names = data.frame(priority = 1:4,
                            priority_label = c("Secure", "Decline", "Steep decline", "At risk"))

overlaps_df_risk = overlaps_df %>%
  group_by(priority) %>%
  mutate(mean_overlap = mean(overlap_borealcaribou)) %>%
  ungroup %>%
  left_join(priority_names, by = join_by(priority == priority)) %>%
  mutate(priority_label_fct = factor(priority_label, levels = priority_names$priority_label))

p_risk = ggplot(overlaps_df_risk, aes(x = priority_label_fct, group = priority)) +
  geom_hline(yintercept = caribou_area_overlap, linetype = 3) +
  geom_boxplot(aes(y = overlap_borealcaribou), fill = "#00ac70") + 
  geom_point(aes(y = mean_overlap), shape = 15, size = 2) +
  geom_text(label = "b)", x = 2 / 3, y = max(overlaps_df_risk$overlap_borealcaribou), size = PANEL_LABEL_SIZE) +
  labs(x = "Species conservation status rank", y = "") +
  theme_bw()

### Combine and write to file ----

p_both = arrangeGrob(grobs = list(p_habitat, p_risk), ncol = 2)

WRITE = TRUE
TODAY = format(Sys.time(), "%Y%m%d")

if (WRITE) ggsave(plot = p_both, filename = file.path(plot_dir, paste0("Fig2_overlap_byspecies_", TODAY, ".png")), width = 2500, height = 1000, units = "px")

## Summary statistics ----

### Median overlaps across species groups ----

median_overlap_by_habitat = overlaps_by_group %>%
  group_by(section) %>%
  summarize(median_overlap = median(overlap_borealcaribou))

### Median overlaps across levels of risk ----

median_overlap_by_risk = overlaps_df_risk %>%
  group_by(priority, priority_label_fct) %>%
  summarize(median_overlap = median(overlap_borealcaribou))
