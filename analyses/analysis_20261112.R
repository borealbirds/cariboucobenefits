library(tidyverse)
library(terra)
library(sf)
library(ZonationR)
library(Zonation5RData)
library(withr)

sf_use_s2(FALSE) # fixes some bugs with projecting and transforming spatial layers

print(sessionInfo())

FIR = str_detect(getwd(), "^/project/")

# Read in data ----

gis_path = "inputs" # eventually, would like to change this to a Google Drive filepath for easy access across local devices. For now, storing the files on my local. Will hopefully update later.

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

# Run prioritization models ----

model_runs = expand_grid(prioritization_metric = c("CAZ", "ABF"),
                         ecological_associations = c("all", "borealforest", "wetland"),
                         conservation_status = c("equal", "higher"),
                         geographic_stratification = c("combined", "byprovince"),
                         disturbance = c("no", "yes")) %>%
  mutate(dirname = paste0(prioritization_metric, "_", ecological_associations, "_", conservation_status, "_", geographic_stratification, "_", disturbance),
         dirname_full = file.path("output", "zonation_fits", dirname))

## Initial checks ----

z_check = check_zonation_executable()
if (!z_check$found) stop(z_check$message)
check_raster_uniformity(input_biodiv_dir)

feature_list_filename = "feature_list.txt"

fit_zonation = function(dir,
                        metric = "CAZ",
                        subset = "all",
                        weights = NULL,
                        regions_path = NULL,
                        cost_path = NULL,
                        area_index = NULL) {
  
  ## Make feature list, settings file, command file ----
  
  # Have to change working directory because for some reason ZonationR doesn't allow you to customize where these files go.
  withr::with_dir(dir, {
    
    feature_list(spp_file_dir = input_biodiv_dir_full,
                 # here is where we add weights
                 weight = weights)
    
    # edit feature list based on species groups
    fl_file = read_table(feature_list_filename) %>%
      mutate(species_code = str_sub(`"filename"`, -8, -5)) %>%
      left_join(species_groups)
    
    if (subset != "all") {
      
      new_file_names = c("filename")
      if (!is.null(weights)) new_file_names = c(new_file_names, "weight")
      
      fl_file_mod = fl_file %>%
        mutate(subset = subset,
               this_group = ifelse(subset == "borealforest", borealforest, wetland)) %>%
        dplyr::filter(this_group == 1) %>%
        dplyr::select(-this_group, -subset, -borealforest, -wetland, -species_code, -priority) %>%
        set_names(new_file_names)
      write.table(fl_file_mod, feature_list_filename, row.names = FALSE)
      
    }
    
    settings_file(feature_list_file = feature_list_filename,
                  cost_layer = cost_path,
                  analysis_area_mask_layer = regions_path)
    
    command_flags = paste0(ifelse(!is.null(weights), "w", ""),
                           ifelse(!is.null(cost_path), "X", ""),
                           ifelse(!is.null(regions_path), "a", ""))
    
    ## Run prioritization ----
    
    if (!is.null(regions_path) && is.null(area_index)) {
      
      # read in the administrative units file to figure out the number of areas
      r_areas = rast(regions_path)
      all_areas = unique(r_areas)[, 1]
      
      # recursively carry out the analysis for every subunit
      for (area_ind in all_areas) {
        
        sub_dir = paste0("area", area_ind)
        dir.create(sub_dir) 
        
        fit_zonation(sub_dir,
                     metric = metric,
                     subset = subset,
                     weights = weights,
                     regions_path = regions_path,
                     cost_path = cost_path,
                     area_index = area_ind)
        
      }
      
    }
    
    command_file(zonation_path = z_check$path,
                 marginal_loss_mode = metric,
                 # add weights and administrative units if necessary
                 flags = command_flags,
                 area = area_index)
    
    run_command_file(".")
    
  })
  
}

for (run in seq_len(nrow(model_runs))) {
  
  this_dir = model_runs$dirname_full[run]
  
  this_ml_mode = ifelse(model_runs$prioritization_metric[run] == "CAZ", "CAZ2", "ABF")
  this_ea = model_runs$ecological_associations[run]
  this_weight = model_runs$conservation_status[run] == "higher"
  this_hier = model_runs$geographic_stratification[run] == "byprovince"
  this_disturb = model_runs$disturbance[run] == "yes"
  
  if (this_weight) {
    this_weight_value = species_groups$priority
  } else {
    this_weight_value = NULL
  }
  if (this_hier) {
    this_hier_mask = file.path(getwd(), canada_provinces_path) # use full file path so it works in a different working directory
  } else {
    this_hier_mask = NULL
  }
  if (this_disturb) {
    this_cost_map = file.path(getwd(), r_disturb_path)
  } else {
    this_cost_map = NULL
  }
  
  dir.create(this_dir)
  write_check = check_dir_writable(this_dir)
  if (!write_check) {
    message("Directory ", this_dir, " (run ", run, ") is not writeable. Skipping to the next one.")
  } else if (file.exists(file.path(this_dir, "output", "rankmap.tif"))) {
    message("Output files already exist for directory ", this_dir, " (run ", run, "). Skipping to the next one.")
  } else {
    
    fit_zonation(dir = this_dir,
                 metric = this_ml_mode,
                 subset = this_ea,
                 weights = this_weight_value,
                 regions_path = this_hier_mask,
                 cost_path = this_cost_map)
    
  }
  
}
