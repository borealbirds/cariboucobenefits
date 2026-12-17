library(tidyverse)
library(terra)

zonation_dir = file.path("output", "zonation_fits")
r_out_dir = "G:/Shared drives/BAM_RshProjs/Conservation Planning/Caribou CoBenefits/priority_rasters"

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

# Get list of files to read ----

all_prioritization_runs = list.dirs(zonation_dir, full.names = TRUE, recursive = FALSE)

prioritization_files = data.frame(dir = all_prioritization_runs) %>%
  mutate(prioritization_name = str_split_i(dir, "/", -1),
         method = str_split_i(prioritization_name, "_", 1),
         ecol_assoc = str_split_i(prioritization_name, "_", 2),
         atrisk_priority = str_split_i(prioritization_name, "_", 3),
         admin_units = str_split_i(prioritization_name, "_", 4),
         cost = str_split_i(prioritization_name, "_", 5),
         atrisk_name = ifelse(atrisk_priority == "higher", "priorityweights", "equalweights"),
         admin_name = ifelse(admin_units == "byprovince", "adminunits", "noadminunits"),
         cost_name = ifelse(cost == "yes", "disturbcost", "nocost"))

# Read in files (combining provincial rasters where necessary) ----

lapply(seq_len(nrow(prioritization_files)), function(row) {
  
  this_prio = prioritization_files[row, ]
  this_dir = this_prio$dir
  
  r_this = read_priority_raster(this_dir)
  this_r_name = paste0("prioritization_",
                       paste0(c(this_prio$method,
                                this_prio$ecol_assoc,
                                this_prio$atrisk_name,
                                this_prio$admin_name,
                                this_prio$cost_name), collapse = "_"),
                       ".tif")
  
  # Write to Google Drive with new name
  writeRaster(r_this, file.path(r_out_dir, this_r_name), overwrite = TRUE)
  
})
