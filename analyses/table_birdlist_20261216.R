library(tidyverse)

in_dir = file.path("inputs")
out_dir = file.path("output", "MS_Figures")
bam_biodiv_dir = "bam_species"

# Helper function to update 4-letter codes ----

update_codes = function(code_column) {
  replace_values(code_column,
                 "HOWR" ~ "NHWR")
}

# Get list of all species used in the models ----

bam_model_species_files = list.files(bam_biodiv_dir, pattern = "\\.tif")
bam_model_species = str_sub(bam_model_species_files, 1, 4)

# Join species codes with English and scientific names, as well as family names ----

species_code_names = read_csv(file.path(in_dir, "qpad_eligible_species_2026-08-26.csv"))

bird_list = data.frame(species_code = bam_model_species) %>%
  mutate(species_code = update_codes(species_code)) %>%
  left_join(species_code_names, by = join_by(species_code == species_code))

# Make a column for Schedule 1 status and enter manually (I think it's easier this way) ----

bird_list$sara_status = "" # leave blank for now

# Join with ACAD database to get information on breeding biome as well as bird group ----

acad_species = read_csv(file.path(in_dir, "acad_canada_20261216.csv"))

# TO DO: will have to check and make sure there aren't any missing names or issues
bird_list_biomes = bird_list %>%
  left_join(acad_species, by = join_by(acad_common_name == `Common Name`))

# Get conservation status ranks based on priority data (?) ----

bird_priority_data = read_csv(file.path(in_dir, "species_groups.csv")) %>%
  mutate(species_code = update_codes(species_code))

bird_list_priority = bird_list_biomes %>%
  left_join(bird_priority_data, by = join_by(species_code == species_code))

# Select only the variables I want and write to file ----

final_table = bird_list_priority %>%
  dplyr::select(`Common Name` = acad_common_name,
                `Scientific Name` = acad_scientific_name,
                Family = Family.x,
                `Schedule 1 Status` = sara_status,
                `Primary Breeding Biome` = `Primary Breeding Habitat`,
                `Bird Group` = Group,
                `Conservation Status Rank` = priority) %>%
  arrange(`Common Name`) %>%
  # reclassify according to existing table
  mutate(`Primary Breeding Biome` = recode_values(`Primary Breeding Biome`,
                                                  "Forests:  Boreal" ~ "Boreal Forest",
                                                  c("Forests:  Generalist",
                                                    "Forests:  Temperate Generalist") ~ "Forest Generalist",
                                                  "Forests:  Temperate Eastern" ~ "Eastern Forest",
                                                  "Forests:  Temperate Western" ~ "Western Forest",
                                                  "Grasslands:  Temperate" ~ "Grassland",
                                                  c("Open Country Aerial:  Habitat Mosaic",
                                                    "Open Country:  Developed/Disturbed",
                                                    "Open Country:  Habitat Mosaic",
                                                    "Wetlands Aerial:  Generalist") ~ "Habitat Generalist",
                                                  "Tundra:  Alpine" ~ "Alpine Tundra",
                                                  "Tundra:  Arctic" ~ "Arctic Tundra",
                                                  c("Wetlands Aerial:  Lakes and Rivers",
                                                    "Wetlands:  Boreal",
                                                    "Wetlands:  Freshwater Marsh",
                                                    "Wetlands:  Generalist",
                                                    "Wetlands:  Seasonally Wet Grasslands",
                                                    "Wetlands:  Tundra") ~ "Wetland"))

message("Number of species included in the analysis: ", 
        nrow(final_table),
        "; ",
        sum(final_table$`Bird Group` == "landbird"),
        " landbirds and ",
        sum(final_table$`Bird Group` != "landbird"),
        " waterbirds.")

WRITE = TRUE
TODAY = format(Sys.time(), "%Y%m%d")

if (WRITE) write_csv(final_table, file.path(out_dir, paste0("TableA1_1_birdlist_", TODAY, ".csv")))
