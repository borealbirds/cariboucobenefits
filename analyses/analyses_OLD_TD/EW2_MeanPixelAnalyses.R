#############################
#extract values from raster below caribou ranges
# Required packages
library(rgdal)
library(raster)
caribou <- readOGR("C:/Users/tdochert/TDD/Projects/MultiSpp.Caribou/Data/Caribou/boreal_caribou_ranges.gpkg", "boreal_caribou_ranges")
# Shapefile import
# crs(caribou)

# Raster import
rst <- raster(map26)
# crs(rst)

# Shapefile reprojection
caribou_lcc <- spTransform(caribou, crs(rst))

# compareCRS(rst, caribou_lcc)
# extent(caribou_lcc)

# Value extraction
umbrellaTest<- extract(map26, caribou_lcc)


