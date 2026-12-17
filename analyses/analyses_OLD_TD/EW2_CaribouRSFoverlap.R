library(sf)
library(tmap)
library(viridis)
library(raster)

library(rgdal)
library(ggplot2)
library(dplyr)
tmap_mode("view")  #plot on map using tmap viewer

#Top percent of priority zones in umbrellas analysis

###Getting the proportion of the boreal priority areas that fall within the caribou layers for all birds - start with CAZ all
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation")

#study areas and boundary rasters:
Caribou_rast2 <-  raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Caribou/CaribouRanges1km.tif")
Boreal <-raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/BrandtBoreal/Boreallcc.tif")
provstate <- st_read("W:/R-Drive-RR-ReSearch/Boreal/DataStuff/SpatialData/basemaps/province_state_line.shp")


#Caribou RSF national models:
#potential.tif - national potential RSF model (roads not included)
potential <- raster("C:/Users/tdochert/TDD/Projects/MultiSpp.Caribou/Data/Caribou/potential.tif")
#realized.tif - national realized RSF model (roads included)
realized <- raster("C:/Users/tdochert/TDD/Projects/MultiSpp.Caribou/Data/Caribou/realized.tif") 
#natmod4_nov21 = the national model mapped to the 4 ecozones
natmod4_nov21 <- raster("C:/Users/tdochert/TDD/Projects/MultiSpp.Caribou/Data/Caribou/natmod4_nov21.tif")
#nm4_quan_n21 = the national model mapped to the 4 ecozones broken up into 10 quantiles of habitat rank
nm4_quan_n21 <- raster("C:/Users/tdochert/TDD/Projects/MultiSpp.Caribou/Data/Caribou/nm4_quan_n21.tif")
#natmodbor_n21 = the national model mapped to the extent of availability (boreal forest minus section in Yukon where there are northern mt caribou)
natmodbor_n21 <- raster("C:/Users/tdochert/TDD/Projects/MultiSpp.Caribou/Data/Caribou/natmodbor_n21.tif")


#reproject the Brandt boreal layer to the bird layers
realized2 <- projectRaster(realized, res=1000, crs=crs(Caribou_rast2))
#snap the brandt study area so that it is aligned with the other rasters
realized2_snap <- resample(realized2, Caribou_rast2, method="ngb")
#mask the RSF models to only include the caribou ranges
realized_ranges <- mask(realized2_snap, Caribou_rast2)
writeRaster(realized_ranges, filename="C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/realizedCaribou_ranges.tif")
realized_ranges <-raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/realizedCaribou_ranges.tif")
plot(brandtCAN)


#map the Ecozone models
tm_shape(caribou_Ranges) + tm_polygons("PROV_TERR", style="cat", n=20, palette=viridis(20))+
  tm_shape(realized) + tm_raster(style="cont", n=20, palette=inferno(20), alpha = 0.7) +
  tm_shape(realized_ranges) + tm_raster(style="cont", n=20, palette=inferno(20), alpha = 0.7)+
  tm_shape(Caribou_rast2) + tm_raster(style="cat", n=15, palette=viridis(20))+
  tm_shape(realized_ranges_25) + tm_raster(style="cat", n=15, palette=viridis(2))

realized_ranges_25 <- realized_ranges 
realized_ranges_25[realized_ranges_25 < 0.75] <- 0
realized_ranges_25[realized_ranges_25 >= 0.75] <- 1
tm_shape(realized_ranges_25) + tm_raster(style="cat", n=15, palette=viridis(2))
