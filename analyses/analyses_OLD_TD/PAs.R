require(rgdal)
library(tmap)
tmap_mode("view")  #plot on map using tmap viewer
PAs <-readOGR(dsn = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/PAs/CPCAD-BDCAPC_Dec2019.gdb/CPCAD-BDCAPC_Dec2019.gdb", layer = "CPCAD_Dec2019")
#PAs <- "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/PAs/CPCAD-BDCAPC_Dec2019.gdb/CPCAD-BDCAPC_Dec2019.gdb"
#vessel <- sf::st_read(dsn = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/PAs/CPCAD-BDCAPC_Dec2019.gdb", layer = "CPCAD_Dec2019")
#PAs <- st_read("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/PAs/CPCAD-BDCAPC_Dec2019.gdb/CPCAD-BDCAPC_Dec2019.gdb")
# List all feature classes in file geodatabase
subset(ogrDrivers(), grepl("GDB", name))
fc_list <- ogrListLayers(PAs)
ogrListLayers(PAs)
print(fc_list)

# Read the feature class
fc <- readOGR(dsn=PAs,layer="some_featureclass")

# Determine the FC extent, projection, and attribute information
summary(fc)

# View the feature class
plot(fc)


#map the PAs
tm_shape(PAs) + tm_polygons("AICHI_T11", style="cat", n=20, palette=viridis(20))

##mask PAs for EW2
ALFL <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/EW2BrandtBoreal/pred-ALFL-CAN-Brandtboreal.tif")
PAs_proj <- spTransform(x = PAs, CRSobj = '+proj=lcc +lat_0=0 +lon_0=-95 +lat_1=49 +lat_2=77 +x_0=0 +y_0=0 +ellps=GRS80 +units=m +no_defs')
maskedPAsEW2 <- mask(x = ALFL, mask = PAs_proj)
plot(maskedPAsEW2)

##mask PAs for PHJV
PHJVStudyArea <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/outputs_scenarioWet2/scenarioWet2.ABF_E.rank.compressed.tif")
PAs_proj <- spTransform(x = PAs, CRSobj = '+proj=lcc +lat_0=0 +lon_0=-95 +lat_1=49 +lat_2=77 +x_0=0 +y_0=0 +ellps=GRS80 +units=m +no_defs')

#create polygon from raster study area
library(raster)
# example data
x2 <- PHJVStudyArea

#To get a polygon that surrounds cells that are not NA

# make all values the same. Either do
r <- x2 > -Inf
# or alternatively
# r <- reclassify(x, cbind(-Inf, Inf, 1))

# convert to polygons (you need to have package 'rgeos' installed for this to work)
pp <- rasterToPolygons(r, dissolve=TRUE)

# look at the results
plot(x2)
plot(p, lwd=5, border='red', add=TRUE)
plot(pp, lwd=3, border='blue', add=TRUE)
writeOGR(pp, dsn = '.', layer = 'poly', driver = "ESRI Shapefile")
##

maskedPAsPHJV <- mask(x = PHJVStudyArea, mask = PAs_proj)
plot(maskedPAsPHJV)
BorealPAs<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/PAs/BorealPAs.tif")