##EW2 Zontion output raster figures and panels
library(sf)
library(viridis)
library(raster)
library(ggplot2)
library(rasterVis)
library(raster)
library(sp)
library(viridis)

library(tmap)
tmap_mode("view")  #plot on map using tmap viewer

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Outputs_final")

#prov/terr boundaries for figures
provstate <- st_read("W:/R-Drive-RR-ReSearch/Boreal/DataStuff/SpatialData/basemaps/province_state_line.shp")
tm_shape(provstate) + tm_lines()#view


#Caribou ranges for figures
caribou <- readOGR("C:/Users/tdochert/TDD/Projects/MultiSpp.Caribou/Data/Caribou/boreal_caribou_ranges.gpkg", "boreal_caribou_ranges")
# crs(caribou)
# Shapefile reprojection
caribou_lcc <- spTransform(caribou, crs("+proj=lcc +lat_0=0 +lon_0=-95 +lat_1=49 +lat_2=77 +x_0=0 +y_0=0 +ellps=GRS80 +units=m +no_defs"))
#group the ranges into 3 risk groups
caribou_lcc@data$RiskEW2[(as.character(caribou_lcc@data$Risk_Assessment)) == "RNSS, very unlikely"] <- "RNSS"
caribou_lcc@data$RiskEW2[(as.character(caribou_lcc@data$Risk_Assessment)) == "RNSS, unlikely"] <- "RNSS"
caribou_lcc@data$RiskEW2[(as.character(caribou_lcc@data$Risk_Assessment)) == "RNSS/RSS, as likely as not"] <- "RNSS/RSS"
caribou_lcc@data$RiskEW2[(as.character(caribou_lcc@data$Risk_Assessment)) == "RSS, likely"] <- "RSS"

##assign colours to the polygon risk assessment values
caribou_lcc@data$COLOUR[(as.character(caribou_lcc@data$Risk_Assessment)) == "RNSS, very unlikely"] <- "#D55E00"
caribou_lcc@data$COLOUR[(as.character(caribou_lcc@data$Risk_Assessment)) == "RNSS, unlikely"] <- "#D55E00"
caribou_lcc@data$COLOUR[(as.character(caribou_lcc@data$Risk_Assessment)) == "RNSS/RSS, as likely as not"] <- "#E69F00"
caribou_lcc@data$COLOUR[(as.character(caribou_lcc@data$Risk_Assessment)) == "RSS, likely"] <- "black"

CarSF <- st_as_sf(caribou_lcc)

#load protected area rasters
BorealPAs<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/PAs/BorealPAs.tif")

#set colours and breaks
bluegreen.colors2 <- colorRampPalette(c("lightyellow","lightyellow1","#FFFACD", "khaki1",  "greenyellow", "green2",  "mediumturquoise", "#007FFF", "blue", "navy"), space="Lab")
cuts <- c(0.0, 0.10, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90, 1.0)#set breaks

#######################################
###Creating Mean and SD rasters for the BorFor CAZ scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForCAZ")

file_listBorForCAZ <- list.files(pattern = "rank.compressed.tif$")
rastListBorForCAZ <- lapply(file_listBorForCAZ, FUN=raster)
Stack_BorForCAZ <- stack(rastListBorForCAZ)
#Create mean and sd rasters of BorFor the scenarios
avg_BorForCAZ <- calc(Stack_BorForCAZ,mean)
sd_BorForCAZ <- calc(Stack_BorForCAZ,var)
sd_BorForCAZ <- calc(sd_BorForCAZ,sqrt)

writeRaster(avg_BorForCAZ, "avg_BorForCAZ.tif")
writeRaster(sd_BorForCAZ, "sd_BorForCAZ.tif")
##calculate mean pixel in caribou ranges vs. outside
# Value extraction
MeanPixBorForcaz<- extract(avg_BorForCAZ, caribou_lcc, fun=mean, na.rm=T,df=TRUE)#get the mean pixel value within each polygon
sdPixBorForcaz<- unlist(lapply(extract(avg_BorForCAZ, caribou_lcc),sd, na.rm=T))#get the SD
summaryBorForcaz <- cbind(MeanPixBorForcaz, sdPixBorForcaz, caribou_lcc$Risk_Assessment, caribou_lcc$Local_pop)
write.csv(summaryBorForcaz, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/RangePix_BorForCaz.csv")


##mask the average map to get rasters for the ranges and risk assessments

BorForCaz_RNSS <- CarSF %>% filter(RiskEW2== "RNSS") %>% mask(avg_BorForCAZ, .)##mask the RNSS ranges
BorForCaz_RnssRss <- CarSF %>% filter(RiskEW2== "RNSS/RSS") %>% mask(avg_BorForCAZ, .)##mask the RNSS/RSS ranges
BorForCaz_RSS <- CarSF %>% filter(RiskEW2== "RSS") %>% mask(avg_BorForCAZ, .)##mask the RSS ranges
BorForCaz_BorForranges <- mask(avg_BorForCAZ, CarSF)##mask BorFor the ranges
BorForCaz_BorForoutside <- mask(avg_BorForCAZ, CarSF, inverse=TRUE)## inverse mask to get BorFor cells outside ranges
BorForCaz_BorForpas <- mask(avg_BorForCAZ, BorealPAs)##mask the protected areas

#calculate cell stats mean and sd for each raster above
cellStats(BorForCaz_RNSS, stat='mean', na.rm=TRUE)#0.3998085
cellStats(BorForCaz_RNSS, stat='sd', na.rm=TRUE)#0.1752945

cellStats(BorForCaz_RnssRss, stat='mean', na.rm=TRUE)#0.5312764
cellStats(BorForCaz_RnssRss, stat='sd', na.rm=TRUE)#0.1930102

cellStats(BorForCaz_RSS, stat='mean', na.rm=TRUE)#0.4596396
cellStats(BorForCaz_RSS, stat='sd', na.rm=TRUE)#0.2138734

cellStats(BorForCaz_BorForranges, stat='mean', na.rm=TRUE)#0.4667518
cellStats(BorForCaz_BorForranges, stat='sd', na.rm=TRUE)#0.2087376

cellStats(BorForCaz_BorForoutside, stat='mean', na.rm=TRUE)#0.5258468
cellStats(BorForCaz_BorForoutside, stat='sd', na.rm=TRUE)#0.242825

cellStats(BorForCaz_BorForpas, stat='mean', na.rm=TRUE)#0.5197077
cellStats(BorForCaz_BorForpas, stat='sd', na.rm=TRUE)#0.2382582

length(BorForCaz_BorForranges[!is.na(BorForCaz_BorForranges)])#2316741
BorForCaz_random <- sampleRandom(avg_BorForCAZ, size=length(BorForCaz_BorForranges[!is.na(BorForCaz_BorForranges)]), na.rm=TRUE)
mean(BorForCaz_random)#0.5000074
sd(BorForCaz_random)#0.2304452

avg_BorForCAZ <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForCAZ/avg_BorForCAZ.tif")
sd_BorForCAZ<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForCAZ/sd_BorForCAZ.tif")

#plot the raster mean 
plot(trim(avg_BorForCAZ), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
#plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(avg_BorForCAZ, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD
library(RColorBrewer)
colRdPu <- rev(brewer.pal(6, "PRGn"))
bluegreen.colors6 <- colorRampPalette(c("#FFF68F", "greenyellow", "green3", "#48D1CC",  "blue", "navy"), space="Lab")
cutsSD <- c(0.0, 0.10, 0.20,0.30, 0.40, 0.50)#set breaks

plot(trim(sd_BorForCAZ), col=colRdPu,zlim=c(0,0.5), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(sd_BorForCAZ, legend.only=TRUE, col=colRdPu, breaks=cutsSD,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.10, 0.20,0.30, 0.40), 
                    labels=c(0.10, 0.20,0.30, 0.40)))
################
###Creating Mean and SD rasters for the BorFor ABF scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForABF")

file_listBorForABF <- list.files(pattern = "rank.compressed.tif$")
rastListBorForABF <- lapply(file_listBorForABF, FUN=raster)
Stack_BorForABF <- stack(rastListBorForABF)
#Create mean and sd rasters of BorFor the scenarios
avg_BorForABF <- calc(Stack_BorForABF,mean)
sd_BorForABF <- calc(Stack_BorForABF,fun=var)
sd_BorForABF <- calc(sd_BorForABF,fun=sqrt)

writeRaster(avg_BorForABF, "avg_BorForABF.tif")
writeRaster(sd_BorForABF, "sd_BorForABF.tif")

##calculate mean pixel in caribou ranges vs. outside
# Value extraction
MeanPixBorForabf<- extract(avg_BorForABF, caribou_lcc, fun=mean, na.rm=T,df=TRUE)
sdPixBorForabf<- unlist(lapply(extract(avg_BorForABF, caribou_lcc),sd, na.rm=T))
summaryBorForAbf <- cbind(MeanPixBorForabf, sdPixBorForabf, caribou_lcc$Risk_Assessment, caribou_lcc$Local_pop)
write.csv(summaryBorForAbf, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/RangePix_BorForAbf.csv")



BorForAbf_RNSS <- CarSF %>% filter(RiskEW2== "RNSS") %>% mask(avg_BorForABF, .)##mask the RNSS ranges
BorForAbf_RnssRss <- CarSF %>% filter(RiskEW2== "RNSS/RSS") %>% mask(avg_BorForABF, .)##mask the RNSS/RSS ranges
BorForAbf_RSS <- CarSF %>% filter(RiskEW2== "RSS") %>% mask(avg_BorForABF, .)##mask the RSS ranges
BorForAbf_BorForranges <- mask(avg_BorForABF, CarSF)##mask BorFor the ranges
BorForAbf_BorForoutside <- mask(avg_BorForABF, CarSF, inverse=TRUE)## inverse mask to get BorFor cells outside ranges
BorForAbf_BorForpas <- mask(avg_BorForABF, BorealPAs)##mask the protected areas

#calculate cell stats mean and sd for each raster above
cellStats(BorForAbf_RNSS, stat='mean', na.rm=TRUE)#0.403731
cellStats(BorForAbf_RNSS, stat='sd', na.rm=TRUE)#0.2345052

cellStats(BorForAbf_RnssRss, stat='mean', na.rm=TRUE)#0.529678
cellStats(BorForAbf_RnssRss, stat='sd', na.rm=TRUE)#0.2013277

cellStats(BorForAbf_RSS, stat='mean', na.rm=TRUE)#0.5842085
cellStats(BorForAbf_RSS, stat='sd', na.rm=TRUE)#0.2461572

cellStats(BorForAbf_BorForranges, stat='mean', na.rm=TRUE)#0.5446821
cellStats(BorForAbf_BorForranges, stat='sd', na.rm=TRUE)#0.2424374

cellStats(BorForAbf_BorForoutside, stat='mean', na.rm=TRUE)#0.465265
cellStats(BorForAbf_BorForoutside, stat='sd', na.rm=TRUE)#0.2462659

cellStats(BorForAbf_BorForpas, stat='mean', na.rm=TRUE)#0.5051985
cellStats(BorForAbf_BorForpas, stat='sd', na.rm=TRUE)#0.2525648

length(BorForAbf_BorForranges[!is.na(BorForAbf_BorForranges)])#
BorForAbf_random <- sampleRandom(avg_BorForABF, size=length(BorForAbf_BorForranges[!is.na(BorForAbf_BorForranges)]), na.rm=TRUE)
mean(BorForAbf_random)#0.5000403
sd(BorForAbf_random)#0.2477469



#plot the raster mean 
plot(trim(avg_BorForABF), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(avg_BorForABF, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD
library(RColorBrewer)
colRdPu <- rev(brewer.pal(6, "PRGn"))
bluegreen.colors6 <- colorRampPalette(c("#FFF68F", "greenyellow", "green3", "#48D1CC",  "blue", "navy"), space="Lab")
cutsSD <- c(0.0, 0.10, 0.20,0.30, 0.40, 0.50)#set breaks

plot(trim(sd_BorForABF), col=colRdPu,zlim=c(0,0.5), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(sd_BorForABF, legend.only=TRUE, col=colRdPu, breaks=cutsSD,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.10, 0.20,0.30, 0.40), 
                    labels=c(0.10, 0.20,0.30, 0.40)))
library(rgdal)
