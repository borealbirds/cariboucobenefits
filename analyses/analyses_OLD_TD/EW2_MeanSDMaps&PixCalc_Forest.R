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
###Creating Mean and SD rasters for the Forest CAZ scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_ForestCAZ")

file_listForestCAZ <- list.files(pattern = "rank.compressed.tif$")
rastListForestCAZ <- lapply(file_listForestCAZ, FUN=raster)
Stack_ForestCAZ <- stack(rastListForestCAZ)
#Create mean and sd rasters of Forest the scenarios
avg_ForestCAZ <- calc(Stack_ForestCAZ,mean)
sd_ForestCAZ <- calc(Stack_ForestCAZ,var)
sd_ForestCAZ <- calc(sd_ForestCAZ,sqrt)

writeRaster(avg_ForestCAZ, "avg_ForestCAZ.tif")
writeRaster(sd_ForestCAZ, "sd_ForestCAZ.tif")
##calculate mean pixel in caribou ranges vs. outside
# Value extraction
MeanPixForestcaz<- extract(avg_ForestCAZ, caribou_lcc, fun=mean, na.rm=T,df=TRUE)#get the mean pixel value within each polygon
sdPixForestcaz<- unlist(lapply(extract(avg_ForestCAZ, caribou_lcc),sd, na.rm=T))#get the SD
summaryForestcaz <- cbind(MeanPixForestcaz, sdPixForestcaz, caribou_lcc$Risk_Assessment, caribou_lcc$Local_pop)
write.csv(summaryForestcaz, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/RangePix_ForestCaz.csv")


##mask the average map to get rasters for the ranges and risk assessments

ForestCaz_RNSS <- CarSF %>% filter(RiskEW2== "RNSS") %>% mask(avg_ForestCAZ, .)##mask the RNSS ranges
ForestCaz_RnssRss <- CarSF %>% filter(RiskEW2== "RNSS/RSS") %>% mask(avg_ForestCAZ, .)##mask the RNSS/RSS ranges
ForestCaz_RSS <- CarSF %>% filter(RiskEW2== "RSS") %>% mask(avg_ForestCAZ, .)##mask the RSS ranges
ForestCaz_Forestranges <- mask(avg_ForestCAZ, CarSF)##mask Forest the ranges
ForestCaz_Forestoutside <- mask(avg_ForestCAZ, CarSF, inverse=TRUE)## inverse mask to get Forest cells outside ranges
ForestCaz_Forestpas <- mask(avg_ForestCAZ, BorealPAs)##mask the protected areas

#calculate cell stats mean and sd for each raster above
cellStats(ForestCaz_RNSS, stat='mean', na.rm=TRUE)#0.4103204
cellStats(ForestCaz_RNSS, stat='sd', na.rm=TRUE)#0.175039

cellStats(ForestCaz_RnssRss, stat='mean', na.rm=TRUE)#0.4299901
cellStats(ForestCaz_RnssRss, stat='sd', na.rm=TRUE)#0.2137739

cellStats(ForestCaz_RSS, stat='mean', na.rm=TRUE)#0.4202961
cellStats(ForestCaz_RSS, stat='sd', na.rm=TRUE)#0.2005256

cellStats(ForestCaz_Forestranges, stat='mean', na.rm=TRUE)#0.4210425
cellStats(ForestCaz_Forestranges, stat='sd', na.rm=TRUE)#0.2001773

cellStats(ForestCaz_Forestoutside, stat='mean', na.rm=TRUE)#0.56138
cellStats(ForestCaz_Forestoutside, stat='sd', na.rm=TRUE)#0.2444625

cellStats(ForestCaz_Forestpas, stat='mean', na.rm=TRUE)#0.5396329
cellStats(ForestCaz_Forestpas, stat='sd', na.rm=TRUE)#0.2568136

length(ForestCaz_Forestranges[!is.na(ForestCaz_Forestranges)])#2316741
ForestCaz_random <- sampleRandom(avg_ForestCAZ, size=length(ForestCaz_Forestranges[!is.na(ForestCaz_Forestranges)]), na.rm=TRUE)
mean(ForestCaz_random)#0.5002373
sd(ForestCaz_random)#0.2367589


#plot the raster mean 
plot(trim(avg_ForestCAZ), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(avg_ForestCAZ, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD
library(RColorBrewer)
colRdPu <- rev(brewer.pal(6, "PRGn"))
bluegreen.colors6 <- colorRampPalette(c("#FFF68F", "greenyellow", "green3", "#48D1CC",  "blue", "navy"), space="Lab")
cutsSD <- c(0.0, 0.10, 0.20,0.30, 0.40, 0.50)#set breaks

plot(trim(sd_ForestCAZ), col=colRdPu,zlim=c(0,0.5), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(sd_ForestCAZ, legend.only=TRUE, col=colRdPu, breaks=cutsSD,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.10, 0.20,0.30, 0.40), 
                    labels=c(0.10, 0.20,0.30, 0.40)))




################
###Creating Mean and SD rasters for the Forest ABF scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_ForestABF")

file_listForestABF <- list.files(pattern = "rank.compressed.tif$")
rastListForestABF <- lapply(file_listForestABF, FUN=raster)
Stack_ForestABF <- stack(rastListForestABF)
#Create mean and sd rasters of Forest the scenarios
avg_ForestABF <- calc(Stack_ForestABF,mean)
sd_ForestABF <- calc(Stack_ForestABF,fun=var)
sd_ForestABF <- calc(sd_ForestABF,fun=sqrt)

writeRaster(sd_ForestABF, "sd_ForestABF.tif")
writeRaster(avg_ForestABF, "avg_ForestABF.tif")
##calculate mean pixel in caribou ranges vs. outside
# Value extraction
MeanPixForestabf<- extract(avg_ForestABF, caribou_lcc, fun=mean, na.rm=T,df=TRUE)
sdPixForestabf<- unlist(lapply(extract(avg_ForestABF, caribou_lcc),sd, na.rm=T))
summaryForestAbf <- cbind(MeanPixForestabf, sdPixForestabf, caribou_lcc$Risk_Assessment, caribou_lcc$Local_pop)
write.csv(summaryForestAbf, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/RangePix_ForestAbf.csv")



ForestAbf_RNSS <- CarSF %>% filter(RiskEW2== "RNSS") %>% mask(avg_ForestABF, .)##mask the RNSS ranges
ForestAbf_RnssRss <- CarSF %>% filter(RiskEW2== "RNSS/RSS") %>% mask(avg_ForestABF, .)##mask the RNSS/RSS ranges
ForestAbf_RSS <- CarSF %>% filter(RiskEW2== "RSS") %>% mask(avg_ForestABF, .)##mask the RSS ranges
ForestAbf_Forestranges <- mask(avg_ForestABF, CarSF)##mask Forest the ranges
ForestAbf_Forestoutside <- mask(avg_ForestABF, CarSF, inverse=TRUE)## inverse mask to get Forest cells outside ranges
ForestAbf_Forestpas <- mask(avg_ForestABF, BorealPAs)##mask the protected areas

#calculate cell stats mean and sd for each raster above
cellStats(ForestAbf_RNSS, stat='mean', na.rm=TRUE)#0.4800205
cellStats(ForestAbf_RNSS, stat='sd', na.rm=TRUE)#0.1621995

cellStats(ForestAbf_RnssRss, stat='mean', na.rm=TRUE)#0.5699059
cellStats(ForestAbf_RnssRss, stat='sd', na.rm=TRUE)#0.1726626

cellStats(ForestAbf_RSS, stat='mean', na.rm=TRUE)#0.5086075
cellStats(ForestAbf_RSS, stat='sd', na.rm=TRUE)#0.2388448

cellStats(ForestAbf_Forestranges, stat='mean', na.rm=TRUE)#0.5167529
cellStats(ForestAbf_Forestranges, stat='sd', na.rm=TRUE)#0.2188909

cellStats(ForestAbf_Forestoutside, stat='mean', na.rm=TRUE)#0.4869768
cellStats(ForestAbf_Forestoutside, stat='sd', na.rm=TRUE)#0.2121787

cellStats(ForestAbf_Forestpas, stat='mean', na.rm=TRUE)#0.5554179
cellStats(ForestAbf_Forestpas, stat='sd', na.rm=TRUE)#0.2441732

length(ForestAbf_Forestranges[!is.na(ForestAbf_Forestranges)])#2316741
ForestAbf_random <- sampleRandom(avg_ForestABF, size=length(ForestAbf_Forestranges[!is.na(ForestAbf_Forestranges)]), na.rm=TRUE)
mean(ForestAbf_random)#0.5000775
sd(ForestAbf_random)#0.2156531


#plot the raster mean 
plot(trim(avg_ForestABF), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(avg_ForestABF, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD
library(RColorBrewer)
colRdPu <- rev(brewer.pal(6, "PRGn"))
bluegreen.colors6 <- colorRampPalette(c("#FFF68F", "greenyellow", "green3", "#48D1CC",  "blue", "navy"), space="Lab")
cutsSD <- c(0.0, 0.10, 0.20,0.30, 0.40, 0.50)#set breaks

plot(trim(sd_ForestABF), col=colRdPu,zlim=c(0,0.5), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(sd_ForestABF, legend.only=TRUE, col=colRdPu, breaks=cutsSD,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.10, 0.20,0.30, 0.40), 
                    labels=c(0.10, 0.20,0.30, 0.40)))

