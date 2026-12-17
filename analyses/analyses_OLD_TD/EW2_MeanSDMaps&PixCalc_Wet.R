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
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
CarSF <- st_as_sf(caribou_lcc)

#load protected area rasters
BorealPAs<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/PAs/BorealPAs.tif")

#set colours and breaks
bluegreen.colors2 <- colorRampPalette(c("lightyellow","lightyellow1","#FFFACD", "khaki1",  "greenyellow", "green2",  "mediumturquoise", "#007FFF", "blue", "navy"), space="Lab")
cuts <- c(0.0, 0.10, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90, 1.0)#set breaks

#######################################
###Creating Mean and SD rasters for the Wet CAZ scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetCAZ")

file_listWetCAZ <- list.files(pattern = "rank.compressed.tif$")
rastListWetCAZ <- lapply(file_listWetCAZ, FUN=raster)
Stack_WetCAZ <- stack(rastListWetCAZ)
#Create mean and sd rasters of Wet the scenarios
avg_WetCAZ <- calc(Stack_WetCAZ,mean)
sd_WetCAZ <- calc(Stack_WetCAZ,var)
sd_WetCAZ <- calc(sd_WetCAZ,sqrt)

writeRaster(avg_WetCAZ, "avg_WetCAZ.tif")
writeRaster(sd_WetCAZ, "sd_WetCAZ.tif")
##calculate mean pixel in caribou ranges vs. outside
# Value extraction
MeanPixWetcaz<- extract(avg_WetCAZ, caribou_lcc, fun=mean, na.rm=T,df=TRUE)#get the mean pixel value within each polygon
sdPixWetcaz<- unlist(lapply(extract(avg_WetCAZ, caribou_lcc),sd, na.rm=T))#get the SD
summaryWetcaz <- cbind(MeanPixWetcaz, sdPixWetcaz, caribou_lcc$Risk_Assessment, caribou_lcc$Local_pop)
write.csv(summaryWetcaz, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/RangePix_WetCaz.csv")


##mask the average map to get rasters for the ranges and risk assessments

WetCaz_RNSS <- CarSF %>% filter(RiskEW2== "RNSS") %>% mask(avg_WetCAZ, .)##mask the RNSS ranges
WetCaz_RnssRss <- CarSF %>% filter(RiskEW2== "RNSS/RSS") %>% mask(avg_WetCAZ, .)##mask the RNSS/RSS ranges
WetCaz_RSS <- CarSF %>% filter(RiskEW2== "RSS") %>% mask(avg_WetCAZ, .)##mask the RSS ranges
WetCaz_Wetranges <- mask(avg_WetCAZ, CarSF)##mask Wet the ranges
WetCaz_Wetoutside <- mask(avg_WetCAZ, CarSF, inverse=TRUE)## inverse mask to get Wet cells outside ranges
WetCaz_Wetpas <- mask(avg_WetCAZ, BorealPAs)##mask the protected areas

#calculate cell stats mean and sd for each raster above
cellStats(WetCaz_RNSS, stat='mean', na.rm=TRUE)#0.4022732
cellStats(WetCaz_RNSS, stat='sd', na.rm=TRUE)#0.1685071

cellStats(WetCaz_RnssRss, stat='mean', na.rm=TRUE)#0.4880049
cellStats(WetCaz_RnssRss, stat='sd', na.rm=TRUE)#0.1843939

cellStats(WetCaz_RSS, stat='mean', na.rm=TRUE)#0.502216
cellStats(WetCaz_RSS, stat='sd', na.rm=TRUE)#0.1918657

cellStats(WetCaz_Wetranges, stat='mean', na.rm=TRUE)#
cellStats(WetCaz_Wetranges, stat='sd', na.rm=TRUE)#

cellStats(WetCaz_Wetoutside, stat='mean', na.rm=TRUE)#0.4982773
cellStats(WetCaz_Wetoutside, stat='sd', na.rm=TRUE)#0.2263679

cellStats(WetCaz_Wetpas, stat='mean', na.rm=TRUE)#0.5456142
cellStats(WetCaz_Wetpas, stat='sd', na.rm=TRUE)#0.213515

length(WetCaz_Wetranges[!is.na(WetCaz_Wetranges)])#2316741
WetCaz_random <- sampleRandom(avg_WetCAZ, size=length(WetCaz_Wetranges[!is.na(WetCaz_Wetranges)]), na.rm=TRUE)
mean(WetCaz_random)#0.5001356
sd(WetCaz_random)#0.2120188



#plot the raster mean 
plot(trim(avg_WetCAZ), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(avg_WetCAZ, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD
library(RColorBrewer)
colRdPu <- rev(brewer.pal(6, "PRGn"))
bluegreen.colors6 <- colorRampPalette(c("#FFF68F", "greenyellow", "green3", "#48D1CC",  "blue", "navy"), space="Lab")
cutsSD <- c(0.0, 0.10, 0.20,0.30, 0.40, 0.50)#set breaks

plot(trim(sd_WetCAZ), col=colRdPu,zlim=c(0,0.5), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(sd_WetCAZ, legend.only=TRUE, col=colRdPu, breaks=cutsSD,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.10, 0.20,0.30, 0.40), 
                    labels=c(0.10, 0.20,0.30, 0.40)))


################
###Creating Mean and SD rasters for the Wet ABF scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetABF")

file_listWetABF <- list.files(pattern = "rank.compressed.tif$")
rastListWetABF <- lapply(file_listWetABF, FUN=raster)
Stack_WetABF <- stack(rastListWetABF)
#Create mean and sd rasters of Wet the scenarios
avg_WetABF <- calc(Stack_WetABF,mean)
sd_WetABF <- calc(Stack_WetABF,fun=var)
sd_WetABF <- calc(sd_WetABF,fun=sqrt)

writeRaster(avg_WetABF, "avg_WetABF.tif")
writeRaster(sd_WetABF, "sd_WetABF.tif")
##calculate mean pixel in caribou ranges vs. outside
# Value extraction
MeanPixWetabf<- extract(avg_WetABF, caribou_lcc, fun=mean, na.rm=T,df=TRUE)
sdPixWetabf<- unlist(lapply(extract(avg_WetABF, caribou_lcc),sd, na.rm=T))
summaryWetAbf <- cbind(MeanPixWetabf, sdPixWetabf, caribou_lcc$Risk_Assessment, caribou_lcc$Local_pop)
write.csv(summaryWetAbf, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/RangePix_WetAbf.csv")



WetAbf_RNSS <- CarSF %>% filter(RiskEW2== "RNSS") %>% mask(avg_WetABF, .)##mask the RNSS ranges
WetAbf_RnssRss <- CarSF %>% filter(RiskEW2== "RNSS/RSS") %>% mask(avg_WetABF, .)##mask the RNSS/RSS ranges
WetAbf_RSS <- CarSF %>% filter(RiskEW2== "RSS") %>% mask(avg_WetABF, .)##mask the RSS ranges
WetAbf_Wetranges <- mask(avg_WetABF, CarSF)##mask Wet the ranges
WetAbf_Wetoutside <- mask(avg_WetABF, CarSF, inverse=TRUE)## inverse mask to get Wet cells outside ranges
WetAbf_Wetpas <- mask(avg_WetABF, BorealPAs)##mask the protected areas

#calculate cell stats mean and sd for each raster above
cellStats(WetAbf_RNSS, stat='mean', na.rm=TRUE)#0.4273688
cellStats(WetAbf_RNSS, stat='sd', na.rm=TRUE)#0.2049407

cellStats(WetAbf_RnssRss, stat='mean', na.rm=TRUE)#0.5914148
cellStats(WetAbf_RnssRss, stat='sd', na.rm=TRUE)#0.2525636

cellStats(WetAbf_RSS, stat='mean', na.rm=TRUE)#0.4580443
cellStats(WetAbf_RSS, stat='sd', na.rm=TRUE)#0.1973198

cellStats(WetAbf_Wetranges, stat='mean', na.rm=TRUE)#0.4860078
cellStats(WetAbf_Wetranges, stat='sd', na.rm=TRUE)#0.2210789

cellStats(WetAbf_Wetoutside, stat='mean', na.rm=TRUE)#0.5108785
cellStats(WetAbf_Wetoutside, stat='sd', na.rm=TRUE)#0.2519692

cellStats(WetAbf_Wetpas, stat='mean', na.rm=TRUE)#0.5533611
cellStats(WetAbf_Wetpas, stat='sd', na.rm=TRUE)#0.2372248

length(WetAbf_Wetranges[!is.na(WetAbf_Wetranges)])#
WetAbf_random <- sampleRandom(avg_WetABF, size=length(WetAbf_Wetranges[!is.na(WetAbf_Wetranges)]), na.rm=TRUE)
mean(WetAbf_random)#
sd(WetAbf_random)#


#plot the raster mean 
plot(trim(avg_WetABF), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(avg_WetABF, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD
library(RColorBrewer)
colRdPu <- rev(brewer.pal(6, "PRGn"))
bluegreen.colors6 <- colorRampPalette(c("#FFF68F", "greenyellow", "green3", "#48D1CC",  "blue", "navy"), space="Lab")
cutsSD <- c(0.0, 0.10, 0.20,0.30, 0.40, 0.50)#set breaks

plot(trim(sd_WetABF), col=colRdPu,zlim=c(0,0.5), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(sd_WetABF, legend.only=TRUE, col=colRdPu, breaks=cutsSD,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.10, 0.20,0.30, 0.40), 
                    labels=c(0.10, 0.20,0.30, 0.40)))

