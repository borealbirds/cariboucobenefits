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
###Creating Mean and SD rasters for  ALL 64 scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_All")

file_listAll <- list.files(pattern = "rank.compressed.tif$")
rastListAll <- lapply(file_listAll, FUN=raster)
Stack_all <- stack(rastListAll)
#Create mean and sd rasters of all the scenarios
avg_all <- calc(Stack_all,mean)
sd_all <- calc(Stack_all,var)
sd_all <- calc(sd_all,sqrt)
writeRaster(avg_all, "avg_all.tif")
writeRaster(sd_all, "sd_all.tif")

#set colours and breaks
bluegreen.colors2 <- colorRampPalette(c("lightyellow","lightyellow1","#FFFACD", "khaki1",  "greenyellow", "green2",  "mediumturquoise", "#007FFF", "blue", "navy"), space="Lab")
cuts10 <- c(0.0, 0.10, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90, 1.0)#set breaks

#plot the raster mean 
plot(trim(avg_all), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(avg_all, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD
library(RColorBrewer)
colRdPu <- rev(brewer.pal(6, "PRGn"))
bluegreen.colors6 <- colorRampPalette(c("#FFF68F", "greenyellow", "green3", "#48D1CC",  "blue", "navy"), space="Lab")
cutsSD <- c(0.0, 0.10, 0.20,0.30, 0.40, 0.50)#set breaks

plot(trim(sd_all), col=colRdPu,zlim=c(0,0.5), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(sd_all, legend.only=TRUE, col=colRdPu, breaks=cutsSD,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.10, 0.20,0.30, 0.40), 
                    labels=c(0.10, 0.20,0.30, 0.40)))

###Creating Mean and SD rasters for the ALL CAZ scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZ")

file_listAllCAZ <- list.files(pattern = "rank.compressed.tif$")
rastListAllCAZ <- lapply(file_listAllCAZ, FUN=raster)
Stack_allCAZ <- stack(rastListAllCAZ)
#Create mean and sd rasters of all the scenarios
avg_allCAZ <- calc(Stack_allCAZ,mean)
sd_allCAZ <- calc(Stack_allCAZ,var)
sd_allCAZ <- calc(sd_allCAZ,sqrt)
writeRaster(avg_allCAZ, "avg_allCAZ.tif")
writeRaster(sd_allCAZ, "sd_allCAZ.tif")
avg_allCAZ <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZ/avg_allCAZ.tif")
sd_allCAZ<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZ/sd_allCAZ.tif")

##calculate mean pixel in caribou ranges vs. outside
# Value extraction
MeanPixAllcaz<- extract(avg_allCAZ, caribou_lcc, fun=mean, na.rm=T,df=TRUE)#get the mean pixel value within each polygon
sdPixAllcaz<- unlist(lapply(extract(avg_allCAZ, caribou_lcc),sd, na.rm=T))#get the SD

RNSS<- st_as_sf(caribou_lcc) %>% filter(RiskEW2=="RNSS")
RSS<- st_as_sf(caribou_lcc) %>% filter(RiskEW2=="RSS")
RNSSrss<- st_as_sf(caribou_lcc) %>% filter(RiskEW2=="RNSS/RSS")

extALLcaz <- extract(avg_allCAZ, caribou_lcc, method='simple', na.rm=T)
summaryAllcaz <- cbind(MeanPixAllcaz, sdPixAllcaz, caribou_lcc$Risk_Assessment, caribou_lcc$Local_pop)
write.csv(summaryAllcaz, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/RangePix_AllCaz.csv")


##mask the average map to get rasters for the ranges and risk assessments

AllCaz_RNSS <- CarSF %>% filter(RiskEW2== "RNSS") %>% mask(avg_allCAZ, .)##mask the RNSS ranges
AllCaz_RnssRss <- CarSF %>% filter(RiskEW2== "RNSS/RSS") %>% mask(avg_allCAZ, .)##mask the RNSS/RSS ranges
AllCaz_RSS <- CarSF %>% filter(RiskEW2== "RSS") %>% mask(avg_allCAZ, .)##mask the RSS ranges
AllCaz_Allranges <- mask(avg_allCAZ, CarSF)##mask all the ranges
AllCaz_Alloutside <- mask(avg_allCAZ, CarSF, inverse=TRUE)## inverse mask to get all cells outside ranges
AllCaz_Allpas <- mask(avg_allCAZ, BorealPAs)##mask the protected areas

#calculate cell stats mean and sd for each raster above
cellStats(AllCaz_RNSS, stat='mean', na.rm=TRUE)#0.3616036
cellStats(AllCaz_RNSS, stat='sd', na.rm=TRUE)#0.1597357

cellStats(AllCaz_RnssRss, stat='mean', na.rm=TRUE)#0.4645794
cellStats(AllCaz_RnssRss, stat='sd', na.rm=TRUE)#0.1803738

cellStats(AllCaz_RSS, stat='mean', na.rm=TRUE)#0.4127011
cellStats(AllCaz_RSS, stat='sd', na.rm=TRUE)#0.1862332

cellStats(AllCaz_Allranges, stat='mean', na.rm=TRUE)#0.4175388
cellStats(AllCaz_Allranges, stat='sd', na.rm=TRUE)#0.1843384

cellStats(AllCaz_Alloutside, stat='mean', na.rm=TRUE)#0.5641036
cellStats(AllCaz_Alloutside, stat='sd', na.rm=TRUE)#0.2284831

cellStats(AllCaz_Allpas, stat='mean', na.rm=TRUE)#0.5688874
cellStats(AllCaz_Allpas, stat='sd', na.rm=TRUE)#0.2453967

length(AllCaz_Allranges[!is.na(AllCaz_Allranges)])#2316741
AllCaz_random <- sampleRandom(avg_allCAZ, size=length(AllCaz_Allranges[!is.na(AllCaz_Allranges)]), na.rm=TRUE)
mean(AllCaz_random)#0.4998699+0.5000609
sd(AllCaz_random)#0.2225608+0.2225304

#set colours and breaks
bluegreen.colors2 <- colorRampPalette(c("lightyellow","lightyellow1","#FFFACD", "khaki1",  "greenyellow", "green2",  "mediumturquoise", "#007FFF", "blue", "navy"), space="Lab")
cuts <- c(0.0, 0.10, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90, 1.0)#set breaks

#plot the raster mean 
plot(trim(avg_allCAZ), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
#plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(avg_allCAZ, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD
library(RColorBrewer)
colRdPu <- rev(brewer.pal(6, "PRGn"))
bluegreen.colors6 <- colorRampPalette(c("#FFF68F", "greenyellow", "green3", "#48D1CC",  "blue", "navy"), space="Lab")
cutsSD <- c(0.0, 0.10, 0.20,0.30, 0.40, 0.50)#set breaks

plot(trim(sd_allCAZ), col=colRdPu,zlim=c(0,0.5), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(sd_allCAZ, legend.only=TRUE, col=colRdPu, breaks=cutsSD,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.10, 0.20,0.30, 0.40), 
                    labels=c(0.10, 0.20,0.30, 0.40)))

cellStats(sd_allCAZ, stat='max', na.rm=TRUE)


################
###Creating Mean and SD rasters for the ALL ABF scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllABF")

file_listAllABF <- list.files(pattern = "rank.compressed.tif$")
rastListAllABF <- lapply(file_listAllABF, FUN=raster)
Stack_allABF <- stack(rastListAllABF)
#Create mean and sd rasters of all the scenarios
avg_allABF <- calc(Stack_allABF,mean)
sd_allABF <- calc(Stack_allABF,fun=var)
sd_allABF <- calc(sd_allABF,sqrt)

writeRaster(avg_allABF, "avg_allABF.tif")
writeRaster(sd_allABF, "sd_allABF.tif")

avg_allABF <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllABF/avg_allABF.tif")
sd_allABF<-raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllABF/sd_allABF.tif")
##calculate mean pixel in caribou ranges vs. outside
# Value extraction
MeanPixAllabf<- extract(avg_allABF, caribou_lcc, fun=mean, na.rm=T,df=TRUE)
sdPixAllabf<- unlist(lapply(extract(avg_allABF, caribou_lcc),sd, na.rm=T))
summaryAllAbf <- cbind(MeanPixAllabf, sdPixAllabf, caribou_lcc$Risk_Assessment, caribou_lcc$Local_pop)
write.csv(summaryAllAbf, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/RangePix_AllAbf.csv")



AllAbf_RNSS <- CarSF %>% filter(RiskEW2== "RNSS") %>% mask(avg_allABF, .)##mask the RNSS ranges
AllAbf_RnssRss <- CarSF %>% filter(RiskEW2== "RNSS/RSS") %>% mask(avg_allABF, .)##mask the RNSS/RSS ranges
AllAbf_RSS <- CarSF %>% filter(RiskEW2== "RSS") %>% mask(avg_allABF, .)##mask the RSS ranges
AllAbf_Allranges <- mask(avg_allABF, CarSF)##mask all the ranges
AllAbf_Alloutside <- mask(avg_allABF, CarSF, inverse=TRUE)## inverse mask to get all cells outside ranges
AllAbf_Allpas <- mask(avg_allABF, BorealPAs)##mask the protected areas

#calculate cell stats mean and sd for each raster above
cellStats(AllAbf_RNSS, stat='mean', na.rm=TRUE)#0.4826733
cellStats(AllAbf_RNSS, stat='sd', na.rm=TRUE)#0.1572061

cellStats(AllAbf_RnssRss, stat='mean', na.rm=TRUE)#0.584962
cellStats(AllAbf_RnssRss, stat='sd', na.rm=TRUE)#0.171598

cellStats(AllAbf_RSS, stat='mean', na.rm=TRUE)#0.4599355
cellStats(AllAbf_RSS, stat='sd', na.rm=TRUE)#0.2261426

cellStats(AllAbf_Allranges, stat='mean', na.rm=TRUE)#0.4903627
cellStats(AllAbf_Allranges, stat='sd', na.rm=TRUE)#0.214041

cellStats(AllAbf_Alloutside, stat='mean', na.rm=TRUE)#0.507492
cellStats(AllAbf_Alloutside, stat='sd', na.rm=TRUE)#0.2075464

cellStats(AllAbf_Allpas, stat='mean', na.rm=TRUE)#0.5751947
cellStats(AllAbf_Allpas, stat='sd', na.rm=TRUE)#0.2340628

length(AllAbf_Allranges[!is.na(AllAbf_Allranges)])#
AllAbf_random <- sampleRandom(avg_allABF, size=length(AllAbf_Allranges[!is.na(AllAbf_Allranges)]), na.rm=TRUE)
mean(AllAbf_random)#
sd(AllAbf_random)#


#plot the raster mean 
plot(trim(avg_allABF), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
#plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(avg_allABF, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD
library(RColorBrewer)
colRdPu <- rev(brewer.pal(6, "PRGn"))
bluegreen.colors6 <- colorRampPalette(c("#FFF68F", "greenyellow", "green3", "#48D1CC",  "blue", "navy"), space="Lab")
cutsSD <- c(0.0, 0.10, 0.20,0.30, 0.40, 0.50)#set breaks

plot(trim(sd_allABF), col=colRdPu,zlim=c(0,0.5), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(sd_allABF, legend.only=TRUE, col=colRdPu, breaks=cutsSD,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.10, 0.20,0.30, 0.40), 
                    labels=c(0.10, 0.20,0.30, 0.40)))

cellStats(sd_allCAZ, stat='max', na.rm=TRUE)


