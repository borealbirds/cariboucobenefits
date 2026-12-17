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
CarSF <- st_as_sf(caribou_lcc)

#set colours and breaks
bluegreen.colors2 <- colorRampPalette(c("lightyellow","lightyellow1","#FFFACD", "khaki1",  "greenyellow", "green2",  "mediumturquoise", "#007FFF", "blue", "navy"), space="Lab")
cuts <- c(0.0, 0.10, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90, 1.0)#set breaks



#######################################
###Creating Mean and SD rasters for the ALL CAZ scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZ")

file_listAllCAZ <- list.files(pattern = "rank.compressed.tif$")
rastListAllCAZ <- lapply(file_listAllCAZ, FUN=raster)
Stack_allCAZ <- stack(rastListAllCAZ)
#Create mean and sd rasters of all the scenarios
avg_allCAZ <- calc(Stack_allCAZ,mean)
sd_allCAZ <- calc(Stack_allCAZ,sd)

##calculate mean pixel in caribou ranges vs. outside
# Value extraction
MeanPixAllcaz<- extract(avg_allCAZ, caribou_lcc, fun=mean, na.rm=T,df=TRUE)#get the mean pixel value within each polygon
sdPixAllcaz<- unlist(lapply(extract(avg_allCAZ, caribou_lcc),sd, na.rm=T))#get the SD
summaryAllcaz <- cbind(MeanPixAllcaz, sdPixAllcaz, caribou_lcc$Risk_Assessment, caribou_lcc$Local_pop)
MeanPixAllcaz <- mask(avg_allCAZ, caribou_lcc[caribou_lcc@data$Risk_Assessment == "RNSS, very unlikely"])

##mask the average map to get rasters for the ranges and risk assessments
#group the ranges into 3 risk groups
caribou_lcc@data$RiskEW2[(as.character(caribou_lcc@data$Risk_Assessment)) == "RNSS, very unlikely"] <- "RNSS"
caribou_lcc@data$RiskEW2[(as.character(caribou_lcc@data$Risk_Assessment)) == "RNSS, unlikely"] <- "RNSS"
caribou_lcc@data$RiskEW2[(as.character(caribou_lcc@data$Risk_Assessment)) == "RNSS/RSS, as likely as not"] <- "RNSS/RSS"
caribou_lcc@data$RiskEW2[(as.character(caribou_lcc@data$Risk_Assessment)) == "RSS, likely"] <- "RSS"


test <- CarSF %>% filter(Risk_Assessment== "RNSS, very unlikely") %>% mask(avg_allCAZ, .)


##assign colours to the polygon risk assessment values
caribou_lcc@data$COLOUR[(as.character(caribou_lcc@data$Risk_Assessment)) == "RNSS, very unlikely"] <- "#D55E00"
caribou_lcc@data$COLOUR[(as.character(caribou_lcc@data$Risk_Assessment)) == "RNSS, unlikely"] <- "#D55E00"
caribou_lcc@data$COLOUR[(as.character(caribou_lcc@data$Risk_Assessment)) == "RNSS/RSS, as likely as not"] <- "#E69F00"
caribou_lcc@data$COLOUR[(as.character(caribou_lcc@data$Risk_Assessment)) == "RSS, likely"] <- "black"

#plot the raster mean 
plot(trim(avg_allCAZ), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(avg_allCAZ, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD
plot(trim(sd_allCAZ), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE,  box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(sd_allCAZ, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))




################
###Creating Mean and SD rasters for the ALL ABF scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllABF")

file_listAllABF <- list.files(pattern = "rank.compressed.tif$")
rastListAllABF <- lapply(file_listAllABF, FUN=raster)
Stack_allABF <- stack(rastListAllABF)
#Create mean and sd rasters of all the scenarios
avg_allABF <- calc(Stack_allABF,mean)
sd_allABF <- calc(Stack_allABF,sd)

##calculate mean pixel in caribou ranges vs. outside
# Value extraction
MeanPixAllabf<- extract(avg_allABF, caribou_lcc, fun=mean, na.rm=T,df=TRUE)
sdPixAllabf<- unlist(lapply(extract(avg_allABF, caribou_lcc),sd, na.rm=T))
summaryAllcaz <- cbind(MeanPixAllabf, sdPixAllabf, caribou_lcc$Risk_Assessment, caribou_lcc$Local_pop)


#plot the raster mean 
plot(trim(avg_allABF), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(avg_allABF, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD
plot(trim(sd_allABF), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(sd_allABF, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))






################################
###Creating Mean and SD rasters for the Forest CAZ scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_ForestCAZ")

file_listForCAZ <- list.files(pattern = "rank.compressed.tif$")
rastListForCAZ <- lapply(file_listForCAZ, FUN=raster)
Stack_forCAZ <- stack(rastListForCAZ)
#Create mean and sd rasters of all the scenarios
avg_forCAZ <- calc(Stack_forCAZ,mean)
sd_forCAZ <- calc(Stack_forCAZ,sd)

#plot the raster mean 
plot(trim(avg_forCAZ), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(avg_forCAZ, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD
plot(trim(sd_forCAZ), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(sd_forCAZ, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))


###Creating Mean and SD rasters for the Forest ABF scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllForestABF")

file_listForABF <- list.files(pattern = "rank.compressed.tif$")
rastListForABF <- lapply(file_listForABF, FUN=raster)
Stack_forABF <- stack(rastListForABF)
#Create mean and sd rasters of all the scenarios
avg_forABF <- calc(Stack_forABF,mean)
sd_forABF <- calc(Stack_forABF,sd)

#plot the raster mean 
plot(trim(avg_forABF), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(avg_forABF, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD
plot(trim(sd_forABF), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE,  box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(sd_forABF, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))