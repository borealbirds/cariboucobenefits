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

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Rasters_Outputs")

#prov/terr boundaries for figures
provstate <- st_read("W:/R-Drive-RR-ReSearch/Boreal/DataStuff/SpatialData/basemaps/province_state_line.shp")
tm_shape(provstate) + tm_lines()#view


#Caribou ranges for figures
caribou <- readOGR("C:/Users/tdochert/TDD/Projects/MultiSpp.Caribou/Data/Caribou/boreal_caribou_ranges.gpkg", "boreal_caribou_ranges")
# crs(caribou)
# Shapefile reprojection
caribou_lcc <- spTransform(caribou, crs("+proj=lcc +lat_0=0 +lon_0=-95 +lat_1=49 +lat_2=77 +x_0=0 +y_0=0 +ellps=GRS80 +units=m +no_defs"))

################
###Creating Mean and SD rasters for the ALL species scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Rasters_Outputs/All")

file_listAll <- list.files(pattern = "rank.compressed.tif$")
rastListAll <- lapply(file_listAll, FUN=raster)
Stack_all <- stack(rastListAll)
#Create mean and sd rasters of all the scenarios
avg_all <- calc(Stack_all,mean)
sd_all <- calc(Stack_all,fun=var)
sd_all <- calc(sd_all,sqrt)

writeRaster(avg_all, "avg_all.tif")
writeRaster(sd_all, "sd_all.tif")

avg_all <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Rasters_Outputs/All/avg_all.tif")
sd_all<-raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Rasters_Outputs/All/sd_all.tif")

cellStats(sd_all, stat='max', na.rm=TRUE)

#load protected area rasters
BorealPAs<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/PAs/BorealPAs.tif")

#set colours and breaks
bluegreen.colors2 <- colorRampPalette(c("lightyellow","lightyellow1","#FFFACD", "khaki1",  "greenyellow", "green2",  "mediumturquoise", "#007FFF", "blue", "navy"), space="Lab")
cuts <- c(0.0, 0.10, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90, 1.0)#set breaks


#plot the raster mean 
plot(trim(avg_all), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
#plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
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
#plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(sd_all, legend.only=TRUE, col=colRdPu, breaks=cutsSD,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.10, 0.20,0.30, 0.40), 
                    labels=c(0.10, 0.20,0.30, 0.40)))


##################################################


################
###Creating Mean and SD rasters for the forest species scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Rasters_Outputs/Forest")

file_listFOR <- list.files(pattern = "rank.compressed.tif$")
rastListFOR <- lapply(file_listFOR, FUN=raster)
Stack_FOR <- stack(rastListFOR)
#Create mean and sd rasters of all the scenarios
avg_for <- calc(Stack_FOR,mean)
sd_for <- calc(Stack_FOR,fun=var)
sd_for <- calc(sd_for,sqrt)

writeRaster(avg_for, "avg_for.tif")
writeRaster(sd_for, "sd_for.tif")

avg_for <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Rasters_Outputs/Forest/avg_for.tif")
sd_for<-raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Rasters_Outputs/Forest/sd_for.tif")

cellStats(sd_for, stat='max', na.rm=TRUE)


#plot the raster mean 
plot(trim(avg_for), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
#plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(avg_for, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD

plot(trim(sd_for), col=colRdPu,zlim=c(0,0.5), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
#plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(sd_for, legend.only=TRUE, col=colRdPu, breaks=cutsSD,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.10, 0.20,0.30, 0.40), 
                    labels=c(0.10, 0.20,0.30, 0.40)))

################
###Creating Mean and SD rasters for the BOREAL FOREST SPECIES scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Rasters_Outputs/Forest")

file_listBorFor <- list.files(pattern = "rank.compressed.tif$")
rastListBorFor <- lapply(file_listBorFor, FUN=raster)
Stack_BorFor <- stack(rastListBorFor)
#Create mean and sd rasters of all the scenarios
avg_BorFor <- calc(Stack_BorFor,mean)
sd_BorFor <- calc(Stack_BorFor,fun=var)
sd_BorFor <- calc(sd_BorFor,sqrt)

writeRaster(avg_BorFor, "avg_BorFor.tif")
writeRaster(sd_BorFor, "sd_BorFor.tif")

avg_BorFor <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Rasters_Outputs/BorFor/avg_BorFor.tif")
sd_BorFor<-raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Rasters_Outputs/BorFor/sd_BorFor.tif")

cellStats(sd_BorFor, stat='max', na.rm=TRUE)


#plot the raster mean 
plot(trim(avg_BorFor), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
#plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(avg_BorFor, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD

plot(trim(sd_BorFor), col=colRdPu,zlim=c(0,0.5), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
#plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(sd_BorFor, legend.only=TRUE, col=colRdPu, breaks=cutsSD,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.10, 0.20,0.30, 0.40), 
                    labels=c(0.10, 0.20,0.30, 0.40)))

################
###Creating Mean and SD rasters for the WETLAND SPECIES scenarios
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Rasters_Outputs/Wetland")

file_listWet <- list.files(pattern = "rank.compressed.tif$")
rastListWet <- lapply(file_listWet, FUN=raster)
Stack_Wet <- stack(rastListWet)
#Create mean and sd rasters of all the scenarios
avg_Wet <- calc(Stack_Wet,mean)
sd_Wet <- calc(Stack_Wet,fun=var)
sd_Wet <- calc(sd_Wet,sqrt)

writeRaster(avg_Wet, "avg_Wet.tif")
writeRaster(sd_Wet, "sd_Wet.tif")

avg_Wet <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Rasters_Outputs/Wetland/avg_Wet.tif")
sd_Wet<-raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Rasters_Outputs/Wetland/sd_Wet.tif")

cellStats(sd_Wet, stat='max', na.rm=TRUE)


#plot the raster mean 
plot(trim(avg_Wet), col=bluegreen.colors2(10),zlim=c(0,1), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
#plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(avg_Wet, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#plot raster SD

plot(trim(sd_Wet), col=colRdPu,zlim=c(0,0.5), axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
#plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(sd_Wet, legend.only=TRUE, col=colRdPu, breaks=cutsSD,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.10, 0.20,0.30, 0.40), 
                    labels=c(0.10, 0.20,0.30, 0.40)))


