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

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Outputs_final/Outputs_Forest")

#prov/terr boundaries for figures
provstate <- st_read("W:/R-Drive-RR-ReSearch/Boreal/DataStuff/SpatialData/basemaps/province_state_line.shp")
tm_shape(provstate) + tm_lines()#view

##set colour pallette and breaks for figures
bluegreen.colors2 <- colorRampPalette(c("lightyellow","lightyellow1","#FFFACD", "khaki1",  "greenyellow", "green2",  "mediumturquoise", "#007FFF", "blue", "navy"), space="Lab")
cuts <- c(0.0, 0.10, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90, 1.0)#set breaks


##Forest CAZ scenarios

dir74 <- "outputs_scenario74/"
file74 <- list.files(dir74,pattern="rank.compressed.tif$")
map74 <- raster(paste(dir74,file74,sep=""))

dir75 <- "outputs_scenario75/"
file75 <- list.files(dir75,pattern="rank.compressed.tif$")
map75 <- raster(paste(dir75,file75,sep=""))

map76 = raster("outputs_scenario76b/scenario76.CAZ_CE.rank.compressed.tif")
map77 = raster("outputs_scenario77b/scenario77.CAZ_CE.rank.compressed.tif")
map62 = raster("outputs_scenario62/scenario62.CAZ_E.rank.compressed.tif")
map63 = raster("outputs_scenario63/scenario63.CAZ_E.rank.compressed.tif")
map82 = raster("outputs_scenario82/scenario82.CAZ_CE.rank.compressed.tif")
map83 = raster("outputs_scenario83/scenario83.CAZ_CE.rank.compressed.tif")

#plot figures
#F01
plot(trim(map74), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map74, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#F02
plot(trim(map75), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map75, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#F03
plot(trim(map76), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map76, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#F04
plot(trim(map77), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map77, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#F05
plot(trim(map62), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map62, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#F06
plot(trim(map63), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map63, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#F07
plot(trim(map82), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map82, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
##F08
plot(trim(map83), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map83, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

##Forest ABF scenarios

dir78 <- "outputs_scenario78/"
file78 <- list.files(dir78,pattern="rank.compressed.tif$")
map78 <- raster(paste(dir78,file78,sep=""))

dir79 <- "outputs_scenario79/"
file79 <- list.files(dir79,pattern="rank.compressed.tif$")
map79 <- raster(paste(dir79,file79,sep=""))

map80 = raster("outputs_scenario80b/scenario80.ABF_CE.rank.compressed.tif")
map81 = raster("outputs_scenario81b/scenario81.ABF_CE.rank.compressed.tif")
map64 = raster("outputs_scenario64/scenario64.ABF_E.rank.compressed.tif")
map65 = raster("outputs_scenario65/scenario65.ABF_E.rank.compressed.tif")
map84 = raster("outputs_scenario84/scenario84.ABF_CE.rank.compressed.tif")
map85 = raster("outputs_scenario85/scenario85.ABF_CE.rank.compressed.tif")

#plot figures
#F09
plot(trim(map78), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map78, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#F10
plot(trim(map79), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map79, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#F11
plot(trim(map80), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map80, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#F12
plot(trim(map81), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map81, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#F13
plot(trim(map64), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map64, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#F14
plot(trim(map65), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map65, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#F15
plot(trim(map84), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map84, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#F16
plot(trim(map85), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map85, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))