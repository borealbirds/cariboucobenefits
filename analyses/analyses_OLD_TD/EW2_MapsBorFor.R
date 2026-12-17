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

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Outputs_final/Outputs_BorFor")

#prov/terr boundaries for figures
provstate <- st_read("W:/R-Drive-RR-ReSearch/Boreal/DataStuff/SpatialData/basemaps/province_state_line.shp")
tm_shape(provstate) + tm_lines()#view

##set colour pallette and breaks for figures
bluegreen.colors2 <- colorRampPalette(c("lightyellow","lightyellow1","#FFFACD", "khaki1",  "greenyellow", "green2",  "mediumturquoise", "#007FFF", "blue", "navy"), space="Lab")
cuts <- c(0.0, 0.10, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90, 1.0)#set breaks


##Boreal Forest CAZ scenarios

dir86 <- "outputs_scenario86/"
file86 <- list.files(dir86,pattern="rank.compressed.tif$")
map86 <- raster(paste(dir86,file86,sep=""))

dir87 <- "outputs_scenario87/"
file87 <- list.files(dir87,pattern="rank.compressed.tif$")
map87 <- raster(paste(dir87,file87,sep=""))

map88 = raster("outputs_scenario88/scenario88.CAZ_CE.rank.compressed.tif")
map89 = raster("outputs_scenario89/scenario89.CAZ_CE.rank.compressed.tif")
map90 = raster("outputs_scenario90/scenario90.CAZ_E.rank.compressed.tif")
map91 = raster("outputs_scenario91/scenario91.CAZ_E.rank.compressed.tif")
map92 = raster("outputs_scenario92/scenario92.CAZ_CE.rank.compressed.tif")
map93 = raster("outputs_scenario93/scenario93.CAZ_CE.rank.compressed.tif")

mapB05 = raster("scenarioB05.CAZ_E.rank.compressed.tif")
mapB06 = raster("scenarioB06.CAZ_E.rank.compressed.tif")
mapB07 = raster("scenarioB07.CAZ_CE.rank.compressed.tif")
mapB08 = raster("scenarioB08.CAZ_CE.rank.compressed.tif")
mapB13 = raster("scenarioB13.ABF_E.rank.compressed.tif")
mapB14 = raster("scenarioB14.ABF_E.rank.compressed.tif")
mapB15 = raster("scenarioB15.ABF_CE.rank.compressed.tif")
mapB16 = raster("scenarioB16.ABF_CE.rank.compressed.tif")
#plot figures
#B01
plot(trim(map86), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map86, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#B02
plot(trim(map87), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map87, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#B03
plot(trim(map88), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map88, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#B04
plot(trim(map89), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map89, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#B05
plot(trim(mapB05), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapB05, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#B06
plot(trim(mapB06), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapB06, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

#B07
plot(trim(mapB07), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapB07, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#B08
plot(trim(mapB08), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapB08, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

##boreal Forest ABF scenarios

dir94 <- "outputs_scenario94/"
file94 <- list.files(dir94,pattern="rank.compressed.tif$")
map94 <- raster(paste(dir94,file94,sep=""))

dir95 <- "outputs_scenario95/"
file95 <- list.files(dir95,pattern="rank.compressed.tif$")
map95 <- raster(paste(dir95,file95,sep=""))

map96 = raster("outputs_scenario96/scenario96.ABF_CE.rank.compressed.tif")
map97 = raster("outputs_scenario97/scenario97.ABF_CE.rank.compressed.tif")
map98 = raster("outputs_scenario98/scenario98.ABF_E.rank.compressed.tif")
map99 = raster("outputs_scenario99/scenario99.ABF_E.rank.compressed.tif")
map100 = raster("outputs_scenario100/scenario100.ABF_CE.rank.compressed.tif")
map101 = raster("outputs_scenario101/scenario101.ABF_CE.rank.compressed.tif")

#B09
plot(trim(map94), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map94, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#B10
plot(trim(map95), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map95, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#B11
plot(trim(map96), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map96, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#B12
plot(trim(map97), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map97, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#B13
plot(trim(mapB13), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapB13, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#B14
plot(trim(mapB14), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapB14, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#B15
plot(trim(mapB15), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapB15, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#B16
plot(trim(mapB16), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapB16, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))