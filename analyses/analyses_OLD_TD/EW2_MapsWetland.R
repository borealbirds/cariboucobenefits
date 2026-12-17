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

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Outputs_final/Outputs_Wet")

#prov/terr boundaries for figures
provstate <- st_read("W:/R-Drive-RR-ReSearch/Boreal/DataStuff/SpatialData/basemaps/province_state_line.shp")
tm_shape(provstate) + tm_lines()#view

##set colour pallette and breaks for figures
bluegreen.colors2 <- colorRampPalette(c("lightyellow","lightyellow1","#FFFACD", "khaki1",  "greenyellow", "green2",  "mediumturquoise", "#007FFF", "blue", "navy"), space="Lab")
cuts <- c(0.0, 0.10, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90, 1.0)#set breaks


##Forest CAZ scenarios

dirW04 <- "outputs_scenarioW04/"
fileW04 <- list.files(dirW04,pattern="rank.compressed.tif$")
mapW04 <- raster(paste(dirW04,fileW04,sep=""))

mapW12 = raster("outputs_scenarioW12/scenarioW12.ABF_E.rank.compressed.tif")

#plot figures
plot(trim(mapW04), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW04, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

plot(trim(mapW12), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW12, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Submit/OutputRasters_All")
mapW01 = raster("scenarioW01.CAZ_E.rank.compressed.tif")
plot(trim(mapW01), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW01, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
mapW02 = raster("scenarioW02.CAZ_E.rank.compressed.tif")
plot(trim(mapW02), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW02, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
mapW03 = raster("scenarioW03.CAZ_CE.rank.compressed.tif")
plot(trim(mapW03), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW03, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
mapW04 = raster("scenarioW04.CAZ_CE.rank.compressed.tif")
plot(trim(mapW04), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW04, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
mapW05 = raster("scenarioW05.CAZ_E.rank.compressed.tif")
plot(trim(mapW05), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW05, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
mapW06 = raster("scenarioW06.CAZ_E.rank.compressed.tif")
plot(trim(mapW06), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW06, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
mapW07 = raster("scenarioW07.CAZ_CE.rank.compressed.tif")
plot(trim(mapW07), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW07, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

mapW08 = raster("scenarioW08.CAZ_CE.rank.compressed.tif")
plot(trim(mapW08), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW08, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

mapW09 = raster("scenarioW09.ABF_E.rank.compressed.tif")
plot(trim(mapW09), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW09, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
mapW10 = raster("scenarioW10.ABF_E.rank.compressed.tif")
plot(trim(mapW10), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW10, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
mapW11 = raster("scenarioW11.ABF_CE.rank.compressed.tif")
plot(trim(mapW11), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW11, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
mapW12 = raster("scenarioW12.ABF_CE.rank.compressed.tif")
plot(trim(mapW12), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW12, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
mapW13 = raster("scenarioW13.ABF_E.rank.compressed.tif")
plot(trim(mapW13), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW13, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

mapW14 = raster("scenarioW14.ABF_E.rank.compressed.tif")
plot(trim(mapW14), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW14, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
mapW15 = raster("scenarioW15.ABF_CE.rank.compressed.tif")
plot(trim(mapW15), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW15, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
mapW16 = raster("scenarioW16.ABF_CE.rank.compressed.tif")
plot(trim(mapW16), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapW16, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))