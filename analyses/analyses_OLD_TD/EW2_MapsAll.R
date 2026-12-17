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

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Outputs_final/Outputs_All")

#prov/terr boundaries for figures
provstate <- st_read("W:/R-Drive-RR-ReSearch/Boreal/DataStuff/SpatialData/basemaps/province_state_line.shp")
tm_shape(provstate) + tm_lines()#view

##set colour pallette and breaks for figures
bluegreen.colors2 <- colorRampPalette(c("lightyellow","lightyellow1","#FFFACD", "khaki1",  "greenyellow", "green2",  "mediumturquoise", "#007FFF", "blue", "navy"), space="Lab")
cuts <- c(0.0, 0.10, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90, 1.0)#set breaks


##All CAZ scenarios
dir22 <- "outputs_scenario22/"
file22 <- list.files(dir22,pattern="rank.compressed.tif$")
map22 <- raster(paste(dir22,file22,sep=""))

dir24 <- "outputs_scenario24/"
file24 <- list.files(dir24,pattern="rank.compressed.tif$")
map24 <- raster(paste(dir24,file24,sep=""))

dir30 <- "outputs_scenario30/"
file30 <- list.files(dir30,pattern="rank.compressed.tif$")
map30 <- raster(paste(dir30,file30,sep=""))

dir32 <- "outputs_scenario32/"
file32 <- list.files(dir32,pattern="rank.compressed.tif$")
map32 <- raster(paste(dir32,file32,sep=""))

dir58 <- "outputs_scenario58b/"
file58 <- list.files(dir58, pattern="rank.compressed.tif$")
map58 <- raster(paste(dir58,file58,sep=""))
map58 = raster("outputs_scenario58b/scenario58b.CAZ_E.rank.compressed.tif")

dir59 <- "outputs_scenario59b/"
file59 <- list.files(dir59, pattern="rank.compressed.tif$")
map59 <- raster(paste(dir59,file59,sep=""))
map59 = raster("outputs_scenario59b/scenario59b.CAZ_E.rank.compressed.tif")

dir70 <- "outputs_scenario70/"
file70 <- list.files(dir70, pattern="rank.compressed.tif$")
map70 <- raster(paste(dir70,file70,sep=""))
map70 = raster("outputs_scenario70/scenario70.CAZ_CE.rank.compressed.tif")

dir71 <- "outputs_scenario71/"
file71 <- list.files(dir71, pattern="rank.compressed.tif$")
map71 <- raster(paste(dir71,file71,sep=""))
map71 = raster("outputs_scenario71/scenario71.CAZ_CE.rank.compressed.tif")

dirA01 <- "outputs_scenarioA01/"
fileA01 <- list.files(dirA01, pattern="rank.compressed.tif$")
mapA01 <- raster(paste(dirA01,fileA01,sep=""))
mapA01 = raster("outputs_scenarioA01/scenario71.CAZ_CE.rank.compressed.tif")



#plot figures
plot(trim(map22), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map22, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

plot(trim(mapA01), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapA01, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))


plot(trim(map24), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map24, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

plot(trim(map30), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map30, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

plot(trim(map32), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map32, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

plot(trim(map58), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map58, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

plot(trim(map59), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map59, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#A07
plot(trim(map70), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map70, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#A08
plot(trim(map71), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map71, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))



setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZ")
file_list <- list.files(pattern = "rank.compressed.tif$")#list the Zonation output rasters
rastList <- lapply(file_list, raster)

#stack the rasters for the panel plot
iStack <- (trim(rastList[[1]])) #could also trim here with padding if needed e.g., (trim(rastList[[1]], padding=20))

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Figures/Panels")
for (i in 2:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # trim the ith raster 
  iTrim <- trim(iRast)
  # stack the ith raster 
  iStack <- stack(iStack, iTrim)
  print(i)
}

names(iStack) <- c("Scenario 22", "Scenario 24", "Scenario 30", "Scenario 32","Scenario 58","Scenario 59","Scenario 70","Scenario 71")#rename the files for the panel plot 'names'

#colour ramp for raster
#bluegreen.colorsTDD <- colorRampPalette(c("#FFFACD", "#FFF68F", "#ADFF2F", "greenyellow", "#00CD00", "green3", "mediumturquoise", "#007FFF", "blue", "purple", "red"), space="Lab")
bluegreen.colors2 <- colorRampPalette(c("lightyellow","lightyellow1","#FFFACD", "khaki1",  "greenyellow", "green2",  "mediumturquoise", "#007FFF", "blue", "navy"), space="Lab")

#setting my trellis themes
#these will remain this way until you change them back
mytheme = trellis.par.get()
mytheme$panel.border = element_rect(colour = "black", fill = NA)
mytheme$panel.border$col = "black"
mytheme$strip.background$alpha = 0
mytheme <- trellis.par.set(mytheme)

rasterVis::levelplot(iStack,
                     margin=FALSE, # removes the histograms at the margins                    
                     colorkey=list(
                       space='right', # location for legend bar              
                       #height=0.5, width=0.5,
                       labels=list(at=seq(0,1,0.2), font=20, cex=2), # tick labels on legend
                       axis.line=list(col='black') # border of legend bar and ticks
                     ),    
                     par.settings=list(
                       axis.line=list(col='black') # bounding box line color
                     ),
                     scales=list(draw=F, cex=2), # removes coordinates on XY axes        
                     col.regions=bluegreen.colors2(16), breaks=cuts) + # color scheme
  latticeExtra::layer(sp.lines(provstate, col="azure3",lwd = 1.5))+ # extra shapefile data I want overlayed
  latticeExtra::layer(sp.polygons(caribou_lcc, col="black",lwd = 1.5)) # extra shapefile data I want overlayed



##All ABF Scenarios
dir26 <- "outputs_scenario26/"
file26 <- list.files(dir26,pattern="rank.compressed.tif$")
map26 <- raster(paste(dir26,file26,sep=""))

dir28 <- "outputs_scenario28/"
file28 <- list.files(dir28,pattern="rank.compressed.tif$")
map28 <- raster(paste(dir28,file28,sep=""))

dir34 <- "outputs_scenario34/"
file34 <- list.files(dir34,pattern="rank.compressed.tif$")
map34 <- raster(paste(dir34,file34,sep=""))

dir36 <- "outputs_scenario36/"
file36 <- list.files(dir36,pattern="rank.compressed.tif$")
map36 <- raster(paste(dir36,file36,sep=""))

map60 = raster("outputs_scenario60b/scenario60b.ABF_E.rank.compressed.tif")
map61 = raster("outputs_scenario61b/scenario61b.ABF_E.rank.compressed.tif")
map72 = raster("outputs_scenario72/scenario72.ABF_CE.rank.compressed.tif")
map73 = raster("outputs_scenario73/scenario73.ABF_CE.rank.compressed.tif")

#plot figures
#A09
plot(trim(map26), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map26, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#A10
plot(trim(map28), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map28, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#A11
plot(trim(map34), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map34, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#A12
plot(trim(map36), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map36, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#A13
plot(trim(map60), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map60, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#A14
plot(trim(map61), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map61, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#A15
plot(trim(map72), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map72, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
#A16
plot(trim(map73), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map73, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Submit/OutputRasters_All")
mapA05 = raster("scenarioA05.CAZ_E.rank.compressed.tif")
mapA06 = raster("scenarioA06.CAZ_E.rank.compressed.tif")
mapA07 = raster("scenarioA07.CAZ_CE.rank.compressed.tif")
mapA08 = raster("scenarioA08.CAZ_CE.rank.compressed.tif")
mapA13 = raster("scenarioA13.ABF_E.rank.compressed.tif")
mapA14 = raster("scenarioA14.ABF_E.rank.compressed.tif")
mapA15 = raster("scenarioA15.ABF_CE.rank.compressed.tif")
mapA16 = raster("scenarioA16.ABF_CE.rank.compressed.tif")
plot(trim(mapA05), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapA05, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapA06), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapA06, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapA07), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapA07, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapA08), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapA08, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapA13), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapA13, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapA14), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapA14, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapA15), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapA15, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapA16), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapA16, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))

mapF05 = raster("scenarioF05.CAZ_E.rank.compressed.tif")
mapF06 = raster("scenarioF06.CAZ_E.rank.compressed.tif")
mapF07 = raster("scenarioF07.CAZ_CE.rank.compressed.tif")
mapF08 = raster("scenarioF08.CAZ_CE.rank.compressed.tif")
mapF13 = raster("scenarioF13.ABF_E.rank.compressed.tif")
mapF14 = raster("scenarioF14.ABF_E.rank.compressed.tif")
mapF15 = raster("scenarioF15.ABF_CE.rank.compressed.tif")
mapF16 = raster("scenarioF16.ABF_CE.rank.compressed.tif")
plot(trim(mapF05), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapF05, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapF06), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapF06, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapF07), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapF07, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapF08), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapF08, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapF13), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapF13, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapF14), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapF14, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapF15), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapF15, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
plot(trim(mapF16), col=bluegreen.colors2(10), breaks=cuts, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(mapF16, legend.only=TRUE, col=bluegreen.colors2(10), breaks=cuts, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.20, 0.40,0.60, 0.80), 
                    labels=c(0.20, 0.40,0.60, 0.80)))
mapB05 = raster("scenarioB05.CAZ_E.rank.compressed.tif")
mapB06 = raster("scenarioB06.CAZ_E.rank.compressed.tif")
mapB07 = raster("scenarioB07.CAZ_CE.rank.compressed.tif")
mapB08 = raster("scenarioB08.CAZ_CE.rank.compressed.tif")
mapB13 = raster("scenarioB13.ABF_E.rank.compressed.tif")
mapB14 = raster("scenarioB14.ABF_E.rank.compressed.tif")
mapB15 = raster("scenarioB15.ABF_CE.rank.compressed.tif")
mapB16 = raster("scenarioB16.ABF_CE.rank.compressed.tif")

mapW05 = raster("scenarioW05.CAZ_E.rank.compressed.tif")
mapW06 = raster("scenarioW06.CAZ_E.rank.compressed.tif")
mapW07 = raster("scenarioW07.CAZ_CE.rank.compressed.tif")
mapW08 = raster("scenarioW08.CAZ_CE.rank.compressed.tif")
mapW13 = raster("scenarioW13.ABF_E.rank.compressed.tif")
mapW14 = raster("scenarioW14.ABF_E.rank.compressed.tif")
mapW15 = raster("scenarioW15.ABF_CE.rank.compressed.tif")
mapW16 = raster("scenarioW16.ABF_CE.rank.compressed.tif")