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

#load caribou ranges raster
Caribou_rast2<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Caribou/CaribouRanges1km.tif")
plot(Caribou_rast2)
#load protected area rasters
BorealPAs<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/PAs/BorealPAs.tif")
#prov/terr boundaries for figures
provstate <- st_read("W:/R-Drive-RR-ReSearch/Boreal/DataStuff/SpatialData/basemaps/province_state_line.shp")
tm_shape(provstate) + tm_lines()#view


##create a raster of the top 25% priority areas of the mean raster
#All birds
avg_allCAZ<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZ/avg_allCAZ.tif")
avg_allCAZ_25 <- avg_allCAZ #all birds CAZ
avg_allCAZ_25[avg_allCAZ_25 < 0.75] <- NA
avg_allCAZ_25[avg_allCAZ_25 >= 0.75] <- 1
writeRaster(avg_allCAZ_25, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZ/avg_allCAZ_25.tif")
avg_allCAZ_25 <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZ/avg_allCAZ_25.tif")

avg_allABF<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllABF/avg_allABF.tif")
avg_allABF_25 <- avg_allABF #all birds ABF
avg_allABF_25[avg_allABF_25 < 0.75] <- NA
avg_allABF_25[avg_allABF_25 >= 0.75] <- 1
writeRaster(avg_allABF_25, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllABF/avg_allABF_25.tif")
avg_allABF_25 <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllABF/avg_allABF_25.tif")

#Forest birds
avg_ForestCAZ<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_ForestCAZ/avg_ForestCAZ.tif")
avg_ForestCAZ_25 <- avg_ForestCAZ #Forest birds CAZ
avg_ForestCAZ_25[avg_ForestCAZ_25 < 0.75] <- NA
avg_ForestCAZ_25[avg_ForestCAZ_25 >= 0.75] <- 1
writeRaster(avg_ForestCAZ_25, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_ForestCAZ/avg_ForestCAZ_25.tif")
avg_ForestCAZ_25 <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_ForestCAZ/avg_ForestCAZ_25.tif")

avg_ForestABF<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_ForestABF/avg_ForestABF.tif")
avg_ForestABF_25 <- avg_ForestABF #Forest birds ABF
avg_ForestABF_25[avg_ForestABF_25 < 0.75] <- NA
avg_ForestABF_25[avg_ForestABF_25 >= 0.75] <- 1
writeRaster(avg_ForestABF_25, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_ForestABF/avg_ForestABF_25.tif")
avg_ForestABF_25 <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_ForestABF/avg_ForestABF_25.tif")

#Boreal Forest birds
avg_BorForCAZ<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForCAZ/avg_BorForCAZ.tif")
avg_BorForCAZ_25 <- avg_BorForCAZ #Boreal Forest birds CAZ
avg_BorForCAZ_25[avg_BorForCAZ_25 < 0.75] <- NA
avg_BorForCAZ_25[avg_BorForCAZ_25 >= 0.75] <- 1
writeRaster(avg_BorForCAZ_25, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForCAZ/avg_BorForCAZ_25.tif")
avg_BorForCAZ_25 <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForCAZ/avg_BorForCAZ_25.tif")

avg_BorForABF<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForABF/avg_BorForABF.tif")
avg_BorForABF_25 <- avg_BorForABF #Boreal Forest birds ABF
avg_BorForABF_25[avg_BorForABF_25 < 0.75] <- NA
avg_BorForABF_25[avg_BorForABF_25 >= 0.75] <- 1
writeRaster(avg_BorForABF_25, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForABF/avg_BorForABF_25.tif")
avg_BorForABF_25 <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForABF/avg_BorForABF_25.tif")


#Wetland birds
avg_WetCAZ<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetCAZ/avg_WetCAZ.tif")
avg_WetCAZ_25 <- avg_WetCAZ #Wetland birds CAZ
avg_WetCAZ_25[avg_WetCAZ_25 < 0.75] <- NA
avg_WetCAZ_25[avg_WetCAZ_25 >= 0.75] <- 1
writeRaster(avg_WetCAZ_25, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetCAZ/avg_WetCAZ_25.tif")
avg_WetCAZ_25 <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetCAZ/avg_WetCAZ_25.tif")

avg_WetABF<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetABF/avg_WetABF.tif")
avg_WetABF_25 <- avg_WetABF #Boreal Forest birds ABF
avg_WetABF_25[avg_WetABF_25 < 0.75] <- NA
avg_WetABF_25[avg_WetABF_25 >= 0.75] <- 1
writeRaster(avg_WetABF_25, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetABF/avg_WetABF_25.tif")
avg_WetABF_25 <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetABF/avg_WetABF_25.tif")

##create rasters with CAZ and ABF and overlap on same raster 
#All spp top 25 and overlap
avg_allCAZ<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZ/avg_allCAZ.tif")
avg_allABF<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllABF/avg_allABF.tif")
plot(avg_allCAZ)
avg_allCAZ_25b <- avg_allCAZ
avg_allCAZ_25b[avg_allCAZ_25b < 0.75] <- 0
avg_allCAZ_25b[avg_allCAZ_25b >= 0.75] <- 1
plot(avg_allCAZ_25b)
avg_allABF_25b <- avg_allABF
avg_allABF_25b[avg_allABF_25b < 0.75] <- 0
avg_allABF_25b[avg_allABF_25b >= 0.75] <- 2

overlapAll25<- avg_allCAZ_25b + avg_allABF_25b
plot(overlapAll25)

#plot top25% overlap map with 
plot(trim(overlapAll25), col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), axes=FALSE, legend=FALSE, box=FALSE)
plot(provstate, col="azure3", lwd=1.5, add=TRUE)
#plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(overlapAll25, legend.only=TRUE, col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), # Plot legend
     legend.shrink=1, legend.width=2)

overlapAllcaribou<- mask(overlapAll25, Caribou_rast2)
plot(trim(overlapAllcaribou), col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), axes=FALSE, legend=FALSE, box=FALSE)
plot(provstate, col="azure3", lwd=1.5, add=TRUE)

#Forest spp top 25 and overlap
avg_ForestCAZ<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_ForestCAZ/avg_ForestCAZ.tif")
avg_ForestABF<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_ForestABF/avg_ForestABF.tif")

avg_ForestCAZ_25b <- avg_ForestCAZ #Forest birds CAZ
avg_ForestCAZ_25b[avg_ForestCAZ_25b < 0.75] <- 0
avg_ForestCAZ_25b[avg_ForestCAZ_25b >= 0.75] <- 1

avg_ForestABF_25b <- avg_ForestABF
avg_ForestABF_25b[avg_ForestABF_25b < 0.75] <- 0
avg_ForestABF_25b[avg_ForestABF_25b >= 0.75] <- 2

overlapForest25<- avg_ForestCAZ_25b + avg_ForestABF_25b
plot(overlapForest25)

#plot top25% overlap map with 
plot(trim(overlapForest25), col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), axes=FALSE, legend=FALSE, box=FALSE)
plot(provstate, col="azure3", lwd=1.5, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(overlapForest25, legend.only=TRUE, col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), # Plot legend
     legend.shrink=1, legend.width=2)

overlapFORcaribou<- mask(overlapForest25, Caribou_rast2)
plot(trim(overlapFORcaribou), col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), axes=FALSE, legend=FALSE, box=FALSE)
plot(provstate, col="azure3", lwd=1.5, add=TRUE)


#boreal Forest spp top 25 and overlap
avg_BorForCAZ<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForCAZ/avg_BorForCAZ.tif")
avg_BorForABF<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForABF/avg_BorForABF.tif")

avg_BorForCAZ_25b <- avg_BorForCAZ #Forest birds CAZ
avg_BorForCAZ_25b[avg_BorForCAZ_25b < 0.75] <- 0
avg_BorForCAZ_25b[avg_BorForCAZ_25b >= 0.75] <- 1
length(avg_BorForCAZ_25b[avg_BorForCAZ_25b==1])#876013
avg_BorForCAZ_25bcaribou<- mask(avg_BorForCAZ_25b, Caribou_rast2)

length(avg_BorForCAZ_25bcaribou[avg_BorForCAZ_25bcaribou==1])#876013
avg_BorForABF_25b <- avg_BorForABF
avg_BorForABF_25b[avg_BorForABF_25b < 0.75] <- 0
avg_BorForABF_25b[avg_BorForABF_25b >= 0.75] <- 2

overlapBorFor25<- avg_BorForCAZ_25b + avg_BorForABF_25b
plot(overlapBorFor25)

#plot top25% overlap map with 
plot(trim(overlapBorFor25), col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), axes=FALSE, legend=FALSE, box=FALSE)
plot(provstate, col="azure3", lwd=1.5, add=TRUE)#plot Canada map with prov-terr
#plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, lwd=1.7, add=TRUE)#plot caribou ranges
plot(BorealPAs, col=grey(1:50/50), alpha=0.35, add=TRUE)#plot the protected areas on top of map
plot(overlapBorFor25, legend.only=TRUE, col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), # Plot legend
     legend.shrink=1, legend.width=2)

plot(trim(overlapBorFor25), col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), axes=FALSE, legend=FALSE, box=FALSE)
plot(provstate, col="azure3", lwd=1.5, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(overlapBorFor25, legend.only=TRUE, col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), # Plot legend
     legend.shrink=1, legend.width=2)

overlapBORFORcaribou<- mask(overlapBorFor25, Caribou_rast2)
plot(trim(overlapBORFORcaribou), col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), axes=FALSE, legend=FALSE, box=FALSE)
plot(provstate, col="azure3", lwd=1.5, add=TRUE)



#Wetland spp top 25 and overlap
avg_WetCAZ<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetCAZ/avg_WetCAZ.tif")
avg_WetABF<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetABF/avg_WetABF.tif")

avg_WetCAZ_25b <- avg_WetCAZ #Forest birds CAZ
avg_WetCAZ_25b[avg_WetCAZ_25b < 0.75] <- 0
avg_WetCAZ_25b[avg_WetCAZ_25b >= 0.75] <- 1

avg_WetABF_25b <- avg_WetABF
avg_WetABF_25b[avg_WetABF_25b < 0.75] <- 0
avg_WetABF_25b[avg_WetABF_25b >= 0.75] <- 2

overlapWet25<- avg_WetABF_25b + avg_WetCAZ_25b
plot(overlapWet25)


#plot top25% overlap map with 
plot(trim(overlapWet25), col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), axes=FALSE, legend=FALSE, box=FALSE)
plot(provstate, col="azure3", lwd=1.5, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(caribou_lcc, border="black", lwd=2, add=TRUE)
plot(overlapWet25, legend.only=TRUE, col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), # Plot legend
     legend.shrink=1, legend.width=2)

overlapWETcaribou<- mask(overlapWet25, Caribou_rast2)
plot(trim(overlapWETcaribou), col=c("gray93", "#009E73", "#56B4E9", "#F0E442"), axes=FALSE, legend=FALSE, box=FALSE)
plot(provstate, col="azure3", lwd=1.5, add=TRUE)



dev.off()
#create raster of the sums of all of the bird density rasters
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/EW2BrandtBoreal")
file_list <- list.files(pattern = "Brandtboreal.tif$")
rasterStack <- stack(file_list)
rasterSum <- calc(rasterStack, sum) # takes ~1 hour?
writeRaster(rasterSum, "rasterSum_All.tif")
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/SumNationModels_rasters")
AllbirdsSum <-raster("EW2_sumALLbirds.tif")#all birds
cellStats(AllbirdsSum, "sum")#27444598
ForestbirdsSum <-raster("Forest_rasterSum.tif")#forest birds
cellStats(ForestbirdsSum, "sum")#24319316
BorForbirdsSum <-raster("BorFor_rasterSum.tif")#boreal forest birds
cellStats(BorForbirdsSum, "sum")#10545168
WetbirdsSum <-raster("Wet_rasterSum.tif")#wetland birds
cellStats(WetbirdsSum, "sum")#520775.9
plot(AllbirdsSum)


#mask the top 25 percent by caribou ranges
##All Species
avg_allCAZ_25_caribou<- mask(avg_allCAZ_25,Caribou_rast2)#top 25% for CAZ within the caribou ranges
avg_allABF_25_caribou<- mask(avg_allABF_25,Caribou_rast2)#top 25% for ABF within the caribou ranges
avg_allCAZ_25_outside<- mask(avg_allCAZ_25,Caribou_rast2, inverse = TRUE)#top 25% for CAZ outside the caribou ranges
avg_allABF_25_outside<- mask(avg_allABF_25,Caribou_rast2, inverse = TRUE)#top 25% for ABF outside the caribou ranges
Overlap25_All_caribou<- mask(avg_allCAZ_25_caribou, avg_allABF_25_caribou)#intersection of 25% for CAZ and ABF within caribou
Overlap25_All_outside <- mask(avg_allCAZ_25_outside, avg_allABF_25_outside)#intersection of 25% for CAZ and ABF outside caribou
#view
tm_shape(avg_allCAZ_25_caribou) + tm_raster(style="cat",  n=20,palette="green", alpha = 0.7) +#view
  tm_shape(avg_allABF_25_caribou) + tm_raster(style="cat",  n=20,palette="blue", alpha = 0.7)+#view
  tm_shape(avg_allCAZ_25_outside) + tm_raster(style="cat",  n=20,palette="red", alpha = 0.7)+#view
  tm_shape(avg_allABF_25_outside) + tm_raster(style="cat",  n=20,palette="purple", alpha = 0.7)+#view
  tm_shape(Overlap25_All_caribou) + tm_raster(style="cat",  n=20,palette="yellow", alpha = 0.7)+#view
  tm_shape(Overlap25_All_outside) + tm_raster(style="cat",  n=20,palette="orange", alpha = 0.7)

Sumbirds25_CAZ_car<- mask(AllbirdsSum,avg_allCAZ_25_caribou)
Sumbirds25_ABF_car<- mask(AllbirdsSum,avg_allABF_25_caribou)
Sumbirds25_overlap_car<- mask(AllbirdsSum,Overlap25_All_caribou)#
Sumbirds25_CAZ_out<- mask(AllbirdsSum,avg_allCAZ_25_outside)
Sumbirds25_ABF_out<- mask(AllbirdsSum,avg_allABF_25_outside)
Sumbirds25_overlap_out<- mask(AllbirdsSum,Overlap25_All_outside)
SumbirdsAll_PAs<- mask(AllbirdsSum,BorealPAs)##mask sum with PA's

plot(BorealPAs)
avg_allCAZ_25_PAs<- mask(avg_allCAZ_25,BorealPAs)
avg_allABF_25_PAs<- mask(avg_allABF_25,BorealPAs)
overlapAll25_PAs<- mask(overlapAll25,BorealPAs)
plot(overlapAll25_PAs)
plot(overlapAll25)
plot(avg_allCAZ_25)
plot(avg_allCAZ_25_PAs)
plot(avg_allABF_25_PAs)
plot(avg_allCAZ_25_caribou)
#proportion of area of AllCaz in PAs = 179586/896175=0.2003917
length(avg_allCAZ_25_PAs[avg_allCAZ_25_PAs==1])#179586
length(avg_allCAZ_25[avg_allCAZ_25==1])#896175
#proportion of area of AllABF in PAs = 166835/752471=0.2217162
length(avg_allABF_25_PAs[avg_allABF_25_PAs==1])#166835
length(avg_allABF_25[avg_allABF_25==1])#752471
#proportion of area of Alloverlap in PAs = 62324/472822=0.1318128
length(overlapAll25_PAs[overlapAll25_PAs==3])#62324
length(overlapAll25[overlapAll25==3])#472822
length(overlapAll25[overlapAll25==2])#279649
length(overlapAll25[overlapAll25==1])#423353
#proportion of area of PAs in boreal = 624957/5309111=0.1177141
length(BorealPAs[BorealPAs==1])#624957
length(Boreal[Boreal==1])#5309111
#proportion of area of AllCaz in caribou ranges = 141985/896175=0.1584345
length(avg_allCAZ_25_caribou[avg_allCAZ_25_caribou==1])#141985
length(avg_allCAZ_25[avg_allCAZ_25==1])#896175
#proportion of area of AllABF in caribou ranges = 357340/752471=0.4748887
length(avg_allABF_25_caribou[avg_allABF_25_caribou==1])#357340
length(avg_allABF_25[avg_allABF_25==1])#752471
#proportion of area of Alloverlap in caribou ranges = 113380/ =
length(Overlap25_All_caribou[Overlap25_All_caribou==1])#113380
length(avg_allABF_25[avg_allABF_25==1])#

plot(overlapWet25)
plot(overlapWETcaribou)
#proportion of area of WetCAZ in caribou ranges = 297346/739979=0.4018303
length(avg_WetCAZ_25_caribou[avg_WetCAZ_25_caribou==1])#297346
length(avg_WetCAZ_25[avg_WetCAZ_25==1])#739979
#proportion of area of WetABF in caribou ranges = 348837/990938=0.3520271
length(avg_WetABF_25_caribou[avg_WetABF_25_caribou==1])#348837
length(avg_WetABF_25[avg_WetABF_25==1])#990938
#proportion of area of overlap Wet in caribou ranges = 71017/445103=0.1595518
length(overlapWet25[overlapWet25==3])#CAZ #71017
length(overlapWETcaribou[overlapWETcaribou==3])#445103



#view
tm_shape(Sumbirds25_CAZ_car) + tm_raster(style="cat",  n=20,palette=viridis(20), alpha = 0.7) +#view
  tm_shape(Sumbirds25_ABF_car) + tm_raster(style="cat",  n=20,palette=viridis(20), alpha = 0.7)+#view
  tm_shape(Sumbirds25_overlap_caar) + tm_raster(style="cat",  n=20,palette=viridis(20), alpha = 0.7)+#view
  tm_shape(SumbirdsAll_PAs) + tm_raster(style="cat",  n=20,palette=viridis(20), alpha = 0.7)

#get population size within the 25% for each species group
cellStats(Sumbirds25_CAZ_car, "sum")#902570.4
#902570.4/27444598 = 0.032887
cellStats(Sumbirds25_ABF_car, "sum")#2351885
#2351885/27444598 = 0.08569574
cellStats(Sumbirds25_overlap_car, "sum")#766383.4
#766383.4/27444598 = 0.02792474
cellStats(SumbirdsAll_PAs, "sum")#3120195
#3120195/27444598 = 0.1136907
cellStats(Sumbirds25_CAZ_out, "sum")#3978830
#3978830/27444598 = 0.1449768
cellStats(Sumbirds25_ABF_out, "sum")#2226354
#2226354/27444598 = 0.08112176
cellStats(Sumbirds25_overlap_out, "sum")#2035969
#2035969/27444598 = 0.07418469

AllinOut<- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Top25_inOUTcaribou_All.csv")

ggplot(AllinOut, aes(fill=InOut, y=PercentPop, x=Metric)) +
  geom_bar(stat="identity", width=0.75, position="dodge" ,
           aes(fill=Metric, color=Metric, alpha=rev(InOut))) + 
          scale_fill_manual(values=c( "#56B4E9", "#009E73", "#F0E442"))+
          scale_color_manual(values=c( "#56B4E9", "#009E73", "#F0E442"))+
          theme_classic() + theme(text = element_text(size=30))
#mask the top 25 percent by caribou ranges
##Forest Species
avg_ForestCAZ_25_caribou<- mask(avg_ForestCAZ_25,Caribou_rast2)#top 25% for CAZ within the caribou ranges
avg_ForestABF_25_caribou<- mask(avg_ForestABF_25,Caribou_rast2)#top 25% for ABF within the caribou ranges
Overlap25_Forest_caribou<- mask(avg_ForestCAZ_25_caribou, avg_ForestABF_25_caribou)#intersection of 25% for CAZ and ABF within caribou
avg_ForestCAZ_25_outside<- mask(avg_ForestCAZ_25,Caribou_rast2, inverse=TRUE)#top 25% for CAZ within the caribou ranges
avg_ForestABF_25_outside<- mask(avg_ForestABF_25,Caribou_rast2, inverse=TRUE)#top 25% for ABF within the caribou ranges
Overlap25_Forest_outside<- mask(avg_ForestCAZ_25_outside, avg_ForestABF_25_outside)#intersection of 25% for CAZ and ABF within caribou



SumForest25_CAZ_car<- mask(ForestbirdsSum,avg_ForestCAZ_25_caribou)
SumForest25_ABF_car<- mask(ForestbirdsSum,avg_ForestABF_25_caribou)
SumForest25_overlap_car<- mask(ForestbirdsSum,Overlap25_Forest_caribou)##mask sum with PA's
#SumbirdsForest_PAs<- mask(ForestbirdsSum,BorealPAs)##mask sum with PA's
SumForest25_CAZ_out<- mask(ForestbirdsSum,avg_ForestCAZ_25_outside)
SumForest25_ABF_out<- mask(ForestbirdsSum,avg_ForestABF_25_outside)
SumForest25_overlap_out<- mask(ForestbirdsSum,Overlap25_Forest_outside)##mask sum with PA's



#view
tm_shape(Sumbirds25_CAZ_car) + tm_raster(style="cat",  n=20,palette=viridis(20), alpha = 0.7) +#view
  tm_shape(Sumbirds25_ABF_car) + tm_raster(style="cat",  n=20,palette=viridis(20), alpha = 0.7)+#view
  tm_shape(Sumbirds25_overlap_caar) + tm_raster(style="cat",  n=20,palette=viridis(20), alpha = 0.7)+#view
  tm_shape(SumbirdsAll_PAs) + tm_raster(style="cat",  n=20,palette=viridis(20), alpha = 0.7)

#get population size within the 25% for each species group
cellStats(SumForest25_CAZ_car, "sum")#949497.2
#949497.2/24319316 = 0.03904292
cellStats(SumForest25_ABF_car, "sum")#2681498
#2681498/24319316 = 0.1102621
cellStats(SumForest25_overlap_car, "sum")#603231.5
#603231.5/24319316 = 0.02480462

cellStats(SumForest25_CAZ_out, "sum")#3869369
#3869369/24319316 = 0.1591068
cellStats(SumForest25_ABF_out, "sum")#2109382
#2109382/24319316 = 0.0867369
cellStats(SumForest25_overlap_out, "sum")#1804123
#1804123/24319316 =0.07418478
cellStats(SumbirdsForest_PAs, "sum")#2758085
#2758085/24319316 = 0.1136907



FORinOut<- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Top25_inOUTcaribou_For.csv")

ggplot(FORinOut, aes(fill=InOut, y=PercentPop, x=Metric)) +
  geom_bar(stat="identity", width=0.75, position="dodge" ,
           aes(fill=Metric, color=Metric, alpha=rev(InOut))) + 
  scale_fill_manual(values=c( "#56B4E9", "#009E73", "#F0E442"))+
  scale_color_manual(values=c( "#56B4E9", "#009E73", "#F0E442"))+
  theme_classic() + theme(text = element_text(size=30))


#mask the top 25 percent by caribou ranges
##BorFor Species
avg_BorForCAZ_25_caribou<- mask(avg_BorForCAZ_25,Caribou_rast2)#top 25% for CAZ within the caribou ranges
avg_BorForABF_25_caribou<- mask(avg_BorForABF_25,Caribou_rast2)#top 25% for ABF within the caribou ranges
Overlap25_BorFor_caribou<- mask(avg_BorForCAZ_25_caribou, avg_BorForABF_25_caribou)#intersection of 25% for CAZ and ABF within caribou
avg_BorForCAZ_25_outside<- mask(avg_BorForCAZ_25,Caribou_rast2, inverse = TRUE)#top 25% for CAZ within the caribou ranges
avg_BorForABF_25_outside<- mask(avg_BorForABF_25,Caribou_rast2, inverse = TRUE)#top 25% for ABF within the caribou ranges
Overlap25_BorFor_outside<- mask(avg_BorForCAZ_25_outside, avg_BorForABF_25_outside)#intersection of 25% for CAZ and ABF within caribou


SumBorFor25_CAZ_car<- mask(BorForbirdsSum,avg_BorForCAZ_25_caribou)
SumBorFor25_ABF_car<- mask(BorForbirdsSum,avg_BorForABF_25_caribou)
SumBorFor25_overlap_car<- mask(BorForbirdsSum,Overlap25_BorFor_caribou)
SumBorFor25_CAZ_out<- mask(BorForbirdsSum,avg_BorForCAZ_25_outside)
SumBorFor25_ABF_out<- mask(BorForbirdsSum,avg_BorForABF_25_outside)
SumBorFor25_overlap_out<- mask(BorForbirdsSum,Overlap25_BorFor_outside)

SumbirdsBorFor_PAs<- mask(BorForbirdsSum,BorealPAs)##mask sum with PA's

#get population size within the 25% for each species group
cellStats(SumBorFor25_CAZ_car, "sum")#735032.7
#735032.7/10545168 = 0.06970327
cellStats(SumBorFor25_ABF_car, "sum")#1679554
#1679554/10545168 = 0.1592724
cellStats(SumBorFor25_overlap_car, "sum")#542379.5
#542379.5/10545168 = 0.05143394
cellStats(SumBorFor25_CAZ_out, "sum")#1244799
#1244799/10545168 = 0.1180445
cellStats(SumBorFor25_ABF_out, "sum")#1022578
#1022578/10545168 = 0.09697124
cellStats(SumBorFor25_overlap_out, "sum")#858303.6
#858303.6/10545168 = 0.08139307

cellStats(SumbirdsBorFor_PAs, "sum")#1149063
#1149063/10545168 = 0.1089658


BorForinOut<- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Top25_inOUTcaribou_BorFor.csv")

ggplot(BorForinOut, aes(fill=InOut, y=PercentPop, x=Metric)) +
  geom_bar(stat="identity", width=0.75, position="dodge" ,
           aes(fill=Metric, color=Metric, alpha=rev(InOut))) + 
  scale_fill_manual(values=c( "#56B4E9", "#009E73", "#F0E442"))+
  scale_color_manual(values=c( "#56B4E9", "#009E73", "#F0E442"))+
  theme_classic() + theme(text = element_text(size=30))

#mask the top 25 percent by caribou ranges
##All Species
avg_WetCAZ_25_caribou<- mask(avg_WetCAZ_25,Caribou_rast2)#top 25% for CAZ within the caribou ranges
avg_WetABF_25_caribou<- mask(avg_WetABF_25,Caribou_rast2)#top 25% for ABF within the caribou ranges
Overlap25_Wet_caribou<- mask(avg_WetCAZ_25_caribou, avg_WetABF_25_caribou)#intersection of 25% for CAZ and ABF within caribou
avg_WetCAZ_25_outside<- mask(avg_WetCAZ_25,Caribou_rast2, inverse=TRUE)#top 25% for CAZ within the caribou ranges
avg_WetABF_25_outside<- mask(avg_WetABF_25,Caribou_rast2, inverse=TRUE)#top 25% for ABF within the caribou ranges
Overlap25_Wet_outside<- mask(avg_WetCAZ_25_outside, avg_WetABF_25_outside)#intersection of 25% for CAZ and ABF within caribou


SumWet25_CAZ_car<- mask(WetbirdsSum,avg_WetCAZ_25_caribou)
SumWet25_ABF_car<- mask(WetbirdsSum,avg_WetABF_25_caribou)
SumWet25_overlap_car<- mask(WetbirdsSum,Overlap25_Wet_caribou)
SumWet25_CAZ_out<- mask(WetbirdsSum,avg_WetCAZ_25_outside)
SumWet25_ABF_out<- mask(WetbirdsSum,avg_WetABF_25_outside)
SumWet25_overlap_out<- mask(WetbirdsSum,Overlap25_Wet_outside)

SumWet_PAs<- mask(WetbirdsSum,BorealPAs)##mask sum with PA's

#get population size within the 25% for each species group
cellStats(SumWet25_CAZ_car, "sum")#28320.07
#28320.07/520775.9 = 0.05438053
cellStats(SumWet25_ABF_car, "sum")#49383.58
#49383.58/520775.9 = 0.09482693
cellStats(SumWet25_overlap_car, "sum")#9598.629
#9598.629/520775.9 = 0.0184314
cellStats(SumWet25_CAZ_out, "sum")#69972.99
#69972.99/520775.9 = 0.134363
cellStats(SumWet25_ABF_out, "sum")#98105.35
#98105.35/520775.9 = 0.188383
cellStats(SumWet25_overlap_out, "sum")#61592.85
#61592.85/520775.9 = 0.1182713

cellStats(SumWet_PAs, "sum")#61586.46
#61586.46/520775.9 = 0.118259

WetinOut<- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Top25_inOUTcaribou_Wet.csv")

ggplot(WetinOut, aes(fill=InOut, y=PercentPop, x=Metric)) +
  geom_bar(stat="identity", width=0.75, position="dodge" ,
           aes(fill=Metric, color=Metric, alpha=rev(InOut))) + 
  scale_fill_manual(values=c( "#56B4E9", "#009E73", "#F0E442"))+
  scale_color_manual(values=c( "#56B4E9", "#009E73", "#F0E442"))+
  theme_classic() + theme(text = element_text(size=30))



plot(overlapWETcaribou)
plot(overlapWet25)