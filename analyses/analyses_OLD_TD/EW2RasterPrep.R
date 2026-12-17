#preparing rasters for EW2 project
library(sf)
library(tmap)
library(viridis)
library(raster)


caribou_Ranges<- st_read("C:/Users/tdochert/TDD/Projects/MultiSpp.Caribou/Data/Caribou/boreal_caribou_ranges.gpkg")

#Canada border from GADM https://gadm.org/download_country_v3.html
CAN <- readRDS("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/gadm36_CAN_3_sp.rds")

#reclassifying Brandt boreal layers to all one value
brandt <- raster("W:/R-Drive-RR-ReSearch/Boreal/DataStuff/SpatialData/Boreal_Forest_delination/BRANDT/DianaRaster4k/raster4k/w001001.adf")
rcl <- c(0,5,1)
brandt2 <- reclassify(brandt, rcl=rcl)
tm_shape(brandt) + tm_raster(palette="Greens")

#disaggregate to 1km2 raster
brandt3 <- disaggregate(brandt2, fact=4)

tm_shape(ALFL) + tm_raster(style="cont", n=20, palette=inferno(20), alpha = 0.7) +
  tm_shape(brandtCAN) + tm_raster(palette="Greens", alpha = 0.7)



#reproject the Brandt boreal layer to the bird layers
brandt4 <- projectRaster(brandt3, res=1000, crs=crs(ALFL))
#snap the brandt study area so that it is aligned with the other rasters
brandt4_snap <- resample(brandt4, ALFL, method="ngb")
#mask the brandt boreal boundary to only include the bird footprint
brandtCAN <- mask(brandt4_snap, ALFL)
writeRaster(brandtCAN, filename="C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/brandtCanada.tif")
brandtCAN <-raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/brandtCanada.tif")
  
#mask all of the bird layers by the brandt Canada boundary
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/original")
file_list <- list.files(pattern = ".tif$")
rastList <- lapply(file_list, FUN=raster)

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/EW2boreal")
for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, brandtCAN)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-boreal.tif"))
  # so we can keep track
  print(i)
}


#Create a disturbance layer to be used as a cost layer for Brandt CAN study area
#layer with access data
disturb <- raster('C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/disturbance_1km_aligned_birds.tif')
#OR .... layer without access data (only the Pasher and Guindon data)
disturb2 <- raster('C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Disturbance/pasherGuidon_MAX.tif')

disturb[is.na(disturb)] <- 0

EW2disturb <- mask(disturb, brandtCAN)


#Create a disturbance layer to be used as a cost layer
EW2disturb2 <- EW2disturb
EW2disturb2_cost <- EW2disturb2*100


#make the zero values a positive but small number as in the Zonation manual page 121.
EW2disturb2_cost[EW2disturb2_cost==0] <- 0.00000001
#write disturbance cost raster to file
writeRaster(EW2disturb2_cost, filename = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/disturbEW2_cost_PashGuinOnly.tif")
 #view
tm_shape(EW2disturb_cost2) +  tm_raster(style="cont", n=20, palette=inferno(20), alpha = 0.7)
disturb1 <- raster('C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/disturb_cost_EW2.tif')
disturb2 <- raster('C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/disturbEW2_cost_PashGuinOnly.tif')
tm_shape(disturb1) +  tm_raster(style="cont", n=20, palette=inferno(20), alpha = 0.7)+
  tm_shape(disturb2) +  tm_raster(style="cont", n=20, palette=inferno(20), alpha = 0.7)

##Caribou ranges raster
Caribou_rast <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Caribou/CaribouRanges.tif")
#reproject the Brandt boreal layer to the bird layers
Caribou_rast1 <- projectRaster(Caribou_rast, res=1000, crs=crs(ALFLbor))
#snap the brandt study area so that it is aligned with the other rasters
Caribou_rast2 <- resample(Caribou_rast1, ALFLbor, method="ngb")
writeRaster(Caribou_rast2, filename = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Caribou/CaribouRanges1km.tif")

#brandtCAN all
brandtCAN2 <- brandtCAN



brandtCAN2 <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/brandtCanada.tif")
Caribou_rast2 <-  raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Caribou/CaribouRanges1km.tif")

Caribou_rast2[is.na(Caribou_rast2)] <- 0
umbrella <- brandtCAN2 + Caribou_rast2
writeRaster(umbrella, filename = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/umbrella.tif")
umbrella <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/umbrella.tif")

tm_shape(studyArea) + tm_raster(style="cont",  n=20,palette=viridis(20), alpha = 0.5) +
  tm_shape(umbrella) + tm_raster(style="cont",  n=20,palette=viridis(20), alpha = 0.7) +
  tm_shape(brandtCAN2) + tm_raster(style="cont",  n=20,palette=viridis(20), alpha = 0.7) +
  tm_shape(ALFL) + tm_raster(style="cont",  n=20,palette=viridis(20), alpha = 0.7) +
  tm_shape(provstate) + tm_lines()


###Creating masked rasters of birds onlin in caribou ranges
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers")
file_list <- list.files(pattern = "-boreal.tif$")
rastList <- lapply(file_list, FUN=raster)

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/EW2caribou")
for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, Caribou_rast2)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,14), "Caribou.tif"))
  # so we can keep track
  print(i)
}
###Summing the population estimates for bird in and out of caribou ranges
sum_raster_cells <-cellStats(BAWW , 'sum')

###Creating masked rasters of birds only in boreal
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/EW2boreal")
file_list <- list.files(pattern = "-boreal.tif$")
rastList <- lapply(file_list, FUN=raster)
mydf <- data.frame()

for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iSum <- cellStats(iRast, 'sum')*100
  iName <- paste0(substr(file_list[i],0,20), "-sum.tif") 
  mydf <- rbind(mydf, cbind(iSum, iName))
    # so we can keep track
  print(i)
}
write.csv(mydf, file = "Popsize_boreal.csv")

###Creating masked rasters of birds only in caribou
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/EW2caribou")
file_list <- list.files(pattern = "-Caribou.tif$")
rastList <- lapply(file_list, FUN=raster)
mydf2 <- data.frame()

for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iSum <- cellStats(iRast, 'sum')*100
  iName <- paste0(substr(file_list[i],0,21), "-sum.tif") 
  mydf2 <- rbind(mydf2, cbind(iSum, iName))
  # so we can keep track
  print(i)
}
write.csv(mydf2, file = "Popsize_caribou.csv")

###Creating masked rasters of birds only in caribou
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/original")
file_list <- list.files(pattern = "-Mean.tif$")
rastList <- lapply(file_list, FUN=raster)
mydf3 <- data.frame()

for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iSum <- cellStats(iRast, 'sum')*100
  iName <- paste0(substr(file_list[i],0,14), "-sum.tif") 
  mydf3<- rbind(mydf3, cbind(iSum, iName))
  # so we can keep track
  print(i)
}
write.csv(mydf3, file = "Popsize_canada.csv")

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation")
PopSizes <- read.csv("Popsize_EW2.csv")
Spp2 <- read.csv("tbl_PrioritySpp2.csv")
Spp3<- inner_join(PopSizes,Spp2, by = c("id"))
Spp3$Prop_cBor <-as.numeric(Spp3$Prop_cBor)
Spp3$Prop_bCan <-as.numeric(Spp3$Prop_bCan)
ggplot(Spp3, aes(x=Prop_bCan, y=Prop_cBor, group=PHJVweight)) + 
          geom_point(aes(color=as.factor(PHJVweight)))+
           geom_text(aes(label=id), size=3.5, hjust=0, vjust=0)+
  geom_hline(yintercept = 0.38, lty="dotted") + theme_bw()

#Rosenberg categories
Rosen <- read.csv("Rosenberg Data/aaw1313_Data_S1.csv")
Spp4<- inner_join(Spp3,Rosen, by = c("CommonName"))
write.csv(Spp4)
#boxplots


#calculate the area of the rasters
ALFLcan <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/original/pred-ALFL-CAN-Mean.tif")
ALFLbor <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/EW2boreal/pred-ALFL-CAN-boreal.tif")
length(ALFLcan[ALFLcan>=0])
length(ALFLbor[ALFLbor>=0])


##plot output rasters for scenarios