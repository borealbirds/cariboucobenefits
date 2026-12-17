#preparing rasters for EW2 project
tmap_mode("view")  #plot on map using tmap viewer

#Load Data --------------------------------------------------------------------
#BAM Boreal
#BorealBAM <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/BorealBAM.tif")

#Brandt Boreal
BrandtCAN <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/BrandtBoreal/BrandtCAN_TD.tif")
tm_shape(BrandtCAN) + tm_raster(palette="Greens")

#National model raster to be used for projections
origALFL <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/original/pred-ALFL-CAN-Mean.tif")

#project the Boreal study area into lcc
Boreal_lcc <- projectRaster(BrandtCAN, res=1000, crs=crs(origALFL))
#snap the boreal study area so that it is aligned with the other rasters

#snap the brandt study area so that it is aligned with the other rasters
Boreal_lcc_snap <- resample(Boreal_lcc, origALFL, method="ngb")
Boreal <- Boreal_lcc_snap
writeRaster(Boreal, filename = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/BrandtBoreal/Boreallcc.tif")
Boreal <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/BrandtBoreal/Boreallcc.tif")
plot(Boreal)
######################################
#plot the disturbance layer for EW2
heat <- rev(brewer.pal(10, "RdBu"))
heatrampDist<- colorRampPalette(c("#74ADD1", "skyblue2", "#ABD9E9","#E0F3F8", "#FFFFBF", "#FEE090","#FDAE61","#F46D43","#D73027", "#A50026") )
cuts100 <- c(0, 10, 20, 30, 40, 50, 60,70, 80, 90, 100)#set breaks

Disturb <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Disturbance/disturbEW2_boreal.tif")


heatrampDist(10)
plot(trim(Disturb), col=heatrampDist(10), breaks = cuts100, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
#plot(caribou_lcc, lwd=2, add=TRUE)
plot(Disturb, legend.only=TRUE, col=heatrampDist(10), breaks = cuts100, legend.width=2, legend.shrink=1, 
     axis.args=list(at=c(20, 40,60, 80), 
                    labels=c(20, 40,60, 80)))

#############################################
#create a boreal layer for protected areas
require(rgdal)
library(tmap)
tmap_mode("view")  #plot on map using tmap viewer
PAs <-readOGR(dsn = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/PAs/CPCAD-BDCAPC_Dec2019.gdb/CPCAD-BDCAPC_Dec2019.gdb", layer = "CPCAD_Dec2019")

Boreal <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/BrandtBoreal/Boreallcc.tif")

PAs_proj <- spTransform(x = PAs, CRSobj = '+proj=lcc +lat_0=0 +lon_0=-95 +lat_1=49 +lat_2=77 +x_0=0 +y_0=0 +ellps=GRS80 +units=m +no_defs')
BorealPAs <- mask(Boreal, PAs_proj)
writeRaster(BorealPAs, filename = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/PAs/BorealPAs.tif")
BorealPAs <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/PAs/BorealPAs.tif")
length(BorealPAs[BorealPAs>=1])#624957
length(Boreal[Boreal==1])#5309111 
#624957/5309111= 0.1177141


######################################
#create a boreal layer that has prov/terr boundary values
# transform to align w/ brandtCan
canadaProj <- spTransform(canadaSHP, CRSobj = crs(Boreal))
# get the unique prov IDs
IDs <- unique(canadaProj$PRUID)
# subset out the first province shape
BC <- subset(canadaProj, PRUID=="59")
# now cut the brandtCan down by the prov shape
rastMerge <- mask(Boreal, BC)
# assign cell values equal to the OG PRUID
rastMerge[rastMerge>=0] <- as.numeric(IDs[1])

# now the 1st exists we can merge each successive raster as it's created
for (i in 2:length(IDs)) {
  iID <- IDs[i]
  iProv <- subset(canadaProj, PRUID==iID)
  iMask <- mask(Boreal, iProv)
  iMask[iMask>=0] <- as.numeric(iID)
  
  rastMerge <- merge(rastMerge, iMask)
  }

writeRaster(rastMerge, filename="C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/BrandtBoreal/brandtBoreal_by_prov.tif")
Boreal_prov <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/BrandtBoreal/brandtBoreal_by_prov.tif")

##############################################
#Create a boreal layer with caribou ranges 
#Boreal <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Canada political boundaries/BrandtBoreal/Boreallcc.tif")
Caribou_rast2 <-  raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Caribou/CaribouRanges1km.tif")

Caribou_rast2[is.na(Caribou_rast2)] <- 0
umbrella <- Boreal + Caribou_rast2
writeRaster(umbrella, filename = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/umbrellaBrandt.tif")
umbrella <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/umbrellaBrandt.tif")

#view
  tm_shape(umbrella) + tm_raster(style="cont",  n=20,palette=viridis(20), alpha = 0.7) +
  tm_shape(Boreal) + tm_raster(style="cont",  n=20,palette=viridis(20), alpha = 0.7) +
  tm_shape(origALFL) + tm_raster(style="cont",  n=20,palette=viridis(20), alpha = 0.7) +
    tm_shape(Boreal_prov) + tm_raster(style="cont",  n=20,palette=viridis(20), alpha = 0.7)

  
###study area figure
  provstate <- st_read("W:/R-Drive-RR-ReSearch/Boreal/DataStuff/SpatialData/basemaps/province_state_line.shp")
  tm_shape(provstate) + tm_lines()
  
  colors <- c("darkgreen","darkgrey")
  plot(umbrella , col=colors,zlim=c(1,2), axes=FALSE, legend=FALSE, legend.mar=0, box=FALSE,cex.main=2.0)
  plot(provstate, col="black", lwd=1, add=TRUE)
  
#######################################

#mask all of the bird layers by the boreal boundary
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/original")
file_list <- list.files(pattern = "Mean.tif$")
rastList <- lapply(file_list, FUN=raster)

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/EW2BrandtBoreal")
for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, Boreal)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-Brandtboreal.tif"))
  # so we can keep track
  print(i)
}

#check on them
ALFL_boreal <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/EW2BrandtBoreal/pred-ALFL-CAN-Brandtboreal.tif")
tm_shape(ALFL_boreal) + tm_raster(style="cont", n=20, palette=inferno(20), alpha = 0.7)#view one

########################################

#Creating masked rasters of bird layers only in caribou ranges
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/original")
file_list <- list.files(pattern = "-Mean.tif$")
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
#check on them
ALFL_caribou <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/EW2caribou/pred-ALFL-CAN-Caribou.tif")
tm_shape(ALFL_boreal) + tm_raster(style="cont", n=20, palette=inferno(20), alpha = 0.7)+
tm_shape(ALFL_caribou) + tm_raster(style="cont", n=20, palette=viridis(20), alpha = 0.7)#view one

######################################
#create a disturbance layer masked for the boreal study area

#this is because you are going to multiply the disturbance raster by the bird rasters
disturbAccess <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/disturbance_1km_aligned_birds.tif") #includes the access data
tm_shape(disturbAccess) + tm_raster(style="cont", n=20, palette=viridis(20), alpha = 0.7) +
  tm_shape(disturb2) + tm_raster(style="cont", n=20, palette=viridis(20), alpha = 0.7)+
  tm_shape(Boreal) + tm_raster(style="cat", palette=c("red", "green"), alpha = 0.7) 


disturbAccess[is.na(disturbAccess)] <- 0 #make NA values equal zero disturbance
disturb_mask <- mask(disturbAccess, Boreal)#create a masked disturb layer for only the boreal study area
disturbEW2 <- disturb_mask
disturbEW2 <- disturbEW2*100 #make proportions between 1 and 100

disturbEW2_cost<- disturbEW2 
disturbEW2_cost[disturbEW2_cost==0] <- 0.000001 #make the zero values a positive but small number as in the Zonation manual page 121.
#write discturbance cost raster to file
writeRaster(disturbEW2_cost, filename = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Disturbance/disturbEW2_boreal.tif")
disturbEW2 <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Disturbance/disturbEW2_boreal.tif")
tm_shape(disturbEW2) + tm_raster(style="cont", n=20, palette=viridis(20), alpha = 0.7)

##disturbance without access data just pasher and guindon
#disturbance layer with only Pasher and the Guindon harvest
disturb2 <- raster('C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Disturbance/pasherGuidon_MAX.tif')
disturb2[is.na(disturb2 )] <- 0 #make NA values equal zero disturbance
disturb2_mask <- mask(disturb2 , Boreal)#create a masked disturb layer for only the boreal study area
disturb2_mask <- disturb2_mask*100 #make proportions between 1 and 100

disturb2_cost<- disturb2_mask 
disturb2_cost[disturb2_cost==0] <- 0.000001 #make the zero values a positive but small number as in the Zonation manual page 121.
# discturbance cost raster to file
writeRaster(disturb2_cost, filename = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Disturbance/disturbEW2_boreal_PASHguinONLY.tif")
tm_shape(disturb2_cost) + tm_raster(style="cont", n=20, palette=viridis(20), alpha = 0.7)#view


#######################################
#SUmming the population sizes of the boreal-wide bird layers
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/EW2BrandtBoreal")
file_list <- list.files(pattern = "-Brandtboreal.tif$")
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
write.csv(mydf, file = "Popsize_Brandtboreal.csv")

###Getting the population sizes of the caribou-wide bird layers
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

###Getting the population sizes of the Canada-wide bird layers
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
PopSizes$Prop_cBor <-as.numeric(PopSizes$Prop_cBor)
PopSizes$Prop_bCan <-as.numeric(PopSizes$Prop_bCan)
PopSizes$Prop_cCan <-as.numeric(PopSizes$Prop_cCan)
Spp2 <- read.csv("tbl_PrioritySpp2.csv")
Spp3<- inner_join(PopSizes,Spp2, by = c("id"))
Spp3$Prop_cBor <-as.numeric(Spp3$Prop_cBor)
Spp3$Prop_bCan <-as.numeric(Spp3$Prop_bCan)
Spp3$Prop_cCan <-as.numeric(Spp3$Prop_cCan)
ggplot(Spp3, aes(x=Prop_bCan, y=Prop_cBor, group=PHJVweight)) + 
  geom_point(aes(color=as.factor(PHJVweight)))+
  geom_text(aes(label=id), size=3.5, hjust=0, vjust=0)+
  geom_hline(yintercept = 0.38, lty="dotted") + theme_bw()

#Rosenberg categories
Rosen <- read.csv("Rosenberg Data/aaw1313_Data_S1.csv")
guilds<- inner_join(Spp3,Rosen, by = c("CommonName"))
write.csv(guilds, "Rosenberg Data/guilds.csv")
#boxplots # all groups in one figure
guilds <- read.csv("Rosenberg Data/guilds.csv")
guilds2 <- read.csv("Rosenberg Data/Guilds_props.csv")
p1 <- ggplot(guilds2, aes(x=factor(Guilds),y=Prop_cBor,fill=factor(Guilds)))+
  geom_hline(yintercept = 0.44, lty="dotted")+
  geom_boxplot() +  xlab("Groups") + ylab("Proportion of boreal population within the caribou ranges")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) #+ theme_bw()
p1


#boxplots - groups in panel figure
library(patchwork)
library(dplyr)
library(hrbrthemes)

####calculate the area of the rasters
ALFLcan <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/original/pred-ALFL-CAN-Mean.tif")
ALFLbor <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/EW2boreal/pred-ALFL-CAN-boreal.tif")
length(ALFLcan[ALFLcan>=0])
length(Caribou_rast2[Caribou_rast2>=0])
length(Boreal[Boreal>=0])
#2335999/5309111 = 0.4399981
##############################################################
SppADMU<- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/ADMU/Spp_ADMUweights.csv")
Forest2spp<- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/ADMU/Forest2spp.csv")
Wetspp<- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/ADMU/Wetspp.csv")
library(dplyr)
ForestADMU<- left_join(Forest2spp, SppADMU, by = "id")
WetADMU<- left_join(Wetspp, SppADMU, by = "id")

write.csv(ForestADMU, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/ADMU/Forest2spp_ADMU.csv")
write.csv(WetADMU, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/ADMU/Wetspp_ADMU.csv")
########################################################
types <- subset(guilds2, Groups == "Types")
forests <- subset(guilds2, Groups == "Forests")
status <- subset(guilds2, Groups == "Status")
mig <- subset(guilds2, Groups == "Migratory")
group_bird <- subset(guilds2, Groups == "Group")


TDD1<- theme(axis.title.x=element_blank(),
      axis.title.y=element_blank(),
      legend.position = "none", 
      axis.text.x = element_text(angle = 45, hjust = 1)) 

mpg %>% 
  
  # Add a column called 'type': do we want to highlight the group or not?
  mutate( type=ifelse(class=="subcompact","Highlighted","Normal")) %>%
  
  # Build the boxplot. In the 'fill' argument, give this column
  ggplot( aes(x=class, y=hwy, fill=type, alpha=type)) + 
  geom_boxplot() +
  scale_fill_manual(values=c("#69b3a2", "grey")) +
  scale_alpha_manual(values=c(1,0.1)) +
    theme_bw() +
  theme(legend.position = "none") +
  theme(text = element_text(size=20))+
  xlab("")

#highlight the forest guilds
guilds %>% 
  # Add a column called 'type': do we want to highlight the group or not?
  mutate(Forest=if_else(Breeding.Biome=="Boreal Forest"|Breeding.Biome=="Eastern Forest"|
                          Breeding.Biome=="Forest Generalist"|Breeding.Biome=="Western Forest", "Forest","non")) %>%
    # Build the boxplot. In the x argument, give this column, fill by 
  ggplot(aes(x=guilds, y=Prop_cBor, fill=Forest)) + 
  geom_boxplot() +
  scale_fill_manual(values=c("#69b3a2", "grey")) +
  theme_bw() +
  theme(axis.title.x=element_blank(),axis.title.y=element_blank(), 
        legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1))


p2 <- ggplot(types, aes(x=factor(Guilds),y=Prop_cBor,fill=Guilds, alpha=Guilds))+
  geom_hline(yintercept = 0.44, lty="dotted") + geom_boxplot() +
  scale_fill_manual(values=c("grey", "grey", "#69b3a2", "grey", "grey", "grey")) + 
  scale_alpha_manual(values=c(1,0.2,1, 0.2, 0.2, 0.2)) +
  theme_bw() +
  stat_summary(fun=mean, geom="point", shape=15, size=4, color="black", fill="black")+
  theme(axis.title.x=element_blank(),axis.title.y=element_blank(), text = element_text(size=20),
        legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1)) 
p2

p3 <- ggplot(forests, aes(x=factor(Guilds),y=Prop_cBor))+
  geom_hline(yintercept = 0.44, lty="dotted") + geom_boxplot(fill="#69b3a2") + theme_bw()+ 
  stat_summary(fun=mean, geom="point", shape=15, size=4, color="black", fill="black")+
  theme(axis.title.x=element_blank(),axis.title.y=element_blank(), text = element_text(size=20), 
        legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1)) 
p3

p4 <- ggplot(status, aes(x=factor(Guilds),y=Prop_cBor))+
  geom_hline(yintercept = 0.44, lty="dotted")+ geom_boxplot(fill="grey", alpha=0.5) + theme_bw()+ 
  stat_summary(fun=mean, geom="point", shape=15, size=4, color="black", fill="black")+
  theme(axis.title.x=element_blank(),axis.title.y=element_blank(), text = element_text(size=20), 
        legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1)) 
p4


p2 / (p3 | p4) ##patchwork panel plot without changing axis titles

###################################################################################################
#calculate the area of the rasters
ALFLcan <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/original/pred-ALFL-CAN-Mean.tif")
ALFLbor <- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/spatial-layers/EW2boreal/pred-ALFL-CAN-boreal.tif")
length(ALFLcan[ALFLcan>=0])
length(Caribou_rast2[Caribou_rast2>=0])
length(Boreal[Boreal>=0])
#2335999/5309111 = 0.4399981
############
#example code to create discrete value rasters from prioritization rasters
dir24 <- "outputs_scenario24/"
file24 <- list.files(dir24,pattern="rank.compressed.tif$")
map24 <- raster(paste(dir24,file24,sep=""))

###Getting the population sizes of the Canada-wide bird layers
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZ")
Caribou_rast2 <-  raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Caribou/CaribouRanges1km.tif")

file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)
mydfAllCAZ <- data.frame()

for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iSum <- cellStats(iRast, 'sum')*100
  iName <- paste0(substr(file_list[i],0,14), "-sum.tif") 
  mydfAllCAZ<- rbind(mydfAllCAZ, cbind(iSum, iName))
  # so we can keep track
  print(i)
}
write.csv(mydfAllCAZ, file = "Percents44_AllCAZ.csv")



#Scenario 24 for top 0.44 prioritized area 
map24_44 <- map24
map24_44[map24_44 < 0.56] <- 0
map24_44[map24_44 >= 0.44] <- 1
#writeRaster(map24_44, filename = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/Scenario24_44percent.tif")

#mask the zonation prioritization (top 44%) with the caribou ranges
mask44<- mask(map24_44, Caribou_rast2)
tm_shape(map24_44) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) + tm_shape(mask44) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) 
#area of prioritization (44%) in the boreal study area
area44<- length(map24_44[map24_44==1])
#area of prioritization (44%) in the boreal study area that overlaps with the caribou ranges
umrella44 <- length(mask44[mask44==1])
#610906/2330655 =  0.2621177


outDF <- data.frame()
thresholds <- c(0.95, 0.90, 0.83, 0.75, 0.56)
for (i in 1:length(thresholds)) {
  iThresh <- thresholds[i]
  print(i)
  
  tempDF <- data.frame()
  for (j in 1:length(rastList)) {
    
    jMap <- rastList[[j]]
    jMap_rcl <- jMap
    jMap_rcl[jMap_rcl >= iThresh] <- 1
    jMap_rcl[jMap_rcl < iThresh] <- 0
    
    caribouClip <- mask(jMap_rcl, Caribou_rast2)
    
    totalArea <- length(jMap_rcl[jMap_rcl==1])
    caribouArea <- length(caribouClip[caribouClip==1])
    propInCaribou <- caribouArea/totalArea
    
    rastListName <- substr(file_list[j],0,10)
    
    tempDF <- rbind(tempDF, cbind(iThresh, rastListName,propInCaribou ))

  }
  outDF <- rbind(outDF, cbind(tempDF))

}

write.csv(outDF, file = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_Allcaz_percents.csv")
    

  

#Scenario 24 for top 0.17 prioritized area 
map24_17 <- map24
map24_17[map24_17 < 0.83] <- 0
map24_17[map24_17 >= 0.17] <- 1
writeRaster(map24_17, filename = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/Scenario24_17percent.tif")

#Scenario 24 for top 0.10 prioritized area 
map24_10 <- map24
map24_10[map24_10 < 0.90] <- 0
map24_10[map24_10 >= 0.10] <- 1
writeRaster(map24_10, filename = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/Scenario24_10percent.tif")

#Scenario 24 for top 0.25 prioritized area 
map24_25 <- map24
map24_25[map24_25 < 0.75] <- 0
map24_25[map24_25 >= 0.25] <- 1
writeRaster(map24_25, filename = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/Scenario24_25percent.tif")

#Scenario 24 for top 0.25 prioritized area 
map24_5 <- map24
map24_5[map24_5 < 0.95] <- 0
map24_5[map24_5 >= 0.5] <- 1
writeRaster(map24_5, filename = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/Scenario24_5percent.tif")


#Scenario 28 for top 0.44 prioritized area 
map28_44 <- map28
map28_44[map28_44 < 0.56] <- 0
map28_44[map28_44 >= 0.44] <- 1

#Scenario 28 for top 0.25 prioritized area 
map28_25 <- map28
map28_25[map28_25 < 0.75] <- 0
map28_25[map28_25 >= 0.25] <- 1


#Scenario 28 for top 0.17 prioritized area 
map28_17 <- map28
map28_17[map28_17 < 0.83] <- 0
map28_17[map28_17 >= 0.17] <- 1

#Scenario 28 for top 0.17 prioritized area 
map28_10 <- map28
map28_10[map28_10 < 0.90] <- 0
map28_10[map28_10 >= 0.10] <- 1

#Scenario 28 for top 0.17 prioritized area 
map28_5 <- map28
map28_5[map28_5 < 0.95] <- 0
map28_5[map28_5 >= 0.5] <- 1

#Scenario 54 for top 0.44 prioritized area 
map54_44 <- map54
map54_44[map54_44 < 0.56] <- 0
map54_44[map54_44 >= 0.44] <- 1

#Scenario 54 for top 0.25 prioritized area 
map54_25 <- map54
map54_25[map54_25 < 0.75] <- 0
map54_25[map54_25 >= 0.25] <- 1


#Scenario 54 for top 0.17 prioritized area 
map54_17 <- map54
map54_17[map54_17 < 0.83] <- 0
map54_17[map54_17 >= 0.17] <- 1

#Scenario 54 for top 0.17 prioritized area 
map54_10 <- map54
map54_10[map54_10 < 0.90] <- 0
map54_10[map54_10 >= 0.10] <- 1

#Scenario 54 for top 0.17 prioritized area 
map54_5 <- map54
map54_5[map54_5 < 0.95] <- 0
map54_5[map54_5 >= 0.5] <- 1

#Scenario 54 for top 0.44 prioritized area 
map55_44 <- map55
map55_44[map55_44 < 0.56] <- 0
map55_44[map55_44 >= 0.44] <- 1

#Scenario 54 for top 0.25 prioritized area 
map55_25 <- map55
map55_25[map55_25 < 0.75] <- 0
map55_25[map55_25 >= 0.25] <- 1


#Scenario 54 for top 0.17 prioritized area 
map55_17 <- map55
map55_17[map55_17 < 0.83] <- 0
map55_17[map55_17 >= 0.17] <- 1

#Scenario 54 for top 0.17 prioritized area 
map55_10 <- map55
map55_10[map55_10 < 0.90] <- 0
map55_10[map55_10 >= 0.10] <- 1

#Scenario 55 for top 0.17 prioritized area 
map55_5 <- map55
map55_5[map55_5 < 0.95] <- 0
map55_5[map55_5 >= 0.5] <- 1


#view
tm_shape(map24_44) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) +
tm_shape(map28_44) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) +
tm_shape(Caribou_rast2) + tm_raster(style="cat",  n=2,palette=inferno(2), alpha = 0.7)+
  tm_shape(realized ) + tm_raster(style="cont",  n=20,palette=inferno(20), alpha = 0.7)+
  tm_shape(map24) + tm_raster(style="cont",  n=20,palette=inferno(20), alpha = 0.7)+
  tm_shape(map40) + tm_raster(style="cont",  n=20,palette=inferno(20), alpha = 0.7)


#mask the zonation prioritization (top 44%) with the caribou ranges
mask44<- mask(map24_44, Caribou_rast2)
tm_shape(mask44) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) 
#area of prioritization (44%) in the boreal study area
length(map24_44[map24_44==1])
#area of prioritization (44%) in the boreal study area that overlaps with the caribou ranges
length(mask44[mask44==1])
#610906/2330655 =  0.2621177

#mask the zonation prioritization (top 25%) with the caribou ranges
mask25<- mask(map24_25, Caribou_rast2)
tm_shape(mask25) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) 
#area of prioritization (44%) in the boreal study area
length(map24_25[map24_25==1])
#area of prioritization (44%) in the boreal study area that overlaps with the caribou ranges
length(mask25[mask25==1])
#239266/1324236 =  0.1806823

#mask the zonation prioritization (top 17%) with the caribou ranges
mask17<- mask(map24_17, Caribou_rast2)
tm_shape(mask17) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) 
#area of prioritization (44%) in the boreal study area
length(map24_17[map24_17==1])
#area of prioritization (44%) in the boreal study area that overlaps with the caribou ranges
length(mask17[mask17==1])
#145391/900480 =  0.1614594

#mask the zonation prioritization (top 10%) with the caribou ranges
mask10<- mask(map24_10, Caribou_rast2)
tm_shape(mask10) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) 
#area of prioritization (44%) in the boreal study area
length(map24_10[map24_10==1])
#area of prioritization (44%) in the boreal study area that overlaps with the caribou ranges
length(mask10[mask10==1])
#66175/529695 =  0.1249304

#mask the zonation prioritization (top 10%) with the caribou ranges
mask5<- mask(map24_5, Caribou_rast2)
tm_shape(mask5) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) 
#area of prioritization (44%) in the boreal study area
length(map24_5[map24_5==1])
#area of prioritization (44%) in the boreal study area that overlaps with the caribou ranges
length(mask5[mask5==1])
#23089/264847 =  0.1249304

#mask the zonation prioritization (top 44%) for scenario 28 with the caribou ranges
mask28_44<- mask(map28_44, Caribou_rast2)
tm_shape(mask28_44) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) 
#area of prioritization (44%) in the boreal study area
length(map28_44[map28_44==1])
#area of prioritization (44%) in the boreal study area that overlaps with the caribou ranges
length(mask28_44[mask28_44==1])
#942902/2330655 =  0.4045652

#mask the zonation prioritization (top 17%) for scenario 28 with the caribou ranges
mask28_25<- mask(map28_25, Caribou_rast2)
tm_shape(mask28_25) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) 
#area of prioritization (44%) in the boreal study area
length(map28_25[map28_25==1])
#area of prioritization (44%) in the boreal study area that overlaps with the caribou ranges
length(mask28_25[mask28_25==1])
#290157/1324236 =  0.2191128

#mask the zonation prioritization (top 17%) for scenario 28 with the caribou ranges
mask28_17<- mask(map28_17, Caribou_rast2)
tm_shape(mask28_17) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) 
#area of prioritization (44%) in the boreal study area
length(map28_17[map28_17==1])
#area of prioritization (44%) in the boreal study area that overlaps with the caribou ranges
length(mask28_17[mask28_17==1])
#107742/900480 =  0.1196495

#mask the zonation prioritization (top 17%) for scenario 28 with the caribou ranges
mask28_10<- mask(map28_10, Caribou_rast2)
tm_shape(mask28_10) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) 
#area of prioritization (44%) in the boreal study area
length(map28_10[map28_10==1])
#area of prioritization (44%) in the boreal study area that overlaps with the caribou ranges
length(mask28_10[mask28_10==1])
#40203/529695 = 0.07589839

#mask the zonation prioritization (top 17%) for scenario 28 with the caribou ranges
mask28_5<- mask(map28_5, Caribou_rast2)
tm_shape(mask28_5) + tm_raster(style="cat",  n=2,palette=viridis(2), alpha = 0.7) 
#area of prioritization (44%) in the boreal study area
length(map28_5[map28_5==1])
#area of prioritization (44%) in the boreal study area that overlaps with the caribou ranges
length(mask28_5[mask28_5==1])
#10308/264847 =  0.03892058