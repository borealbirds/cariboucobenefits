library(sf)
library(tmap)
library(viridis)
library(raster)
library(rgdal)
library(ggplot2)
library(dplyr)
tmap_mode("view")  #plot on map using tmap viewer

#Top percent of priority zones in umbrellas analysis

###Getting the proportion of the boreal priority areas that fall within the caribou layers for all birds - start with CAZ all
#setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZ")
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZb")
Caribou_rast2 <-  raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Caribou/CaribouRanges1km.tif")

file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)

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
df2 <- data.frame(x = 1:40)
df2$Species <- rep_len("All", length.out=40)
df2$Algorithm <- rep_len("CAZ", length.out=40)
dfAllCaz<- cbind(df2, outDF)

write.csv(dfAllCaz, file = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_Allcaz_percents.csv")
dfAllCaz <- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_Allcaz_percents.csv")

############
###Getting the proportion of the boreal priority areas that fall within the caribou layers for all birds - 
#ABF all birds
#setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllABF")
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllABFb")
file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)

outDFabf <- data.frame()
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
    
    rastListName <- substr(file_list[j],0,11)
    
    tempDF <- rbind(tempDF, cbind(iThresh, rastListName, propInCaribou ))
    
  }
  outDFabf <- rbind(outDFabf, cbind(tempDF))
  
}

df3 <- data.frame(x = 1:40)
df3$Species <- rep_len("All", length.out=40)
df3$Algorithm <- rep_len("ABF", length.out=40)
dfAllABF<- cbind(df3, outDFabf)
write.csv(dfAllABF, file = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_Allabf_percents.csv")
dfAllABF<- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_Allabf_percents.csv")



############
###Getting the proportion of the boreal priority areas that fall within the caribou layers  
#CAZ Forest birds
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_ForestCAZ")

file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)

outDFforcaz <- data.frame()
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
  outDFforcaz <- rbind(outDFforcaz, cbind(tempDF))
  
}
df5 <- data.frame(x = 1:40)
df5$Species <- rep_len("Forest", length.out=40)
df5$Algorithm <- rep_len("CAZ", length.out=40)
dfForCaz<- cbind(df5, outDFforcaz)

write.csv(dfForCaz, file = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_ForCaz_percents.csv")


############
###Getting the proportion of the boreal priority areas that fall within the caribou layers  
#forest birds ABF
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_ForestABF")
file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)

outDFforabf <- data.frame()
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
  outDFforabf <- rbind(outDFforabf, cbind(tempDF))
  
}

df6 <- data.frame(x = 1:40)
df6$Species <- rep_len("Forest", length.out=40)
df6$Algorithm <- rep_len("ABF", length.out=40)
dfForABF<- cbind(df6, outDFforabf)
write.csv(dfForABF, file = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_ForABF_percents.csv")




###Getting the proportion of the boreal priority areas that fall within the caribou layers  
#CAZ Boreal Forest birds
#setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForCAZ")
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForCAZb")

file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)

outDFborforCAZ <- data.frame()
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
    
    rastListName <- substr(file_list[j],0,11)
    
    tempDF <- rbind(tempDF, cbind(iThresh, rastListName,propInCaribou ))
    
  }
  outDFborforCAZ <- rbind(outDFborforCAZ, cbind(tempDF))
  
}
df7 <- data.frame(x = 1:40)
df7$Species <- rep_len("Boreal Forest", length.out=40)
df7$Algorithm <- rep_len("CAZ", length.out=40)
dfBorForCaz<- cbind(df7, outDFborforCAZ)

write.csv(dfBorForCaz, file = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_BorForCAZ_percents.csv")
dfBorForCaz <- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_BorForCAZ_percents.csv")

############
###Getting the proportion of the boreal priority areas that fall within the caribou layers  
##Boreal forest species ABF
#setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForABF")
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForABFb")
file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)

outDFborforABF <- data.frame()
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
    
    rastListName <- substr(file_list[j],0,11)
    
    tempDF <- rbind(tempDF, cbind(iThresh, rastListName,propInCaribou ))
    
  }
  outDFborforABF <- rbind(outDFborforABF, cbind(tempDF))
  
}

df8 <- data.frame(x = 1:40)
df8$Species <- rep_len("Boreal Forest", length.out=40)
df8$Algorithm <- rep_len("ABF", length.out=40)
dfBorForABF<- cbind(df8, outDFborforABF)
write.csv(dfBorForABF, file = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_BorForABF_percents.csv")
dfBorForABF <- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_BorForABF_percents.csv")

###################

###Getting the proportion of the boreal priority areas that fall within the caribou layers  
#Wetland birds CAZ
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetCAZb")

file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)

outDFWetCAZ <- data.frame()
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
    
    rastListName <- substr(file_list[j],0,11)
    
    tempDF <- rbind(tempDF, cbind(iThresh, rastListName,propInCaribou ))
    
  }
  outDFWetCAZ <- rbind(outDFWetCAZ, cbind(tempDF))
  
}
df9 <- data.frame(x = 1:40)
df9$Species <- rep_len("Wetland", length.out=40)
df9$Algorithm <- rep_len("CAZ", length.out=40)
dfWetCAZ<- cbind(df9, outDFWetCAZ)

write.csv(dfWetCAZ, file = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_WetCAZ_percents.csv")
dfWetCAZ <- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_WetCAZ_percents.csv")


############
###Getting the proportion of the boreal priority areas that fall within the caribou layers  
##Wetland species ABF
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetABFb")
file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)

outDFWetABF <- data.frame()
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
    
    rastListName <- substr(file_list[j],0,11)
    
    tempDF <- rbind(tempDF, cbind(iThresh, rastListName,propInCaribou ))
    
  }
  outDFWetABF <- rbind(outDFWetABF, cbind(tempDF))
  
}

df10 <- data.frame(x = 1:40)
df10$Species <- rep_len("Wetland", length.out=40)
df10$Algorithm <- rep_len("ABF", length.out=40)
dfWetABF<- cbind(df10, outDFWetABF)
write.csv(dfWetABF, file = "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_WetABF_percents.csv")
dfWetABF<-  read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/TopPercents/EW2_WetABF_percents.csv")






#######################

#make dataframes for CAZ and ABF top percents

dfCAZ <- rbind(dfAllCaz, dfForCaz,dfBorForCaz, dfWetCAZ)
dfABF <- rbind(dfAllABF,dfForABF, dfBorForABF, dfWetABF)


#######################
dfCAZ$Representation <- (as.numeric(dfCAZ$propInCaribou))*100
dfCAZ$Percent <- 100-((as.numeric(dfCAZ$iThresh))*100)

rects <- data.frame(ystart = seq(0.5,4.5,1), yend = seq(1.5,5.5,1), 
                    col = letters[1:5])
ggplot() + geom_point(data=dfCAZ,size=3, position = position_dodge(width = 0.75),
                      aes(x=Representation, y=as.factor(Percent), shape=Species, group=Species)) +
  geom_rect(data=rects, aes(ymin=ystart, ymax=yend, xmin=0,
                            xmax=80, fill=col), alpha =0.5) + 
  scale_fill_manual(values = c("#F0E442", "#E69F00", "#D55E00","#0072B2","#009E73"))+
  coord_cartesian(ylim = c(0,45)) + coord_flip()+theme_bw()+ 
  theme(axis.text=element_text(size=16), axis.title = element_text(size=16))


dfABF$Representation <- (as.numeric(dfABF$propInCaribou))*100
dfABF$Percent <- 100-((as.numeric(dfABF$iThresh))*100)

rects <- data.frame(ystart = seq(0.5,4.5,1), yend = seq(1.5,5.5,1), 
                    col = letters[1:5])
ggplot() + geom_jitter(data=dfABF,size=3,position = position_dodge(width = 0.75),
                      aes(x=Representation, y=as.factor(Percent), shape=Species, group=Species)) +
  geom_rect(data=rects, aes(ymin=ystart, ymax=yend, xmin=0,
                            xmax=80, fill=col), alpha =0.5) +
  scale_fill_manual(values = c("#F0E442", "#E69F00", "#D55E00","#0072B2","#009E73"))+
  coord_cartesian(ylim = c(0,45)) + coord_flip()+theme_bw()+ 
  theme(axis.text=element_text(size=16), axis.title = element_text(size=16))



##Figure for presentation to go as example with the above plots
# Shapefile import
provstate <- st_read("W:/R-Drive-RR-ReSearch/Boreal/DataStuff/SpatialData/basemaps/province_state_line.shp")
caribou <- readOGR("C:/Users/tdochert/TDD/Projects/MultiSpp.Caribou/Data/Caribou/boreal_caribou_ranges.gpkg", "boreal_caribou_ranges")
# crs(caribou)
# Shapefile reprojection
caribou_lcc <- spTransform(caribou, crs("+proj=lcc +lat_0=0 +lon_0=-95 +lat_1=49 +lat_2=77 +x_0=0 +y_0=0 +ellps=GRS80 +units=m +no_defs"))


EW2percentcols <- colorRampPalette(c("lightgrey", "#0072B2","#D55E00", "#E69F00", "#F0E442"), space="Lab")
cutsEW2 <- c(0.0,0.75,0.83, 0.90, 0.95, 1.0)#set breaks


plot(trim(map28), col=EW2percentcols(6), breaks= cutsEW2, axes=FALSE, legend=FALSE, box=FALSE)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(map28, legend.only=TRUE, col=EW2percentcols(6), breaks=cutsEW2,
     legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.56, 0.75,0.83, 0.90, 0.95), 
                    labels=c(0.56, 0.75,0.83, 0.90, 0.95)))
 
map100 = raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForABF/scenario100.ABF_CE.rank.compressed.tif")
plot(trim(map100), col=EW2percentcols(6), breaks=cutsEW2, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(map74, legend.only=TRUE, col=EW2percentcols(6), breaks=cutsEW2, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.56, 0.75,0.83, 0.90, 0.95), 
                    labels=c(0.56, 0.75,0.83, 0.90, 0.95)))


##Figures of CAZ vs ABF top percents for All and BorFor and Wetland Only 

#make dataframes for CAZ and ABF top percents

dfCAZ <- rbind(dfAllCaz, dfBorForCaz, dfWetCAZ)
dfABF <- rbind(dfAllABF, dfBorForABF, dfWetABF)


#######################
dfCAZ$Representation <- (as.numeric(dfCAZ$propInCaribou))*100
dfCAZ$Percent <- 100-((as.numeric(dfCAZ$iThresh))*100)

rects <- data.frame(ystart = seq(0.5,4.5,1), yend = seq(1.5,5.5,1), 
                    col = letters[1:5])
ggplot() + geom_point(data=dfCAZ,size=3, position = position_dodge(width = 0.75),
                      aes(x=Representation, y=as.factor(Percent), shape=Species, group=Species)) + 
  geom_rect(data=rects, aes(ymin=ystart, ymax=yend, xmin=0,
                            xmax=80, fill=col), alpha =0.5) +
  scale_fill_manual(values = c("#F0E442", "#E69F00", "#D55E00","#0072B2","#009E73"))+
  coord_cartesian(ylim = c(0,45)) + coord_flip()+theme_bw()+ 
 
  theme(axis.text=element_text(size=16), axis.title = element_text(size=16))
  

dfABF$Representation <- (as.numeric(dfABF$propInCaribou))*100
dfABF$Percent <- 100-((as.numeric(dfABF$iThresh))*100)

rects <- data.frame(ystart = seq(0.5,4.5,1), yend = seq(1.5,5.5,1), 
                    col = letters[1:5])
ggplot() + geom_jitter(data=dfABF,size=3,position = position_dodge(width = 0.75),
                       aes(x=Representation, y=as.factor(Percent), shape=Species, group=Species)) +
  geom_rect(data=rects, aes(ymin=ystart, ymax=yend, xmin=0,
                            xmax=80, fill=col), alpha =0.5) +
  scale_fill_manual(values = c("#F0E442", "#E69F00", "#D55E00","#0072B2","#009E73"))+
  coord_cartesian(ylim = c(0,45)) + coord_flip()+theme_bw()+ 
  theme(axis.text=element_text(size=16), axis.title = element_text(size=16))

#map
EW2percentcols <- colorRampPalette(c("lightgrey", "#0072B2","#D55E00", "#E69F00", "#F0E442"), space="Lab")
EW2percentcolsb <- colorRampPalette(c("lightgrey", "#0072B2"), space="Lab")
cutsEW2 <- c(0.0,0.75,0.83, 0.90, 0.95, 1.0)#set breaks
cutsEW2b <- c(0.0,0.75,1.0)#set breaks

scenarioB01 
scenarioB01 = raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForCAZb/scenarioB01.CAZ_E.rank.compressed.tif")
plot(trim(scenarioB01), col=EW2percentcols(5), breaks=cutsEW2, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(scenarioB01, legend.only=TRUE, col=EW2percentcols(6), breaks=cutsEW2, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.75,0.83, 0.90, 0.95), 
                    labels=c(0.75,0.83, 0.90, 0.95)))

scenarioB01 = raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForCAZb/scenarioB01.CAZ_E.rank.compressed.tif")
plot(trim(scenarioB01), col=EW2percentcolsb(3), breaks=cutsEW2b, axes=FALSE, legend=FALSE, box=FALSE,cex.main=2.0)
plot(provstate, col="azure3", lwd=2, add=TRUE)
plot(caribou_lcc, lwd=2, add=TRUE)
plot(caribou_lcc, border=caribou_lcc@data$COLOUR, lwd=2, add=TRUE)
plot(scenarioB01, legend.only=TRUE, col=EW2percentcols(6), breaks=cutsEW2, legend.width=2, legend.shrink=1,
     axis.args=list(at=c(0.75,0.83, 0.90, 0.95), 
                    labels=c(0.75,0.83, 0.90, 0.95)))