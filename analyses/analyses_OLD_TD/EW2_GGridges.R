library(raster)
library(ggridges)
library(ggplot2)
library(vioplot)


#to understand the spread of prioritization cell values in the boreal caribou ranges using
#ridgeline plots &
#violin plots

#load files with list of rasters to be used for the plots and their groupings
AllGroup <- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Figures/RidgePlots/Ridgeplot_groupsAll.csv")
BorForGroup <- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Figures/RidgePlots/Ridgeplot_groupsBorFor.csv")
WetGroup <- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Analyses/Figures/RidgePlots/Ridgeplot_groupsWet.csv")



setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZb")

#load caribou ranges raster
Caribou_rast2<- raster("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Caribou/CaribouRanges1km.tif")

#load protected area rasters
BorealPAs<- raster("1.SpatialLayerPreparation/Canada boundaries/PAs/BorealPAs.tif")

#All birds--------------------------------------------------------------------------------------


setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllCAZb")
file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)

#mask all of the ALL CAZ bird layers by the caribou ranges
for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, Caribou_rast2)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-caribouMask.tif"))
  # so we can keep track
  print(i)
}

#inverse mask the ALL CAZ priority layers to get everything OUTSIDE the caribou ranges
for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, Caribou_rast2, inverse = TRUE)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-caribouMask_outside.tif"))
  # so we can keep track
  print(i)
}

#mask all of the ALL CAZ bird layers by the protected areas
for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, BorealPAs)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-PAMask.tif"))
  # so we can keep track
  print(i)
}

#load masked rasters
a01 <- raster('scenarioA01.C-caribouMask.tif')
a02 <- raster('scenarioA02.C-caribouMask.tif')
a03 <- raster('scenarioA03.C-caribouMask.tif')
a05 <- raster('scenarioA05.C-caribouMask.tif')
a01_pa<- raster('scenarioA01.C-PAMask.tif')
a02_pa <- raster('scenarioA02.C-PAMask.tif')
a03_pa <- raster('scenarioA03.C-PAMask.tif')
a05_pa <- raster('scenarioA05.C-PAMask.tif')
a01_out<- raster('scenarioA01.C-caribouMask_outside.tif')
a02_out<- raster('scenarioA02.C-caribouMask_outside.tif')
a03_out<- raster('scenarioA03.C-caribouMask_outside.tif')
a05_out<- raster('scenarioA05.C-caribouMask_outside.tif')


#make a raster list of the priority areas rasters for all ABF birds
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_AllABFb")
file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)

#mask all of the ALL ABF bird layers by the caribou ranges
for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, Caribou_rast2)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-caribouMask.tif"))
  # so we can keep track
  print(i)
}

#mask all of the ALL ABF bird layers by the protected areas
for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, BorealPAs)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-PAMask.tif"))
  # so we can keep track
  print(i)
}

#load all of the masked rasters
a09 <- raster('scenarioA09.A-caribouMask.tif')
a10 <- raster('scenarioA10.A-caribouMask.tif')
a11<- raster('scenarioA11.A-caribouMask.tif')
a13 <- raster('scenarioA13.A-caribouMask.tif')
a09_pa <- raster('scenarioA09.A-PAMask.tif')
a10_pa <- raster('scenarioA10.A-PAMask.tif')
a11_pa<- raster('scenarioA11.A-PAMask.tif')
a13_pa <- raster('scenarioA13.A-PAMask.tif')


xA1 <- sampleRandom(a01, ncell(a01)*.44, asRaster=TRUE) #randomly select 44% of the pixels to see what their density or median are
a01_samp <- sampleRandom(a01, ncell(a01)*.25, asRaster=FALSE) 

density(a01)#look at cell value density
density(a06)
density(a03)
density(a05)

density(a9)
density(a11)
calc(xA1, median)
cellStats(a01, stat='mean')
cellStats(a01, stat='sd')
cellStats(a11, stat='mean')
cellStats(a11, stat='sd')
cellStats(a01_pa, stat='mean')#estimate cell mean value 
cellStats(a02_pa, stat='mean')
cellStats(a03_pa, stat='mean')
cellStats(a05_pa, stat='mean')
cellStats(a09_pa, stat='mean')
cellStats(a10_pa, stat='mean')
cellStats(a11_pa, stat='mean')
cellStats(a13_pa, stat='mean')

cellStats(a01_out, stat='mean')
cellStats(a02_out, stat='mean')
cellStats(a03_out, stat='mean')
cellStats(a05_out, stat='mean')


#plot All species pixels values ----------------------------------------------------------------------
#raster lists
rasterlist <- list(a01, a02, a03, a05, a09, a10, a11, a13)
names(rasterlist) <- c('a01', 'a02', 'a03', 'a05', 'a09','a10' ,'a11','a13') 

df <- lapply(names(rasterlist), function(i) {
  data.frame(
    rastername = i,
    value = as.vector(rasterlist[[i]])
  )
})
df <- do.call(rbind, df)
df <- na.omit(df)



#add information to df for grouping plots from ALlgroup file
dfgroup = df
dfgroup <- dplyr::left_join(dfgroup, AllGroup, by='rastername')


#basic violin plots
v2 <- ggplot(dfgroup, aes(x = group, y = value, fill = algo)) + 
  geom_violin(position = position_dodge(0.75),alpha = 0.5)+ 
  scale_fill_manual(values = c("#56B4E9", "#009E73"))+ #colour the representation vs diversity focused two diff colours
  #geom_hline(yintercept = 0.5, linetype = "dashed", color = "black", size = 0.5)+#add the mean line for all pixels in the boreal region = 0.5
  #geom_hline(yintercept = 0.55, linetype = "solid", color = "black", size = 0.5)+#add the mean pixel value for all pixels within protected areas for comparison
  theme_classic()
v2 + geom_boxplot(width=.20, position = position_dodge(0.75))+ scale_fill_manual(values = c("#56B4E9","#009E73"))+
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "black", size = 0.5)+#add the mean line for all pixels in the boreal region = 0.5
  geom_hline(yintercept = 0.55, linetype = "solid", color = "#E69F00", size = 0.5)#add the mean pixel value for all pixels within protected areas for comparison

dev.off()

#create ggridges plots of the distribution of priority values and median in the caribou ranges for all species
ggplot(df, aes(x = value, fill = rastername)) + geom_density(alpha = 0.3)


p1 <- ggplot(df, aes(x = value, y = rastername, fill = rastername)) +
  stat_density_ridges(bandwidth = 0.035, quantile_lines = TRUE, quantiles = 2,  scale = 2, rel_min_height = 0.01, alpha = 0.5)+#quantiles=2 gives median
  scale_fill_manual(values = c("#56B4E9", "#56B4E9","#56B4E9","#56B4E9","#009E73","#009E73","#009E73","#009E73"))+ #colour the representation vs diversity focused two diff colours
  geom_vline(xintercept = 0.5, linetype = "dashed", color = "black", size = 0.5)+#add the mean line for all pixels in the boreal region = 0.5
    geom_vline(xintercept = 0.55, linetype = "solid", color = "darkorange1", size = 0.5)+#add the mean pixel value for all pixels within protected areas for comparison
  theme_ridges(grid = FALSE, center_axis_labels = FALSE)

gc()

v3 <- ggplot(dfgroup, aes(x = group, y = value, fill = algo)) + 
  geom_boxplot(width=.20, position = position_dodge(0.75))+ 
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "black", size = 0.5)+#add the mean line for all pixels in the boreal region = 0.5
  geom_hline(yintercept = 0.55, linetype = "solid", color = "#E69F00", size = 0.5)+#add the mean pixel value for all pixels within protected areas for comparison
  scale_fill_manual(values = c("#56B4E9","#009E73"))+ #colour the representation vs diversity focused two diff colours
  theme_ridges(grid = FALSE, center_axis_labels = FALSE)


#create split violin plots
v1 <- ggplot(df, aes(x = value, y = rastername, fill = rastername)) +
  geom_split_violin(trim = TRUE) +
  stat_summary(fun.y = "median", geom = "crossbar", 
               width = 0.25,
               position = position_dodge(width = .25)) +
  labs(x = NULL, y = "GM Attitude Score") +
  theme_classic() +
  theme(text = element_text(size = 20)) +
  scale_x_discrete(labels = c("0" = "Control\nCondition", "1" = "GM\nCondition")) +
  scale_fill_manual(
    values = c("#E69F00", "#999999"),
    name = "Survey\nPart",
    breaks = c("1", "2"),
    labels = c("Time 1", "Time 5")
  )

#BorealForest Birds--------------------------------------------------------------


#mask all of the BorFor CAZ bird layers by the caribou ranges
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForCAZb")
file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)


for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, Caribou_rast2)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-caribouMask.tif"))
  # so we can keep track
  print(i)
}

for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, BorealPAs)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-PAMask.tif"))
  # so we can keep track
  print(i)
}

b01 <- raster('scenarioB01.C-caribouMask.tif')
b02 <- raster('scenarioB02.C-caribouMask.tif')
b03 <- raster('scenarioB03.C-caribouMask.tif')
b05 <- raster('scenarioB05.C-caribouMask.tif')
b01_pa <- raster('scenarioB01.C-PAMask.tif')
b02_pa <- raster('scenarioB02.C-PAMask.tif')
b03_pa <- raster('scenarioB03.C-PAMask.tif')
b05_pa <- raster('scenarioB05.C-PAMask.tif')

#mask all of the ALL ABF bird layers by the caribou ranges
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_BorForABFb")
file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)

for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, Caribou_rast2)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-caribouMask.tif"))
  # so we can keep track
  print(i)
}

for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, BorealPAs)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-PAMask.tif"))
  # so we can keep track
  print(i)
}

b09 <- raster('scenarioB09.A-caribouMask.tif')
b10 <- raster('scenarioB10.A-caribouMask.tif')
b11<- raster('scenarioB11.A-caribouMask.tif')
b13 <- raster('scenarioB13.A-caribouMask.tif')
b09_pa <- raster('scenarioB09.A-PAMask.tif')
b10_pa <- raster('scenarioB10.A-PAMask.tif')
b11_pa<- raster('scenarioB11.A-PAMask.tif')
b13_pa <- raster('scenarioB13.A-PAMask.tif')

xA1 <- sampleRandom(a01, ncell(a01)*.44, asRaster=TRUE) #randomly select 44% of the pixels to see what their density or median are
density(b01)#look at cell value density
density(a06)
density(a03)
density(a05)

density(b09)
density(a11)
calc(xA1, median)
cellStats(xA1, stat='mean')
cellStats(a1, stat='sd')
cellStats(a11, stat='mean')
cellStats(a11, stat='sd')
cellStats(b01_pa, stat='mean')
cellStats(b02_pa, stat='mean')
cellStats(b03_pa, stat='mean')
cellStats(b05_pa, stat='mean')
cellStats(b09_pa, stat='mean')
cellStats(b10_pa, stat='mean')
cellStats(b11_pa, stat='mean')
cellStats(b13_pa, stat='mean')

##set colour pallette and breaks for figures
bluegreen.colors2 <- colorRampPalette(c("lightyellow","lightyellow1","#FFFACD", "khaki1",  "greenyellow", "green2",  "mediumturquoise", "#007FFF", "blue", "navy"), space="Lab")
cuts <- c(0.0, 0.10, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90, 1.0)#set breaks

#raster lists
rasterlist2 <- list(b01, b02, b03, b05, b09, b10, b11, b13)
names(rasterlist2) <- c('b01', 'b02', 'b03', 'b05', 'b09','b10' ,'b11','b13') 

df2 <- lapply(names(rasterlist2), function(i) {
  data.frame(
    rastername = i,
    value = as.vector(rasterlist2[[i]])
  )
})
df2 <- do.call(rbind, df2)
df2 <- na.omit(df2)

#add information to df for grouping plots from ALlgroup file
dfgroup2 = df2
dfgroup2 <- dplyr::left_join(dfgroup2, BorForGroup, by='rastername')


#basic violin plots
v4 <- ggplot(dfgroup2, aes(x = group, y = value, fill = algo)) + 
  geom_violin(position = position_dodge(0.75),alpha = 0.5)+ 
  scale_fill_manual(values = c("#56B4E9", "#009E73"))+ #colour the representation vs diversity focused two diff colours
  #geom_hline(yintercept = 0.5, linetype = "dashed", color = "black", size = 0.5)+#add the mean line for all pixels in the boreal region = 0.5
  #geom_hline(yintercept = 0.488, linetype = "solid", color = "black", size = 0.5)+#add the mean pixel value for all pixels within protected areas for comparison
  theme_classic()
v4 + geom_boxplot(width=.20, position = position_dodge(0.75))+ scale_fill_manual(values = c("#56B4E9","#009E73"))+
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "black", size = 0.5)+#add the mean line for all pixels in the boreal region = 0.5
  geom_hline(yintercept = 0.488, linetype = "solid", color = "#E69F00", size = 0.5)#add the mean pixel value for all pixels within protected areas for comparison
#
 
ggplot(df2, aes(x = value, fill = rastername)) + geom_density(alpha = 0.3)

p2 <- ggplot(df2, aes(x = value, y = rastername, fill = rastername)) +
  stat_density_ridges(bandwidth = 0.035, quantile_lines = TRUE, quantiles = 2,  scale = 2, alpha = 0.5)+
  scale_fill_manual(values = c("#56B4E9", "#56B4E9","#56B4E9","#56B4E9","#009E73","#009E73","#009E73","#009E73"))+
  geom_vline(xintercept = 0.5, linetype = "dashed", color = "black", size = 0.5)+
  geom_vline(xintercept = 0.49, linetype = "solid", color = "darkorange1", size = 0.5)+
  theme_ridges(grid = FALSE, center_axis_labels = FALSE)

#Wetland Birds-------------------------------------------------------------

#mask all of the Wet CAZ bird layers by the caribou ranges
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetCAZb")
file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)

#mask the bird priority rasters with the caribou ranges
for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, Caribou_rast2)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-caribouMask.tif"))
  # so we can keep track
  print(i)
}

#mask the bird priority rasters with the protected areas
for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, BorealPAs)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-PAMask.tif"))
  # so we can keep track
  print(i)
}

w01 <- raster('scenarioW01.C-caribouMask.tif')
w02 <- raster('scenarioW02.C-caribouMask.tif')
w03 <- raster('scenarioW03.C-caribouMask.tif')
w05 <- raster('scenarioW05.C-caribouMask.tif')
w01_pa <- raster('scenarioW01.C-PAMask.tif')
w02_pa <- raster('scenarioW02.C-PAMask.tif')
w03_pa <- raster('scenarioW03.C-PAMask.tif')
w05_pa <- raster('scenarioW05.C-PAMask.tif')

#mask all of the ALL ABF bird layers by the caribou ranges
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/OutputRasters_WetABFb")
file_list <- list.files(pattern = "rank.compressed.tif$")
rastList <- lapply(file_list, FUN=raster)

for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, Caribou_rast2)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-caribouMask.tif"))
  # so we can keep track
  print(i)
}

for (i in 1:length(rastList)) {
  # grab the ith raster from the list
  iRast <- rastList[[i]]
  # mask the ith raster by the study region
  iMask <- mask(iRast, BorealPAs)
  # write the raster to folder (using file_list naming help)
  writeRaster(iMask, filename=paste0(substr(file_list[i],0,13), "-PAMask.tif"))
  # so we can keep track
  print(i)
}
w09orig <- raster('scenarioW09.ABF_E.rank.compressed.tif')
w09 <- raster('scenarioW09.A-caribouMask.tif')
w10 <- raster('scenarioW10.A-caribouMask.tif')
w11<- raster('scenarioW11.A-caribouMask.tif')
w13 <- raster('scenarioW13.A-caribouMask.tif')
w09_pa <- raster('scenarioW09.A-PAMask.tif')
w10_pa <- raster('scenarioW10.A-PAMask.tif')
w11_pa<- raster('scenarioW11.A-PAMask.tif')
w13_pa <- raster('scenarioW13.A-PAMask.tif')

xA1 <- sampleRandom(a01, ncell(a01)*.44, asRaster=TRUE) #randomly select 44% of the pixels to see what their density or median are
density(b01)#look at cell value density
density(a06)
density(a03)
density(a05)

density(b09)
density(a11)
calc(xA1, median)
cellStats(xA1, stat='mean')
cellStats(a1, stat='sd')
cellStats(a11, stat='mean')
cellStats(a11, stat='sd')
cellStats(w01_pa, stat='mean')
cellStats(w02_pa, stat='mean')
cellStats(w03_pa, stat='mean')
cellStats(w05_pa, stat='mean')
cellStats(w09_pa, stat='mean')
cellStats(w10_pa, stat='mean')
cellStats(w11_pa, stat='mean')
cellStats(w13_pa, stat='mean')

#plot wetland species pixel values-------------------------------------------------------------

#raster lists
rasterlist3 <- list(w01, w02, w03, w05, w09, w10, w11, w13)
names(rasterlist3) <- c('w01', 'w02', 'w03', 'w05', 'w09','w10' ,'w11','w13') 

df3 <- lapply(names(rasterlist3), function(i) {
  data.frame(
    rastername = i,
    value = as.vector(rasterlist3[[i]])
  )
})
df3 <- do.call(rbind, df3)
df3 <- na.omit(df3)

#add information to df for grouping plots from ALlgroup file
dfgroup3 = df3
dfgroup3 <- dplyr::left_join(dfgroup3, WetGroup, by='rastername')


#basic violin plots
v5 <- ggplot(dfgroup3, aes(x = group, y = value, fill = algo)) + 
  geom_violin(position = position_dodge(0.75),alpha = 0.5)+ 
  scale_fill_manual(values = c("#56B4E9", "#009E73"))+ #colour the representation vs diversity focused two diff colours
  #geom_hline(yintercept = 0.5, linetype = "dashed", color = "black", size = 0.5)+#add the mean line for all pixels in the boreal region = 0.5
  #geom_hline(yintercept = 0.528, linetype = "solid", color = "black", size = 0.5)+#add the mean pixel value for all pixels within protected areas for comparison
  theme_classic()
v5 + geom_boxplot(width=.20, position = position_dodge(0.75))+ scale_fill_manual(values = c("#56B4E9","#009E73"))+
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "black", size = 0.5)+#add the mean line for all pixels in the boreal region = 0.5
  geom_hline(yintercept = 0.528, linetype = "solid", color = "#E69F00", size = 0.5)#add the mean pixel value for all pixels within protected areas for comparison
#


#ggridges plots
ggplot(df3, aes(x = value, fill = rastername)) + geom_density(alpha = 0.3)

p3 <- ggplot(df3, aes(x = value, y = rastername, fill = rastername)) +
  stat_density_ridges(bandwidth = 0.035, quantile_lines = TRUE, quantiles = 2,  scale = 2, alpha = 0.5)+
  scale_fill_manual(values = c("#56B4E9", "#56B4E9","#56B4E9","#56B4E9","#009E73","#009E73","#009E73","#009E73"))+
  geom_vline(xintercept = 0.5, linetype = "dashed", color = "black", size = 0.5)+
  geom_vline(xintercept = 0.528, linetype = "solid", color = "darkorange1", size = 0.5)+
  theme_ridges(grid = FALSE, center_axis_labels = FALSE)
p3

#editing version-----------------------------------------------
#
ggplot(df, aes(x = value, y = rastername, fill = rastername)) +
  stat_density_ridges(bandwidth = 0.035, quantile_lines = FALSE, quantiles = c(0.10, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90),  scale = 3, alpha = 0.5)+
  scale_fill_manual(values = c("lightyellow","lightyellow1","#FFFACD", "khaki1",  "greenyellow", "green2",  "mediumturquoise", "#007FFF", "blue", "navy"),name=NULL)+
  geom_vline(xintercept = 0.44, linetype = "dashed", color = "black", size = 0.5)+
  theme_ridges(grid = FALSE, center_axis_labels = FALSE)

###

#extra ideas for viz
#https://github.com/z3tt/beyond-bar-and-box-plots/blob/main/README.md

