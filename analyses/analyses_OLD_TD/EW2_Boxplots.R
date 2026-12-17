#preparing rasters for EW2 project
library(sf)
library(tmap)
library(viridis)
library(raster)
library(ggplot2)
library(dplyr)
tmap_mode("view")  #plot on map using tmap viewer

#boxplots - groups in panel figure
library(patchwork)


#Rosenberg categories
#Rosen <- read.csv("Rosenberg Data/aaw1313_Data_S1.csv")
#guilds<- inner_join(Spp3,Rosen, by = c("CommonName"))
#write.csv(guilds, "Rosenberg Data/guilds.csv")
#boxplots # all groups in one figure
guilds <- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Rosenberg Data/guilds.csv")
guilds2 <- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Rosenberg Data/Guilds_props.csv")



SppADMU<- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/ADMU/Spp_ADMUweights.csv")
Forest2spp<- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/ADMU/Forest2spp.csv")
Wetspp<- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/ADMU/Wetspp.csv")
library(dplyr)
#ForestADMU<- left_join(Forest2spp, SppADMU, by = "id")
#WetADMU<- left_join(Wetspp, SppADMU, by = "id")

#write.csv(ForestADMU, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/ADMU/Forest2spp_ADMU.csv")
#write.csv(WetADMU, "C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/ADMU/Wetspp_ADMU.csv")
ForestADMU <- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/ADMU/Forest2spp_ADMU.csv")
WetADMU <- read.csv("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/ADMU/Wetspp_ADMU.csv")
########################################################
types <- subset(guilds2, Groups == "Types")
forests <- subset(guilds2, Groups == "Forests")
status <- subset(guilds2, Groups == "Status")
mig <- subset(guilds2, Groups == "Migratory")
group_bird <- subset(guilds2, subset = Guilds %in% c("Wetland","Boreal Forest","All")) 

TDD1<- theme(axis.title.x=element_blank(),
             axis.title.y=element_blank(),
             legend.position = "none", 
             axis.text.x = element_text(angle = 45, hjust = 1)) 

p1 <- ggplot(group_bird, aes(x=factor(Guilds),y=Prop_cBor,fill=Guilds, alpha=Guilds))+
  geom_hline(yintercept = 0.44, lty="dotted") + geom_boxplot() +
  scale_fill_manual(values=c("#69b3a2","grey", "grey")) + 
  scale_alpha_manual(values=c(1,1,0.5)) +
  theme_bw() +
  stat_summary(fun=mean, geom="point", shape=15, size=4, color="black", fill="black")+
  theme(axis.title.x=element_blank(),axis.title.y=element_blank(), text = element_text(size=20),
        legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1)) 
p1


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
  geom_hline(yintercept = 0.44, lty="dotted")+ geom_boxplot(fill="#69b3a2", alpha=1) + theme_bw()+ 
  stat_summary(fun=mean, geom="point", shape=15, size=4, color="black", fill="black")+
  theme(axis.title.x=element_blank(),axis.title.y=element_blank(), text = element_text(size=20), 
        legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1)) 
p4


(p1 | p4) ##patchwork panel plot without changing axis titles
