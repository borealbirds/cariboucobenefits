##EW2##Curve Figures
#All spp

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Outputs_final/Outputs_All")
#import All output table with CAZ
sce22 <- read.table("outputs_scenarioA01/scenarioA01.CAZ_E.curves.txt")
sce24 <- read.table("outputs_scenarioA02/scenarioA02.CAZ_E.curves.txt")
sce30 <- read.table("outputs_scenarioA03/scenarioA03.CAZ_CE.curves.txt")
sce32 <- read.table("outputs_scenario32/scenario32.CAZ_CE.curves.txt")
#sce58 <- read.table("outputs_scenario58b/scenario58b.CAZ_E.curves.txt")
#sce59 <- read.table("outputs_scenario59b/scenario59b.CAZ_E.curves.txt")
#sce70 <- read.table("outputs_scenario70/scenario70.CAZ_CE.curves.txt")
#sce71 <- read.table("outputs_scenario71/scenario71.CAZ_CE.curves.txt")
sceA05 <- read.table("outputs_scenarioA05/scenarioA05.CAZ_E.curves.txt")
sceA06 <- read.table("outputs_scenarioA06/scenarioA06.CAZ_E.curves.txt")
sceA07 <- read.table("outputs_scenarioA07/scenarioA07.CAZ_CE.curves.txt")
sceA08 <- read.table("outputs_scenarioA08/scenarioA08.CAZ_CE.curves.txt")

#The fourth column in each of the above tables represents the average proportion of marshbird species' populations that are conserved. The first column represnts proportion of lastscape lost (not conserved) and should be the same for both tables (standard output from Zonation). Isolate columns neede and combine both
dfsce22 <- data.frame("PropCons" = 1-sce22$V1, "MeanPropPop" = sce22$V4, "Scenario" = "22", "Algorithm" = "CAZ","Species" = "All")
dfsce24 <- data.frame("PropCons" = 1-sce24$V1, "MeanPropPop" = sce24$V4, "Scenario" = "24","Algorithm" = "CAZ","Species" = "All")
dfsce30 <- data.frame("PropCons" = 1-sce30$V1, "MeanPropPop" = sce30$V4, "Scenario" = "30","Algorithm" = "CAZ","Species" = "All")
dfsce32 <- data.frame("PropCons" = 1-sce32$V1, "MeanPropPop" = sce32$V4, "Scenario" = "32","Algorithm" = "CAZ","Species" = "All")
dfsceA05 <- data.frame("PropCons" = 1-sceA05$V1, "MeanPropPop" = sceA05$V4, "Scenario" = "A05","Algorithm" = "CAZ","Species" = "All")
dfsceA06 <- data.frame("PropCons" = 1-sceA06$V1, "MeanPropPop" = sceA06$V4, "Scenario" = "A06","Algorithm" = "CAZ","Species" = "All")
dfsceA07 <- data.frame("PropCons" = 1-sceA07$V1, "MeanPropPop" = sceA07$V4, "Scenario" = "A07","Algorithm" = "CAZ","Species" = "All")
dfsceA08 <- data.frame("PropCons" = 1-sceA08$V1, "MeanPropPop" = sceA08$V4, "Scenario" = "A08","Algorithm" = "CAZ","Species" = "All")
curvesAllCAZ <- rbind(dfsce22, dfsce24, dfsce30, dfsce32, dfsceA05, dfsceA06, dfsceA07, dfsceA08)

#import All output table with ABF
sce26 <- read.table("outputs_scenario26/scenario26b.ABF_E.curves.txt")
sce28 <- read.table("outputs_scenario28/scenario28b.ABF_E.curves.txt")
sce34 <- read.table("outputs_scenario34/scenario34.ABF_CE.curves.txt")
sce36 <- read.table("outputs_scenario36/scenario36.ABF_CE.curves.txt")
#sce60 <- read.table("outputs_scenario60b/scenario60b.ABF_E.curves.txt")
#sce61 <- read.table("outputs_scenario61b/scenario61b.ABF_E.curves.txt")
#sce72 <- read.table("outputs_scenario72/scenario72.ABF_CE.curves.txt")
#sce73 <- read.table("outputs_scenario73/scenario73.ABF_CE.curves.txt")
sceA13 <- read.table("outputs_scenarioA13/scenarioA13.ABF_E.curves.txt")
sceA14 <- read.table("outputs_scenarioA14/scenarioA14.ABF_E.curves.txt")
sceA15 <- read.table("outputs_scenarioA15/scenarioA15.ABF_CE.curves.txt")
sceA16 <- read.table("outputs_scenarioA16/scenarioA16.ABF_CE.curves.txt")

#The fourth column in each of the above tables represents the average proportion of marshbird species' populations that are conserved. The first column represnts proportion of lastscape lost (not conserved) and should be the same for both tables (standard output from Zonation). Isolate columns neede and combine both
dfsce26 <- data.frame("PropCons" = 1-sce26$V1, "MeanPropPop" = sce26$V4, "Scenario" = "26", "Algorithm" = "ABF","Species" = "All")
dfsce28 <- data.frame("PropCons" = 1-sce28$V1, "MeanPropPop" = sce28$V4, "Scenario" = "28","Algorithm" = "ABF","Species" = "All")
dfsce34 <- data.frame("PropCons" = 1-sce34$V1, "MeanPropPop" = sce34$V4, "Scenario" = "34","Algorithm" = "ABF","Species" = "All")
dfsce36 <- data.frame("PropCons" = 1-sce36$V1, "MeanPropPop" = sce36$V4, "Scenario" = "36","Algorithm" = "ABF","Species" = "All")
dfsceA13 <- data.frame("PropCons" = 1-sceA13$V1, "MeanPropPop" = sceA13$V4, "Scenario" = "A13","Algorithm" = "ABF","Species" = "All")
dfsceA14 <- data.frame("PropCons" = 1-sceA14$V1, "MeanPropPop" = sceA14$V4, "Scenario" = "A14","Algorithm" = "ABF","Species" = "All")
dfsceA15 <- data.frame("PropCons" = 1-sceA15$V1, "MeanPropPop" = sceA15$V4, "Scenario" = "A15","Algorithm" = "ABF","Species" = "All")
dfsceA16 <- data.frame("PropCons" = 1-sceA16$V1, "MeanPropPop" = sceA16$V4, "Scenario" = "A16","Algorithm" = "ABF","Species" = "All")
curvesAllABF<- rbind(dfsce26, dfsce28, dfsce34, dfsce36, dfsceA13, dfsceA14, dfsceA15, dfsceA16)

setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Outputs_final/Outputs_Forest")

#import Forest output table with CAZ
sce74 <- read.table("outputs_scenario74/scenario74.CAZ_E.curves.txt")
sce75 <- read.table("outputs_scenario75/scenario75.CAZ_E.curves.txt")
sce76 <- read.table("outputs_scenario76b/scenario76.CAZ_CE.curves.txt")
sce77 <- read.table("outputs_scenario77b/scenario77.CAZ_CE.curves.txt")
#sce62 <- read.table("outputs_scenario62/scenario62.CAZ_E.curves.txt")
#sce63 <- read.table("outputs_scenario63/scenario63.CAZ_E.curves.txt")
#sce82 <- read.table("outputs_scenario82/scenario82.CAZ_CE.curves.txt")
#sce83 <- read.table("outputs_scenario83/scenario83.CAZ_CE.curves.txt")
sceF05 <- read.table("outputs_scenarioF05/scenarioF05.CAZ_E.curves.txt")
sceF06 <- read.table("outputs_scenarioF06/scenarioF06.CAZ_E.curves.txt")
sceF07 <- read.table("outputs_scenarioF07/scenarioF07.CAZ_CE.curves.txt")
sceF08 <- read.table("outputs_scenarioF08/scenarioF08.CAZ_CE.curves.txt")

#The fourth column in each of the above tables represents the average proportion of marshbird species' populations that are conserved. The first column represnts proportion of lastscape lost (not conserved) and should be the same for both tables (standard output from Zonation). Isolate columns neede and combine both
dfsce74 <- data.frame("PropCons" = 1-sce74$V1, "MeanPropPop" = sce74$V4, "Scenario" = "74", "Algorithm" = "CAZ","Species" = "Forest")
dfsce75 <- data.frame("PropCons" = 1-sce75$V1, "MeanPropPop" = sce75$V4, "Scenario" = "75","Algorithm" = "CAZ","Species" = "Forest")
dfsce76 <- data.frame("PropCons" = 1-sce76$V1, "MeanPropPop" = sce76$V4, "Scenario" = "76","Algorithm" = "CAZ","Species" = "Forest")
dfsce77 <- data.frame("PropCons" = 1-sce77$V1, "MeanPropPop" = sce77$V4, "Scenario" = "77","Algorithm" = "CAZ","Species" = "Forest")
dfsceF05 <- data.frame("PropCons" = 1-sceF05$V1, "MeanPropPop" = sceF05$V4, "Scenario" = "F05","Algorithm" = "CAZ","Species" = "Forest")
dfsceF06 <- data.frame("PropCons" = 1-sceF06$V1, "MeanPropPop" = sceF06$V4, "Scenario" = "F06","Algorithm" = "CAZ","Species" = "Forest")
dfsceF07 <- data.frame("PropCons" = 1-sceF07$V1, "MeanPropPop" = sceF07$V4, "Scenario" = "F07","Algorithm" = "CAZ","Species" = "Forest")
dfsceF08 <- data.frame("PropCons" = 1-sceF08$V1, "MeanPropPop" = sceF08$V4, "Scenario" = "F08","Algorithm" = "CAZ","Species" = "Forest")
curvesForCAZ<- rbind(dfsce74, dfsce75, dfsce76, dfsce77, dfsceF05, dfsceF06, dfsceF07, dfsceF08)

#import Forest output table with ABF
sce78 <- read.table("outputs_scenario78/scenario78.ABF_E.curves.txt")
sce79 <- read.table("outputs_scenario79/scenario79.ABF_E.curves.txt")
sce80 <- read.table("outputs_scenario80b/scenario80.ABF_CE.curves.txt")
sce81 <- read.table("outputs_scenario81b/scenario81.ABF_CE.curves.txt")
sceF13 <- read.table("outputs_scenarioF13/scenarioF13.ABF_E.curves.txt")
sceF14 <- read.table("outputs_scenarioF14/scenarioF14.ABF_E.curves.txt")
sceF15 <- read.table("outputs_scenarioF15/scenarioF15.ABF_CE.curves.txt")
sceF16 <- read.table("outputs_scenarioF16/scenarioF16.ABF_CE.curves.txt")

#The fourth column in each of the above tables represents the average proportion of marshbird species' populations that are conserved. The first column represnts proportion of lastscape lost (not conserved) and should be the same for both tables (standard output from Zonation). Isolate columns neede and combine both
dfsce78 <- data.frame("PropCons" = 1-sce78$V1, "MeanPropPop" = sce78$V4, "Scenario" = "78", "Algorithm" = "ABF","Species" = "Forest")
dfsce79 <- data.frame("PropCons" = 1-sce79$V1, "MeanPropPop" = sce79$V4, "Scenario" = "79","Algorithm" = "ABF","Species" = "Forest")
dfsce80 <- data.frame("PropCons" = 1-sce80$V1, "MeanPropPop" = sce80$V4, "Scenario" = "80","Algorithm" = "ABF","Species" = "Forest")
dfsce81 <- data.frame("PropCons" = 1-sce81$V1, "MeanPropPop" = sce81$V4, "Scenario" = "81","Algorithm" = "ABF","Species" = "Forest")
dfsceF13 <- data.frame("PropCons" = 1-sceF13$V1, "MeanPropPop" = sceF13$V4, "Scenario" = "F13","Algorithm" = "ABF","Species" = "Forest")
dfsceF14 <- data.frame("PropCons" = 1-sceF14$V1, "MeanPropPop" = sceF14$V4, "Scenario" = "F14","Algorithm" = "ABF","Species" = "Forest")
dfsceF15 <- data.frame("PropCons" = 1-sceF15$V1, "MeanPropPop" = sceF15$V4, "Scenario" = "F15","Algorithm" = "ABF","Species" = "Forest")
dfsceF16 <- data.frame("PropCons" = 1-sceF16$V1, "MeanPropPop" = sceF16$V4, "Scenario" = "F16","Algorithm" = "ABF","Species" = "Forest")
curvesForABF<- rbind(dfsce78, dfsce79, dfsce80, dfsce81, dfsceF13, dfsceF14, dfsceF15, dfsceF16)


##Boreal Forest species curves
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Outputs_final/Outputs_BorFor")

#import Forest output table with CAZ
sce86 <- read.table("outputs_scenario86/scenario86.CAZ_E.curves.txt")
sce87 <- read.table("outputs_scenario87/scenario87.CAZ_E.curves.txt")
sce88 <- read.table("outputs_scenario88/scenario88.CAZ_CE.curves.txt")
sce89 <- read.table("outputs_scenario89/scenario89.CAZ_CE.curves.txt")
sceB05 <- read.table("outputs_scenarioB05/scenarioB05.CAZ_E.curves.txt")
sceB06 <- read.table("outputs_scenarioB06/scenarioB06.CAZ_E.curves.txt")
sceB07 <- read.table("outputs_scenarioB07/scenarioB07.CAZ_CE.curves.txt")
sceB08 <- read.table("outputs_scenarioB08/scenarioB08.CAZ_CE.curves.txt")

#The fourth column in each of the above tables represents the average proportion of marshbird species' populations that are conserved. The first column represnts proportion of lastscape lost (not conserved) and should be the same for both tables (standard output from Zonation). Isolate columns neede and combine both
dfsce86 <- data.frame("PropCons" = 1-sce86$V1, "MeanPropPop" = sce86$V4, "Scenario" = "86", "Algorithm" = "CAZ","Species" = "BorFor")
dfsce87 <- data.frame("PropCons" = 1-sce87$V1, "MeanPropPop" = sce87$V4, "Scenario" = "87","Algorithm" = "CAZ","Species" = "BorFor")
dfsce88 <- data.frame("PropCons" = 1-sce88$V1, "MeanPropPop" = sce88$V4, "Scenario" = "88","Algorithm" = "CAZ","Species" = "BorFor")
dfsce89 <- data.frame("PropCons" = 1-sce89$V1, "MeanPropPop" = sce89$V4, "Scenario" = "89","Algorithm" = "CAZ","Species" = "BorFor")
dfsceB05 <- data.frame("PropCons" = 1-sceB05$V1, "MeanPropPop" = sceB05$V4, "Scenario" = "B05","Algorithm" = "CAZ","Species" = "BorFor")
dfsceB06 <- data.frame("PropCons" = 1-sceB06$V1, "MeanPropPop" = sceB06$V4, "Scenario" = "B06","Algorithm" = "CAZ","Species" = "BorFor")
dfsceB07 <- data.frame("PropCons" = 1-sceB07$V1, "MeanPropPop" = sceB07$V4, "Scenario" = "B07","Algorithm" = "CAZ","Species" = "BorFor")
dfsceB08 <- data.frame("PropCons" = 1-sceB08$V1, "MeanPropPop" = sceB08$V4, "Scenario" = "B08","Algorithm" = "CAZ","Species" = "BorFor")
curvesBorForCAZ<- rbind(dfsce86, dfsce87, dfsce88, dfsce89, dfsceB05, dfsceB06, dfsceB07, dfsceB08)

#import Forest output table with ABF
sce94 <- read.table("outputs_scenario94/scenario94.ABF_E.curves.txt")
sce95 <- read.table("outputs_scenario95/scenario95.ABF_E.curves.txt")
sce96 <- read.table("outputs_scenario96/scenario96.ABF_CE.curves.txt")
sce97 <- read.table("outputs_scenario97/scenario97.ABF_CE.curves.txt")
sceB13 <- read.table("outputs_scenarioB13/scenarioB13.ABF_E.curves.txt")
sceB14 <- read.table("outputs_scenarioB14/scenarioB14.ABF_E.curves.txt")
sceB15 <- read.table("outputs_scenarioB15/scenarioB15.ABF_CE.curves.txt")
sceB16 <- read.table("outputs_scenarioB16/scenarioB16.ABF_CE.curves.txt")

#The fourth column in each of the above tables represents the average proportion of marshbird species' populations that are conserved. The first column represnts proportion of lastscape lost (not conserved) and should be the same for both tables (standard output from Zonation). Isolate columns neede and combine both
dfsce94 <- data.frame("PropCons" = 1-sce94$V1, "MeanPropPop" = sce94$V4, "Scenario" = "94", "Algorithm" = "ABF","Species" = "BorFor")
dfsce95 <- data.frame("PropCons" = 1-sce95$V1, "MeanPropPop" = sce95$V4, "Scenario" = "95","Algorithm" = "ABF","Species" = "BorFor")
dfsce96 <- data.frame("PropCons" = 1-sce96$V1, "MeanPropPop" = sce96$V4, "Scenario" = "96","Algorithm" = "ABF","Species" = "BorFor")
dfsce97 <- data.frame("PropCons" = 1-sce97$V1, "MeanPropPop" = sce97$V4, "Scenario" = "97","Algorithm" = "ABF","Species" = "BorFor")
dfsceB13 <- data.frame("PropCons" = 1-sceB13$V1, "MeanPropPop" = sceB13$V4, "Scenario" = "B13","Algorithm" = "ABF","Species" = "BorFor")
dfsceB14 <- data.frame("PropCons" = 1-sceB14$V1, "MeanPropPop" = sceB14$V4, "Scenario" = "B14","Algorithm" = "ABF","Species" = "BorFor")
dfsceB15 <- data.frame("PropCons" = 1-sceB15$V1, "MeanPropPop" = sceB15$V4, "Scenario" = "B15","Algorithm" = "ABF","Species" = "BorFor")
dfsceB16 <- data.frame("PropCons" = 1-sceB16$V1, "MeanPropPop" = sceB16$V4, "Scenario" = "B16","Algorithm" = "ABF","Species" = "BorFor")
curvesBorForABF<- rbind(dfsce94, dfsce95, dfsce96, dfsce97, dfsceB13, dfsceB14, dfsceB15, dfsceB16)

##Wetland species curves
setwd("C:/Users/tdochert/Google Drive/Projects/Experimentation Works/Zonation/Outputs_final/Outputs_Wet")

#import Forest output table with CAZ
sceW01 <- read.table("outputs_scenarioW04/scenarioW04.CAZ_E.curves.txt")
sceW02 <- read.table("outputs_scenarioW05/scenarioW05.CAZ_E.curves.txt")
sceW03 <- read.table("outputs_scenarioW06/scenarioW06.CAZ_CE.curves.txt")
sceW04 <- read.table("outputs_scenarioW07/scenarioW07.CAZ_CE.curves.txt")
sceW05 <- read.table("outputs_scenarioW05/scenarioW05.CAZ_E.curves.txt")
sceW06 <- read.table("outputs_scenarioW06/scenarioW06.CAZ_CE.curves.txt")
sceW07 <- read.table("NewADMU/outputs_scenarioW07/scenarioW07.CAZ_CE.curves.txt")
sceW08 <- read.table("NewADMU/outputs_scenarioW08/scenarioW08.CAZ_CE.curves.txt")

#The fourth column in each of the above tables represents the average proportion of marshbird species' populations that are conserved. The first column represnts proportion of lastscape lost (not conserved) and should be the same for both tables (standard output from Zonation). Isolate columns neede and combine both
dfsceW01 <- data.frame("PropCons" = 1-sceW01$V1, "MeanPropPop" = sceW01$V4, "Scenario" = "W01", "Algorithm" = "CAZ","Species" = "Wetland")
dfsceW02 <- data.frame("PropCons" = 1-sceW02$V1, "MeanPropPop" = sceW02$V4, "Scenario" = "W02","Algorithm" = "CAZ","Species" = "Wetland")
dfsceW03 <- data.frame("PropCons" = 1-sceW03$V1, "MeanPropPop" = sceW03$V4, "Scenario" = "W03","Algorithm" = "CAZ","Species" = "Wetland")
dfsceW04 <- data.frame("PropCons" = 1-sceW04$V1, "MeanPropPop" = sceW04$V4, "Scenario" = "W04","Algorithm" = "CAZ","Species" = "Wetland")
dfsceW05 <- data.frame("PropCons" = 1-sceW05$V1, "MeanPropPop" = sceW05$V4, "Scenario" = "W05","Algorithm" = "CAZ","Species" = "Wetland")
dfsceW06 <- data.frame("PropCons" = 1-sceW06$V1, "MeanPropPop" = sceW06$V4, "Scenario" = "W06","Algorithm" = "CAZ","Species" = "Wetland")
dfsceW07 <- data.frame("PropCons" = 1-sceW07$V1, "MeanPropPop" = sceW07$V4, "Scenario" = "W07","Algorithm" = "CAZ","Species" = "Wetland")
dfsceW08 <- data.frame("PropCons" = 1-sceW08$V1, "MeanPropPop" = sceW08$V4, "Scenario" = "W08","Algorithm" = "CAZ","Species" = "Wetland")
curvesWetCAZ<- rbind(dfsceW01, dfsceW02, dfsceW03, dfsceW04, dfsceW05, dfsceW06, dfsceW07, dfsceW08)

#import Forest output table with ABF
sceW09 <- read.table("outputs_scenarioW12/scenarioW12.ABF_E.curves.txt")
sceW10 <- read.table("outputs_scenarioW13/scenarioW13.ABF_E.curves.txt")
sceW11 <- read.table("outputs_scenarioW14/scenarioW14.ABF_CE.curves.txt")
sceW12 <- read.table("outputs_scenarioW15/scenarioW15.ABF_CE.curves.txt")
sceW13 <- read.table("NewADMU/outputs_scenarioW13/scenarioW13.ABF_E.curves.txt")
sceW14 <- read.table("NewADMU/outputs_scenarioW14/scenarioW14.ABF_E.curves.txt")
sceW15 <- read.table("NewADMU/outputs_scenarioW15/scenarioW15.ABF_CE.curves.txt")
sceW16 <- read.table("NewADMU/outputs_scenarioW16/scenarioW16.ABF_CE.curves.txt")

#The fourth column in each of the above tables represents the average proportion of marshbird species' populations that are conserved. The first column represnts proportion of lastscape lost (not conserved) and should be the same for both tables (standard output from Zonation). Isolate columns neede and combine both
dfsceW09 <- data.frame("PropCons" = 1-sceW09$V1, "MeanPropPop" = sceW09$V4, "Scenario" = "W09","Algorithm" = "ABF","Species" = "Wetland")
dfsceW10 <- data.frame("PropCons" = 1-sceW10$V1, "MeanPropPop" = sceW10$V4, "Scenario" = "W10","Algorithm" = "ABF","Species" = "Wetland")
dfsceW11 <- data.frame("PropCons" = 1-sceW11$V1, "MeanPropPop" = sceW11$V4, "Scenario" = "W11","Algorithm" = "ABF","Species" = "Wetland")
dfsceW12 <- data.frame("PropCons" = 1-sceW12$V1, "MeanPropPop" = sceW12$V4, "Scenario" = "W12", "Algorithm" = "ABF","Species" = "Wetland")
dfsceW13 <- data.frame("PropCons" = 1-sceW13$V1, "MeanPropPop" = sceW13$V4, "Scenario" = "W13","Algorithm" = "ABF","Species" = "Wetland")
dfsceW14 <- data.frame("PropCons" = 1-sceW14$V1, "MeanPropPop" = sceW14$V4, "Scenario" = "W14","Algorithm" = "ABF","Species" = "Wetland")
dfsceW15 <- data.frame("PropCons" = 1-sceW15$V1, "MeanPropPop" = sceW15$V4, "Scenario" = "W15","Algorithm" = "ABF","Species" = "Wetland")
dfsceW16 <- data.frame("PropCons" = 1-sceW16$V1, "MeanPropPop" = sceW16$V4, "Scenario" = "W16","Algorithm" = "ABF","Species" = "Wetland")
#dfsceW17 <- data.frame("PropCons" = 1-sceW17$V1, "MeanPropPop" = sceW17$V4, "Scenario" = "W17","Algorithm" = "ABF","Species" = "Wetland")
#dfsceW18 <- data.frame("PropCons" = 1-sceW18$V1, "MeanPropPop" = sceW18$V4, "Scenario" = "W18","Algorithm" = "ABF","Species" = "Wetland")
#dfsceW19 <- data.frame("PropCons" = 1-sceW19$V1, "MeanPropPop" = sceW19$V4, "Scenario" = "W19","Algorithm" = "ABF","Species" = "Wetland")
curvesWetABF<- rbind(dfsceW09, dfsceW10, dfsceW11, dfsceW12, dfsceW13, dfsceW14, dfsceW15, dfsceW16)


#curvesAll<- rbind(curvesAllABF,curvesAllCAZ, curvesForCAZ, curvesForABF, curvesBorForCAZ,curvesBorForABF, curvesWetCAZ, curvesWetABF)
curvesAll<- rbind(curvesAllABF,curvesAllCAZ, curvesBorForCAZ,curvesBorForABF, curvesWetCAZ, curvesWetABF)

curvesDistCAZ <- rbind(dfsce22, dfsce30, dfsce86, dfsce88, dfsceW01, dfsceW03)
curvesDistABF <- rbind(dfsce26, dfsce34, dfsce94, dfsce96, dfsceW09, dfsceW11)

curve_p1 = ggplot(curvesAll, aes(x = PropCons, y = MeanPropPop, group=Scenario)) + 
  geom_vline(xintercept=0.25, linetype="dashed", color = "black", size=1) +
  geom_vline(xintercept=0.44, linetype="dotted", color = "black", size=1) +
  geom_line(aes(color = Species, linetype = Algorithm), lwd=1) + 
  scale_color_manual(values = c("black", "#D55E00","#F0E442")) +
  scale_linetype_manual(values = c("solid", "dashed"))+
  labs(x='Proportion of landscape conserved', y='Proportion of population conserved (mean)')+
  theme_classic()+
  theme(text = element_text(size=24), legend.position = "none" )

print(curve_p1)


curve_p2 = ggplot(curvesDistCAZ, aes(x = PropCons, y = MeanPropPop, group=Scenario)) + 
  geom_vline(xintercept=0.17, linetype="dashed", color = "black", size=1) + 
  geom_vline(xintercept=0.25, linetype="dashed", color = "black", size=1) +
  geom_vline(xintercept=0.44, linetype="dotted", color = "black", size=1) +
  geom_line(aes(color = Species, linetype = Algorithm), lwd=2) + 
  scale_color_manual(values = c("black", "#F0E442","#0072B2", "#D55E00")) +
  scale_linetype_manual(values = c("dotted"))+
  labs(x='Proportion landscape conserved', y='Proportion of population conserved (mean)')+
  theme_classic()+
  theme(text = element_text(size=24), legend.position = "none" )
print(curve_p2)

curve_p3 = ggplot(curvesDistABF, aes(x = PropCons, y = MeanPropPop, group=Scenario)) + 
  geom_vline(xintercept=0.17, linetype="dashed", color = "black", size=1) + 
  geom_vline(xintercept=0.25, linetype="dashed", color = "black", size=1) +
  geom_vline(xintercept=0.44, linetype="dotted", color = "black", size=1) +
  geom_line(aes(color = Species, linetype = Algorithm), lwd=1) + 
  scale_color_manual(values = c("black", "#F0E442","#0072B2", "#D55E00")) +
  scale_linetype_manual(values = c("solid"))+
  labs(x='Proportion landscape conserved', y='Proportion of population conserved (mean)')+ 
  theme_classic()+
  theme(text = element_text(size=24), legend.position = "none" )
print(curve_p3)

library(patchwork)
curve_p1 | curve_p2 +  curve_p3 + plot_layout(ncol=2,widths=c(2,1))
###example figure of Disturbance plot
dfsce32b <- data.frame("PropLost" = sce32$V1, "MeanPropPop" = sce32$V4, "Scenario" = "32","Algorithm" = "CAZ","Species" = "All")
p = ggplot(dfsce32b, aes(x = PropLost, y = MeanPropPop, group=Scenario)) + 
  geom_line(aes(), lwd=1) +
  labs(x='Proportion landscape lost', y='Proportion of population conserved (mean)')+ 
  theme_classic()+ theme(text = element_text(size=20), legend.title = element_blank() )
print(p)

















#Plot the results

theme_opts <- list(theme(axis.text.x=element_text(angle=45, hjust=1),
                         panel.grid.major = element_blank(),
                         panel.grid.minor = element_blank(),
                         panel.background = element_blank(),
                         axis.line = element_line(colour = "black"),
                         axis.text=element_text(size=16),
                         axis.title=element_text(size=18),
                         legend.position = c(0.9, 0.65),
                         legend.text = element_text(size = 16),
                         legend.title = element_text(size = 18),
                         legend.key.size = unit(0.75, "cm"),
                         legend.key.width = unit(0.75, "cm"),
                         legend.background = element_rect(colour = "black",size = 1),
                         legend.box.margin = margin(0.5,0.5,0.5,0.5),
                         legend.spacing.y = unit(0, "pt")))
library(ggplot2)
setwd("C:/Users/robinsonba/Documents/Projects/Priority Areas Analysis/Data/Results/Zonation/EfficiencyPlots")
tiff("MB_ABF-CAZ.tiff", width = 8, height = 8, units = 'in', res = 600)
ggplot(data = data, aes(x = PropCons, y = MeanPropPop, colour = algorithm)) +
  geom_line() +
  scale_y_continuous(limits = c(0,1), expand = c(0, 0),
                     breaks = seq(0,1,0.2)) +
  scale_x_continuous(limits = c(0,1), expand = c(0, 0),
                     breaks = seq(0,1,0.2)) +
  scale_color_discrete(labels = c("Diversity", "Core Area")) +
  labs(x = "Proportion of landscape conserved", y = "Proportion of population conserved (mean)") +
  geom_vline(xintercept = 0.2, linetype = "dashed") +
  theme_opts
dev.off()

#repeat for all birds
setwd("C:/Users/robinsonba/Documents/Projects/Priority Areas Analysis/Data/Zonation/Scenarios2.0/PHJV_PriorAreas")
#import allbirds output table with ABF
abA <- read.table("5_Allbirds/5_Allbirds_out/5_Allbirds.ABF_M.curves.txt")
#import allbirds output table with CAZ
abC <- read.table("5_Allbirds_CAZ/5_Allbirds_CAZ_out/5_Allbirds_CAZ.CAZ_M.curves.txt")

#The fourth column in each of the above tables represents the average proportion of marshbird species' populations that are conserved. The first column represnts proportion of lastscape lost (not conserved) and should be the same for both tables (standard output from Zonation). Isolate columns neede and combine both
data <- data.frame("PropCons" = 1-abA$V1, "MeanPropPop" = abA$V4)
#these are data from ABF, so indicate this in a column
data$algorithm <- "ABF"
#repeat for CAZ and rbind
temp <- data.frame("PropCons" = 1-abC$V1, "MeanPropPop" = abC$V4)
temp$algorithm <- "CAZ"
data <- rbind(data,temp)
rm(temp)

#Plot the results

theme_opts <- list(theme(axis.text.x=element_text(angle=45, hjust=1),
                         panel.grid.major = element_blank(),
                         panel.grid.minor = element_blank(),
                         panel.background = element_blank(),
                         axis.line = element_line(colour = "black"),
                         axis.text=element_text(size=16),
                         axis.title=element_text(size=18),
                         legend.position = c(0.9, 0.65),
                         legend.text = element_text(size = 16),
                         legend.title = element_text(size = 18),
                         legend.key.size = unit(0.75, "cm"),
                         legend.key.width = unit(0.75, "cm"),
                         legend.background = element_rect(colour = "black",size = 1),
                         legend.box.margin = margin(0.5,0.5,0.5,0.5),
                         legend.spacing.y = unit(0, "pt")))
library(ggplot2)
setwd("C:/Users/robinsonba/Documents/Projects/Priority Areas Analysis/Data/Results/Zonation/EfficiencyPlots")
tiff("AB_ABF-CAZ.tiff", width = 8, height = 8, units = 'in', res = 600)
ggplot(data = data, aes(x = PropCons, y = MeanPropPop, colour = algorithm)) +
  geom_line() +
  scale_y_continuous(limits = c(0,1), expand = c(0, 0),
                     breaks = seq(0,1,0.2)) +
  scale_x_continuous(limits = c(0,1), expand = c(0, 0),
                     breaks = seq(0,1,0.2)) +
  scale_color_discrete(labels = c("Diversity", "Core Area")) +
  labs(x = "Proportion of landscape conserved", y = "Proportion of population conserved (mean)") +
  geom_vline(xintercept = 0.2, linetype = "dashed") +
  theme_opts
dev.off()
```



#Diana's code
#Open libraries for packages used
library(raster)
library(rgdal)
require(graphics)
library(maptools)
library(sp)
library(tools)

bluegreen.colors <- colorRampPalette(c("#FFFACD", "lemonchiffon","#FFF68F", "khaki1","#ADFF2F", "greenyellow", "#00CD00", "green3", "#48D1CC", "mediumturquoise", "#007FFF", "blue"), space="Lab")
breaks <- c(0.0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1.0)

provstate <- readShapeSpatial("I:/GIS/basemaps/province_state_line.shp")
bcr <- readShapeSpatial("I:/BAM/BAMAnalyses/ZonesOfInterest/GKMIGeodatabase_NCR_EC_15M_BCR_2011_CAN_LCC.shp")
speclist <- read.csv("I:/BAM/BAMAnalyses/ZonesOfInterest/SpeciesListZOI.csv")
studyarea <- raster("I:/BAM/BAMAnalyses/ZonesOfInterest/ZonationInputs/BAMContract/studyarea.tif")
zoi <- "I:/BAM/BAMAnalyses/ZonesOfInterest/ZonationInputs/BAMContract/"
setwd(zoi)
scenarios <- read.csv("I:/BAM/BAMAnalyses/ZonesOfInterest/scenarios.csv")
admu <- c(3,4,7,8,11,12,15,16,19,20,23,24,27,28,31,32,35,36,39,40,43,44,47,48,51,52,55,56,59,60,63,64)

pdf(file="I:/BAM/BAMAnalyses/ZonesOfInterest/ZonationInputs/BAMContract/curves_species_bcr.pdf", height=4, width=4)	
dir <- paste("outputs_scenario1/",sep="")
file <- list.files(dir,pattern="curves.txt$")
curve <- read.table(paste(dir,file,sep=""))
plot(curve$V1, 1-curve$V5, col=1,type="l",lwd="3", xlab="Proportion of Study Area", ylab="Proportion of Species")
abline(v=0.5)
for (i in 2:64) {
  dir <- paste("outputs_scenario",as.character(i),"/",sep="")
  file <- list.files(dir,pattern="curves.txt$")
  curve <- read.table(paste(dir,file,sep=""))
  lines(curve$V1, 1-curve$V5, col=i)
}
dev.off()

efficiency <- data.frame(Scenario = 1:64, Eff50 = 0, Eff30 = 0, Eff10 = 0, Eff5 = 0)
for (i in 1:64) {
  dir <- paste("outputs_scenario",as.character(i),"/",sep="")
  file <- list.files(dir,pattern="curves.txt$")
  curve <- read.table(paste(dir,file,sep=""))
  efficiency[i,2] <- curve[502,5]
  efficiency[i,3] <- curve[701,5]
  efficiency[i,4] <- curve[901,5]
  efficiency[i,5] <- curve[950,5]
}
write.csv(efficiency,file="I:/BAM/BAMAnalyses/ZonesOfInterest/ZonationInputs/BAMContract/efficiency.csv")

#50% protection
species <- data.frame(matrix(nrow=64, ncol=64)) 
species[,1] <- 1:64
names(species)[1] <- "scenario"
names(species)[2:64] <- as.character(speclist[,1])
for (i in 1:64) {
  dir <- paste("outputs_scenario",as.character(i),"/",sep="")
  file <- list.files(dir,pattern="curves.txt$")
  curve <- read.table(paste(dir,file,sep=""))
  c50 <- curve[502,8:70]
  c50t <- t(c50)
  species[i,2:64] <- c50
}
write.csv(species,file="I:/BAM/BAMAnalyses/ZonesOfInterest/ZonationInputs/BAMContract/species_efficiency50.csv")
