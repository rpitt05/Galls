#Honors thesis analyses- What communities are associated with clusters?
#Rachel Pitt
#4/26/26

#Packages
library(tidyverse)
library(vegan)

#All data taken from honors thesis analyses cmds two
#VISUALIZE SPECIES DRIVING CLUSTERS
#Species---------------

#Just tree
fitsp1 <- envfit(
  pcoasp1,
  datsp1 %>% select(-isolation_id, -substrate, -group, -tree_inat, -lat, -lon, -age),
  permutations = 999
)

#Plot cmds
plot(pcoa_scoressp1$PC1,pcoa_scoressp1$PC2)

#Look only at significant species driving clusters
plot(fitsp1, p.max = 0.05, col = "red")




#Just ground
fitsp2 <- envfit(
  pcoasp2,
  datsp2 %>% select(-substrate,-isolation_id,-tree_inat,-lat,-lon,-age,-log,-location,-status),
  permutations = 999
)

#Plot cmds
plot(pcoa_scoressp2$PC1,pcoa_scoressp2$PC2)

#Look only at significant species driving clusters
plot(fitsp2, p.max = 0.05, col = "red")



#All 
fitsp3 <- envfit(
  pcoasp3,
  datsp3 %>% select(-substrate,-isolation_id,-location,-status,-tree_inat,-lat,-lon,-age,-log,-group,-data),
  permutations = 999
)

#Plot cmds
plot(pcoa_scoressp3$PC1,pcoa_scoressp3$PC2)

#Look only at significant species driving clusters
plot(fitsp3, p.max = 0.05, col = "red")







#GENUS----------------------------
#Just tree
fitgen1 <- envfit(
  pcoagen1,
  datgen1 %>% select(-isolation_id, -substrate, -group, -tree_inat, -lat, -lon, -age),
  permutations = 999
)

#Plot cmds
plot(pcoa_scoresgen1$PC1,pcoa_scoresgen1$PC2)

#Look only at significant species driving clusters
plot(fitgen1, p.max = 0.05, col = "red")




#Just ground
fitgen2 <- envfit(
  pcoagen2,
  datgen2 %>% select(-substrate,-isolation_id,-tree_inat,-lat,-lon,-age,-log,-location,-status),
  permutations = 999
)

#Plot cmds
plot(pcoa_scoresgen2$PC1,pcoa_scoresgen2$PC2)

#Look only at significant species driving clusters
plot(fitgen2, p.max = 0.05, col = "red")



#All 
fitgen3 <- envfit(
  pcoagen3,
  datgen3 %>% select(-substrate,-isolation_id,-location,-status,-tree_inat,-lat,-lon,-age,-log,-group,-data),
  permutations = 999
)

#Plot cmds
plot(pcoa_scoresgen3$PC1,pcoa_scoresgen3$PC2)

#Look only at significant species driving clusters
plot(fitgen3, p.max = 0.05, col = "red")



#FAMILY------------------------
#Just tree
fitfam1 <- envfit(
  pcoafam1,
  datfam1 %>% select(-isolation_id, -substrate, -group, -tree_inat, -lat, -lon, -age),
  permutations = 999
)

#Plot cmds
plot(pcoa_scoresfam1$PC1,pcoa_scoresfam1$PC2)

#Look only at significant species driving clusters
plot(fitfam1, p.max = 0.05, col = "red")




#Just ground
fitfam2 <- envfit(
  pcoafam2,
  datfam2 %>% select(-substrate,-isolation_id,-tree_inat,-lat,-lon,-age,-log,-location,-status),
  permutations = 999
)

#Plot cmds
plot(pcoa_scoresfam2$PC1,pcoa_scoresfam2$PC2)

#Look only at significant species driving clusters
plot(fitfam2, p.max = 0.05, col = "red")



#All 
fitfam3 <- envfit(
  pcoafam3,
  datfam3 %>% select(-substrate,-isolation_id,-location,-status,-tree_inat,-lat,-lon,-age,-log,-group,-data),
  permutations = 999
)

#Plot cmds
plot(pcoa_scoresfam3$PC1,pcoa_scoresfam3$PC2)

#Look only at significant species driving clusters
plot(fitfam3, p.max = 0.05, col = "red")




