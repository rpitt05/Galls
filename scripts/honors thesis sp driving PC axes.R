#Honors thesis anlyses what species driving PC axes?
#Rachel Pitt
#4/26/26


#Data taken from honors thesis cmds TWO.R

library(tidyverse)
library(vegan)

#Species level just tree
species_mat1 <- datsp1 %>%
  select(-isolation_id, -substrate, -group, -tree, -lat, -lon, -age)

PC1correlations <- apply(species_mat1, 2, function(x) cor(x, pcoa_scoressp1$PC1))
PC2correlations <- apply(species_mat1, 2, function(x) cor(x, pcoa_scoressp1$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#Species level just ground
species_mat2 <- datsp2 %>%
  select(-substrate,-gall_id,-tree_inat,-lat,-lon,-age,-log,-location,-status)

PC1correlations <- apply(species_mat2, 2, function(x) cor(x, pcoa_scoressp2$PC1))
PC2correlations <- apply(species_mat2, 2, function(x) cor(x, pcoa_scoressp2$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#Species level all galls
species_mat3 <- datsp3 %>%
  select(-substrate,-gall_id,-location,-status,-tree_inat,-lat,-lon,-age,-log,-group,-data)

PC1correlations <- apply(species_mat3, 2, function(x) cor(x, pcoa_scoressp3$PC1))
PC2correlations <- apply(species_mat3, 2, function(x) cor(x, pcoa_scoressp3$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]



#GENUS------------------
#genus level just tree
genus_mat1 <- datgen1 %>%
  select(-isolation_id, -substrate, -group, -tree_inat, -lat, -lon, -age)

PC1correlations <- apply(genus_mat1, 2, function(x) cor(x, pcoa_scoresgen1$PC1))
PC2correlations <- apply(genus_mat1, 2, function(x) cor(x, pcoa_scoresgen1$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#Genus level just ground
genus_mat2 <- datgen2 %>%
  select(-substrate,-isolation_id,-tree_inat,-lat,-lon,-age,-log,-location,-status)

PC1correlations <- apply(genus_mat2, 2, function(x) cor(x, pcoa_scoresgen2$PC1))
PC2correlations <- apply(genus_mat2, 2, function(x) cor(x, pcoa_scoresgen2$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#Genus level all galls
genus_mat3 <- datgen3 %>%
  select(-substrate,-isolation_id,-location,-status,-tree_inat,-lat,-lon,-age,-log,-group,-data)

PC1correlations <- apply(genus_mat3, 2, function(x) cor(x, pcoa_scoresgen3$PC1))
PC2correlations <- apply(genus_mat3, 2, function(x) cor(x, pcoa_scoresgen3$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#FAMILY-----------------------------
#Family level just tree
family_mat1 <- datfam1 %>%
  select(-isolation_id, -substrate, -group, -tree_inat, -lat, -lon, -age)

PC1correlations <- apply(family_mat1, 2, function(x) cor(x, pcoa_scoresfam1$PC1))
PC2correlations <- apply(family_mat1, 2, function(x) cor(x, pcoa_scoresfam1$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#Species level just ground
family_mat2 <- datfam2 %>%
  select(-substrate,-isolation_id,-tree_inat,-lat,-lon,-age,-log,-location,-status)

PC1correlations <- apply(family_mat2, 2, function(x) cor(x, pcoa_scoresfam2$PC1))
PC2correlations <- apply(family_mat2, 2, function(x) cor(x, pcoa_scoresfam2$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#Species level all galls
family_mat3 <- datfam3 %>%
  select(-substrate,-isolation_id,-location,-status,-tree_inat,-lat,-lon,-age,-log,-group,-data)

PC1correlations <- apply(family_mat3, 2, function(x) cor(x, pcoa_scoresfam3$PC1))
PC2correlations <- apply(family_mat3, 2, function(x) cor(x, pcoa_scoresfam3$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]





#Species frequency per substrate
datsp1 %>%
  group_by(substrate) %>%
  summarise(across(where(is.numeric), mean)) %>%
  pivot_longer(-substrate) %>%
  arrange(desc(value))
view(datsp1)
