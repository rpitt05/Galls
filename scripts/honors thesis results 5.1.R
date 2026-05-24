#Honors thesis results 5.1
#Rachel Pitt
#5/3/26


#Packages
library(tidyverse)
library(vegan)
library(indicspecies)

data<-read.csv("final_datasheet_v3.csv")%>%
  select(-X,-other_unite_id,-unite_accession,-species_unite,-perc_id,-align_length,-bitscore,-read_type,-tree_inat)%>% #Don't need this metadata
  distinct(isolation_id,species_id, .keep_all=TRUE)%>% #Keep distinct
  filter(species_id!="unknown_singleton"& species_id!="unkown_singleton")%>%
  mutate(age=as.factor(age),
         tree=as.factor(tree),
         log=as.factor(log))


#SPECIES LEVEL-----------------
#Gall body vs Kapello (just tree)
#Convert to presence absence
datsp1<-data%>% 
  filter(data=="tree")%>% #Subset to tree data
  filter(!is.na(species_id) & species_id!="")%>% #Omit NAs and blanks
  filter(substrate!="galled_leaf"&substrate!="healthy_leaf")%>% #No leaves
  mutate(presence=1)%>% #Presence
  pivot_wider(
    id_cols=c(isolation_id, substrate,group,tree,lat,lon,age),
    names_from=species_id,
    values_from=presence,
    values_fill=0 #Absence
  )

#MAT 1
matsp1<-datsp1%>% #Distance matrix without metadata
  select(-substrate,-isolation_id,-group,-tree,-lat,-lon,-age)%>%
  vegdist(method = "jaccard", binary = TRUE) #Jaccard and pres/abs

#PCOA 1
pcoasp1<-cmdscale(matsp1,eig=TRUE,k=2)

#Combine PCs with metadata 1
pcoa_scoressp1<-datsp1%>% 
  mutate(PC1=pcoasp1$points[,1],
         PC2=pcoasp1$points[,2])

#Get eigenvalues
eig<-pcoasp1$eig

#Make sure not negative
eig<-eig[eig>0]

#Variation explained
var_explained<-eig/sum(eig)

#Into percent for axes
pc1_var<-round(100*var_explained[1],1)
pc2_var<-round(100*var_explained[2],1)

#Visualize PCOA 1
ggplot(pcoa_scoressp1,aes(PC1,PC2,color=substrate))+geom_point()+
  theme_classic()+labs(
                       x = paste0("Species PC1 (", pc1_var, "%)"),
                       y = paste0("Species PC2 (", pc2_var, "%)"))




#GENUS LEVEL---------------------
#Gall body vs Kapello (just tree)
#Convert to presence absence
datgen1<-data%>% 
  filter(data=="tree")%>% #Subset to tree data
  filter(!is.na(genus) & genus!="")%>% #Omit NAs and blanks
  filter(substrate!="galled_leaf"&substrate!="healthy_leaf")%>% #No leaves
  distinct(isolation_id,genus, .keep_all=TRUE)%>% 
  mutate(presence=1)%>% #Presence
  pivot_wider(
    id_cols=c(isolation_id, substrate,group,tree,lat,lon,age),
    names_from=genus,
    values_from=presence,
    values_fill=0 #Absence
  )

#MAT 1
matgen1<-datgen1%>% #Distance matrix without metadata
  select(-substrate,-isolation_id,-group,-tree,-lat,-lon,-age)%>%
  vegdist(method = "jaccard", binary = TRUE) #Jaccard and pres/abs

#PCOA 1
pcoagen1<-cmdscale(matgen1,eig=TRUE,k=2)

#Combine PCs with metadata 1
pcoa_scoresgen1<-datgen1%>% 
  mutate(PC1=pcoagen1$points[,1],
         PC2=pcoagen1$points[,2])

#Get eigenvalues
eig<-pcoagen1$eig

#Make sure not negative
eig<-eig[eig>0]

#Variation explained
var_explained<-eig/sum(eig)

#Into percent for axes
pc1_var<-round(100*var_explained[1],1)
pc2_var<-round(100*var_explained[2],1)

#Visualize PCOA 1
ggplot(pcoa_scoresgen1,aes(PC1,PC2,color=substrate))+geom_point()+
  theme_classic()+labs(
    x = paste0("Genus PC1 (", pc1_var, "%)"),
    y = paste0("Genus PC2 (", pc2_var, "%)"))


#FAMILY LEVEL-----------------
#Gall body vs Kapello (just tree)
#Convert to presence absence
datfam1<-data%>% 
  filter(data=="tree")%>% #Subset to tree data
  filter(!is.na(family) & family!="")%>% #Omit NAs and blanks
  filter(substrate!="galled_leaf"&substrate!="healthy_leaf")%>% #No leaves
  distinct(isolation_id,family, .keep_all=TRUE)%>% 
  mutate(presence=1)%>% #Presence
  pivot_wider(
    id_cols=c(isolation_id, substrate,group,tree,lat,lon,age),
    names_from=family,
    values_from=presence,
    values_fill=0 #Absence
  )

#MAT 1
matfam1<-datfam1%>% #Distance matrix without metadata
  select(-substrate,-isolation_id,-group,-tree,-lat,-lon,-age)%>%
  vegdist(method = "jaccard", binary = TRUE) #Jaccard and pres/abs

#PCOA 1
pcoafam1<-cmdscale(matfam1,eig=TRUE,k=2)

#Combine PCs with metadata 1
pcoa_scoresfam1<-datfam1%>% 
  mutate(PC1=pcoafam1$points[,1],
         PC2=pcoafam1$points[,2])

#Get eifamvalues
eig<-pcoafam1$eig

#Make sure not negative
eig<-eig[eig>0]

#Variation explained
var_explained<-eig/sum(eig)

#Into percent for axes
pc1_var<-round(100*var_explained[1],1)
pc2_var<-round(100*var_explained[2],1)

#Visualize PCOA 1
ggplot(pcoa_scoresfam1,aes(PC1,PC2,color=substrate))+geom_point()+
  theme_classic()+labs(
    x = paste0("Family PC1 (", pc1_var, "%)"),
    y = paste0("Family PC2 (", pc2_var, "%)"))




#SPECIES DRIVING AXES-----------------
species_mat1 <- datsp1 %>%
  select(-isolation_id, -substrate, -group, -tree, -lat, -lon, -age)

PC1correlations <- apply(species_mat1, 2, function(x) cor(x, pcoa_scoressp1$PC1))
PC2correlations <- apply(species_mat1, 2, function(x) cor(x, pcoa_scoressp1$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#GENERA DRIVING AXES--------------
genus_mat1 <- datgen1 %>%
  select(-isolation_id, -substrate, -group, -tree, -lat, -lon, -age)

PC1correlations <- apply(genus_mat1, 2, function(x) cor(x, pcoa_scoresgen1$PC1))
PC2correlations <- apply(genus_mat1, 2, function(x) cor(x, pcoa_scoresgen1$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#FAMILIES DRIVING AXES---------------
family_mat1 <- datfam1 %>%
  select(-isolation_id, -substrate, -group, -tree, -lat, -lon, -age)

PC1correlations <- apply(family_mat1, 2, function(x) cor(x, pcoa_scoresfam1$PC1))
PC2correlations <- apply(family_mat1, 2, function(x) cor(x, pcoa_scoresfam1$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#PERMANOVAS-------------------

#SPECIES-----------
adonis2(matsp1 ~ substrate + tree + group, 
        data = datsp1, 
        by = "terms")

bd <- betadisper(matsp1, datsp1$substrate)
anova(bd)
boxplot(bd)
bd_tree <- betadisper(matsp1, datsp1$tree)
anova(bd_tree)
boxplot(bd_tree)

#GENUS-------------
adonis2(matgen1 ~ substrate + tree + group, 
        data = datgen1, 
        by = "terms")

bd <- betadisper(matgen1, datgen1$substrate)
anova(bd)
boxplot(bd)
bd_tree <- betadisper(matgen1, datgen1$tree)
anova(bd_tree)


#FAMILY----------
adonis2(matfam1 ~ substrate + tree + group, 
        data = datfam1, 
        by = "terms")

bd <- betadisper(matfam1, datfam1$substrate)
anova(bd)
boxplot(bd)
bd_tree <- betadisper(matfam1, datfam1$tree)
anova(bd_tree)



#INDICATOR SPECIES ANALYSIS---------------
#SPECIES-----------
matsp1 <- datsp1 %>%
  select(-isolation_id, -substrate,-tree,-group,-lat,-lon,-age)

group <- datsp1$substrate

ind_tree <- multipatt(matsp1, group, func = "IndVal.g", control = how(nperm = 999))
summary(ind_tree)



#GENUS-----------
matgen1 <- datgen1 %>%
  select(-isolation_id, -substrate,-tree,-group,-lat,-lon,-age)

group <- datgen1$substrate

ind_tree <- multipatt(matgen1, group, func = "IndVal.g", control = how(nperm = 999))
summary(ind_tree)


#FAMILY--------
matfam1 <- datfam1 %>%
  select(-isolation_id, -substrate,-tree,-group,-lat,-lon,-age)

group <- datfam1$substrate

ind_tree <- multipatt(matfam1, group, func = "IndVal.g", control = how(nperm = 999))
summary(ind_tree)






