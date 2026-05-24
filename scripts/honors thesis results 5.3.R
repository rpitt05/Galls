#Honors thesis results 5.3
#Rachel Pitt
#5/3/26


#Packages
library(tidyverse)
library(vegan)

data<-read.csv("final_datasheet_v3.csv")%>%
  select(-X,-other_unite_id,-unite_accession,-species_unite,-perc_id,-align_length,-bitscore,-read_type,-tree_inat)%>% #Don't need this metadata
  distinct(isolation_id,species_id, .keep_all=TRUE)%>% #Keep distinct
  filter(species_id!="unknown_singleton"& species_id!="unkown_singleton")%>%
  mutate(age=as.factor(age),
         tree=as.factor(tree),
         log=as.factor(log))

#SPECIES LEVEL-------------------------
#Jaccard between tree fungi/ground fungi (Just gall bodies)  3
datsp3<-data%>% #Create presence absence matrix
  filter(!is.na(species_id) &species_id!="")%>% #Filter missing
  filter(substrate=="gall_body")%>% #Filter out substrates
  mutate(presence=1)%>% #present
  pivot_wider(
    id_cols = c(gall_id, substrate,tree,lat,lon,age,log,location,status,group,data),
    names_from=species_id,
    values_from=presence,
    values_fill=0 #absent
  )

#Distance  matrix 3
matsp3<-datsp3%>%
  select(-substrate,-gall_id,-location,-status,-tree,-lat,-lon,-age,-log,-group,-data)%>%
  vegdist(method = "jaccard", binary = TRUE)

#PCOA 3
pcoasp3<-cmdscale(matsp3,eig=TRUE,k=2)

#Join PCs to metadata 3
pcoa_scoressp3<-datsp3%>%
  mutate(PC1=pcoasp3$points[,1],
         PC2=pcoasp3$points[,2])
#Get eigenvalues
eig<-pcoasp3$eig

#Make sure not negative
eig<-eig[eig>0]

#Variation explained
var_explained<-eig/sum(eig)

#Into percent for axes
pc1_var<-round(100*var_explained[1],1)
pc2_var<-round(100*var_explained[2],1)

ggplot(pcoa_scoressp3,aes(PC1,PC2,color=data))+geom_point()+
  theme_classic()+labs( x = paste0("Species PC1 (", pc1_var, "%)"),
                       y = paste0("Species PC2 (", pc2_var, "%)"))





#GENUS LEVEL-----------------------
#Jaccard between tree fungi/ground fungi (Just gall bodies)  3
datgen3<-data%>% #Create presence absence matrix
  filter(!is.na(genus) &genus!="")%>% #Filter missing
  filter(substrate=="gall_body")%>% #Filter out substrates
  distinct(isolation_id,genus, .keep_all=TRUE)%>% 
  mutate(presence=1)%>% #present
  pivot_wider(
    id_cols = c(gall_id, substrate,tree,lat,lon,age,log,location,status,group,data),
    names_from=genus,
    values_from=presence,
    values_fill=0 #absent
  )

#Distance  matrix 3
matgen3<-datgen3%>%
  select(-substrate,-gall_id,-location,-status,-tree,-lat,-lon,-age,-log,-group,-data)%>%
  vegdist(method = "jaccard", binary = TRUE)

#PCOA 3
pcoagen3<-cmdscale(matgen3,eig=TRUE,k=2)

#Join PCs to metadata 3
pcoa_scoresgen3<-datgen3%>%
  mutate(PC1=pcoagen3$points[,1],
         PC2=pcoagen3$points[,2])
#Get eigenvalues
eig<-pcoagen3$eig

#Make sure not negative
eig<-eig[eig>0]

#Variation explained
var_explained<-eig/sum(eig)

#Into percent for axes
pc1_var<-round(100*var_explained[1],1)
pc2_var<-round(100*var_explained[2],1)

ggplot(pcoa_scoresgen3,aes(PC1,PC2,color=data))+geom_point()+
  theme_classic()+labs( x = paste0("Genus PC1 (", pc1_var, "%)"),
                        y = paste0("Genus PC2 (", pc2_var, "%)"))



#FAMILY LEVEL-------------------------
#Jaccard between tree fungi/ground fungi (Just gall bodies)  3
datfam3<-data%>% #Create presence absence matrix
  filter(!is.na(family) &family!="")%>% #Filter missing
  filter(substrate=="gall_body")%>% #Filter out substrates
  distinct(isolation_id,family, .keep_all=TRUE)%>% 
  mutate(presence=1)%>% #present
  pivot_wider(
    id_cols = c(gall_id, substrate,tree,lat,lon,age,log,location,status,group,data),
    names_from=family,
    values_from=presence,
    values_fill=0 #absent
  )

#Distance  matrix 3
matfam3<-datfam3%>%
  select(-substrate,-gall_id,-location,-status,-tree,-lat,-lon,-age,-log,-group,-data)%>%
  vegdist(method = "jaccard", binary = TRUE)

#PCOA 3
pcoafam3<-cmdscale(matfam3,eig=TRUE,k=2)

#Join PCs to metadata 3
pcoa_scoresfam3<-datfam3%>%
  mutate(PC1=pcoafam3$points[,1],
         PC2=pcoafam3$points[,2])
#Get eifamvalues
eig<-pcoafam3$eig

#Make sure not negative
eig<-eig[eig>0]

#Variation explained
var_explained<-eig/sum(eig)

#Into percent for axes
pc1_var<-round(100*var_explained[1],1)
pc2_var<-round(100*var_explained[2],1)

ggplot(pcoa_scoresfam3,aes(PC1,PC2,color=data))+geom_point()+
  theme_classic()+labs( x = paste0("Family PC1 (", pc1_var, "%)"),
                        y = paste0("Family PC2 (", pc2_var, "%)"))




#SPECIES DRIVING AXES-----------------
species_mat3 <- datsp3 %>%
  select(-substrate,-gall_id,-location,-status,-tree,-lat,-lon,-age,-log,-group,-data)

PC1correlations <- apply(species_mat3, 2, function(x) cor(x, pcoa_scoressp3$PC1))
PC2correlations <- apply(species_mat3, 2, function(x) cor(x, pcoa_scoressp3$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#GENERA DRIVING AXES--------------
genus_mat3 <- datgen3 %>%
  select(-substrate,-gall_id,-location,-status,-tree,-lat,-lon,-age,-log,-group,-data)

PC1correlations <- apply(genus_mat3, 2, function(x) cor(x, pcoa_scoresgen3$PC1))
PC2correlations <- apply(genus_mat3, 2, function(x) cor(x, pcoa_scoresgen3$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#FAMILIES DRIVING AXES---------------
family_mat3 <- datfam3 %>%
  select(-substrate,-gall_id,-location,-status,-tree,-lat,-lon,-age,-log,-group,-data)

PC1correlations <- apply(family_mat3, 2, function(x) cor(x, pcoa_scoresfam3$PC1))
PC2correlations <- apply(family_mat3, 2, function(x) cor(x, pcoa_scoresfam3$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]



#PERMANOVAS-------------------

#SPECIES-----------
#Examine ALL galls
adonis2(matsp3~data,
        data=datsp3,
        by="terms")

bd_loc <- betadisper(matsp3, datsp3$data)
anova(bd_loc)



#GENUS-------------
adonis2(matgen3~data,
        data=datgen3,
        by="terms")

bd_loc <- betadisper(matgen3, datgen3$data)
anova(bd_loc)

#FAMILY----------
adonis2(matfam3~data,
        data=datfam3,
        by="terms")

bd_loc <- betadisper(matfam3, datfam3$data)
anova(bd_loc)



#INDICATOR SPECIES ANALYSIS-----------

#SPECIES---------
matsp3<-datsp3 %>%
  select(-gall_id,-status,-location,-age,-substrate,-lat,-lon,-tree,-log,-group,-data)


ind_ground <- multipatt(matsp3, datsp3$data, func = "IndVal.g", control = how(nperm = 999))

summary(ind_ground)


#GENUS-----------
matgen3<-datgen3 %>%
  select(-gall_id,-status,-location,-age,-substrate,-lat,-lon,-tree,-log,-group,-data)


ind_ground <- multipatt(matgen3, datgen3$data, func = "IndVal.g", control = how(nperm = 999))

summary(ind_ground)

#FAMILY---------
matfam3<-datfam3 %>%
  select(-gall_id,-status,-location,-age,-substrate,-lat,-lon,-tree,-log,-group,-data)


ind_ground <- multipatt(matfam3, datfam3$data, func = "IndVal.g", control = how(nperm = 999))

summary(ind_ground)





