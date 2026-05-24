#Honors thesis results 5.2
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

#Jaccard for galls found on ground
#Create presence absence matrix
datsp2<-data%>%
  filter(data=="ground")%>% #Filter to only ground data
  filter(!is.na(species_id) &species_id!="")%>% #Get rid of missing data
  filter(substrate!="seed" & substrate!="larvae" & substrate!="adult" & substrate!="uknown")%>% #get rid of seeds, larvae, and adults
  mutate(presence=1)%>% #Present
  pivot_wider(
    id_cols = c(gall_id, substrate,lat,tree,lon,age,log,location,status),
    names_from=species_id,
    values_from=presence,
    values_fill=0 )#absence

#Distance matrix 2
matsp2<-datsp2%>% #Distance matrix without metadata
  select(-substrate,-gall_id,-tree,-lat,-lon,-age,-log,-location,-status)%>%
  vegdist(method = "jaccard", binary = TRUE) #Jaccard and pres/abs

#PCOA 2
pcoasp2<-cmdscale(matsp2,eig=TRUE,k=2)

#Combine PCs with meta data 2
pcoa_scoressp2<-datsp2%>%
  mutate(PC1=pcoasp2$points[,1],
         PC2=pcoasp2$points[,2])
#Get eigenvalues
eig<-pcoasp2$eig

#Make sure not negative
eig<-eig[eig>0]

#Variation explained
var_explained<-eig/sum(eig)

#Into percent for axes
pc1_var<-round(100*var_explained[1],1)
pc2_var<-round(100*var_explained[2],1)

#Visualize PCOA 2
ggplot(pcoa_scoressp2,aes(PC1,PC2,color=location,shape=status))+geom_point()+
  scale_shape_manual(values=c(15,17))+
  theme_classic()+labs(
                       x = paste0("Species PC1 (", pc1_var, "%)"),
                       y = paste0("Species PC2 (", pc2_var, "%)"))


#GENUS LEVEL--------------------------------

#Jaccard for galls found on ground
#Create presence absence matrix
datgen2<-data%>%
  filter(data=="ground")%>% #Filter to only ground data
  filter(!is.na(genus) &genus!="")%>% #Get rid of missing data
  filter(substrate!="seed" & substrate!="larvae" & substrate!="adult" & substrate!="uknown")%>% #get rid of seeds, larvae, and adults
  distinct(isolation_id,genus, .keep_all=TRUE)%>% 
  mutate(presence=1)%>% #Present
  pivot_wider(
    id_cols = c(gall_id, substrate,lat,tree,lon,age,log,location,status),
    names_from=genus,
    values_from=presence,
    values_fill=0 )#absence

#Distance matrix 2
matgen2<-datgen2%>% #Distance matrix without metadata
  select(-substrate,-gall_id,-tree,-lat,-lon,-age,-log,-location,-status)%>%
  vegdist(method = "jaccard", binary = TRUE) #Jaccard and pres/abs

#PCOA 2
pcoagen2<-cmdscale(matgen2,eig=TRUE,k=2)

#Combine PCs with meta data 2
pcoa_scoresgen2<-datgen2%>%
  mutate(PC1=pcoagen2$points[,1],
         PC2=pcoagen2$points[,2])
#Get eigenvalues
eig<-pcoagen2$eig

#Make sure not negative
eig<-eig[eig>0]

#Variation explained
var_explained<-eig/sum(eig)

#Into percent for axes
pc1_var<-round(100*var_explained[1],1)
pc2_var<-round(100*var_explained[2],1)

#Visualize PCOA 2
ggplot(pcoa_scoresgen2,aes(PC1,PC2,color=location,shape=status))+geom_point()+
  scale_shape_manual(values=c(15,17))+
  theme_classic()+labs(
    x = paste0("Genus PC1 (", pc1_var, "%)"),
    y = paste0("Genus PC2 (", pc2_var, "%)"))





#FAMILY LEVEL-------------------
#Jaccard for galls found on ground
#Create presence absence matrix
datfam2<-data%>%
  filter(data=="ground")%>% #Filter to only ground data
  filter(!is.na(family) &family!="")%>% #Get rid of missing data
  filter(substrate!="seed" & substrate!="larvae" & substrate!="adult" & substrate!="uknown")%>% #get rid of seeds, larvae, and adults
  distinct(isolation_id,family, .keep_all=TRUE)%>% 
  mutate(presence=1)%>% #Present
  pivot_wider(
    id_cols = c(gall_id, substrate,lat,tree,lon,age,log,location,status),
    names_from=family,
    values_from=presence,
    values_fill=0 )#absence

#Distance matrix 2
matfam2<-datfam2%>% #Distance matrix without metadata
  select(-substrate,-gall_id,-tree,-lat,-lon,-age,-log,-location,-status)%>%
  vegdist(method = "jaccard", binary = TRUE) #Jaccard and pres/abs

#PCOA 2
pcoafam2<-cmdscale(matfam2,eig=TRUE,k=2)

#Combine PCs with meta data 2
pcoa_scoresfam2<-datfam2%>%
  mutate(PC1=pcoafam2$points[,1],
         PC2=pcoafam2$points[,2])
#Get eifamvalues
eig<-pcoafam2$eig

#Make sure not negative
eig<-eig[eig>0]

#Variation explained
var_explained<-eig/sum(eig)

#Into percent for axes
pc1_var<-round(100*var_explained[1],1)
pc2_var<-round(100*var_explained[2],1)

#Visualize PCOA 2
ggplot(pcoa_scoresfam2,aes(PC1,PC2,color=location,shape=status))+geom_point()+
  scale_shape_manual(values=c(15,17))+
  theme_classic()+labs(
    x = paste0("Family PC1 (", pc1_var, "%)"),
    y = paste0("Family PC2 (", pc2_var, "%)"))



#SPECIES DRIVING AXES-----------------
species_mat2 <- datsp2 %>%
  select(-substrate,-gall_id,-tree,-lat,-lon,-age,-log,-location,-status)

PC1correlations <- apply(species_mat2, 2, function(x) cor(x, pcoa_scoressp2$PC1))
PC2correlations <- apply(species_mat2, 2, function(x) cor(x, pcoa_scoressp2$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#GENERA DRIVING AXES--------------
genus_mat2 <- datgen2 %>%
  select(-substrate,-gall_id,-tree,-lat,-lon,-age,-log,-location,-status)

PC1correlations <- apply(genus_mat2, 2, function(x) cor(x, pcoa_scoresgen2$PC1))
PC2correlations <- apply(genus_mat2, 2, function(x) cor(x, pcoa_scoresgen2$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]


#FAMILIES DRIVING AXES---------------
family_mat2 <- datfam2 %>%
  select(-substrate,-gall_id,-tree,-lat,-lon,-age,-log,-location,-status)

PC1correlations <- apply(family_mat2, 2, function(x) cor(x, pcoa_scoresfam2$PC1))
PC2correlations <- apply(family_mat2, 2, function(x) cor(x, pcoa_scoresfam2$PC2))

sort(PC1correlations, decreasing = TRUE)[1:10]
sort(PC2correlations, decreasing = TRUE)[1:10]

#PERMANOVAS-------------------

#SPECIES-----------
#All ground
#Ground for location
adonis2(matsp2 ~age*location+status+tree, 
        data = datsp2, 
        by = "terms")

bd_loc <- betadisper(matsp2, datsp2$location)
anova(bd_loc)


#GENUS-------------
adonis2(matgen2 ~age*location+status+tree, 
        data = datgen2, 
        by = "terms")

bd_loc <- betadisper(matgen2, datgen2$location)
anova(bd_loc)



#FAMILY----------
adonis2(matfam2 ~age*location+status+tree, 
        data = datfam2, 
        by = "terms")

bd_loc <- betadisper(matfam2, datfam2$location)
anova(bd_loc)



#INDICATOR SPECIES ANALYSIS---------------
#SPECIES----------
matsp2<-datsp2 %>%
  select(-gall_id,-status,-location,-age,-substrate,-lat,-lon,-tree,-log)
  

ind_ground <- multipatt(matsp2, datsp2$location, func = "IndVal.g", control = how(nperm = 999))

summary(ind_ground)



#GENUS----------
matgen2<-datgen2 %>%
  select(-gall_id,-status,-location,-age,-substrate,-lat,-lon,-tree,-log)


ind_ground <- multipatt(matgen2, datgen2$location, func = "IndVal.g", control = how(nperm = 999))

summary(ind_ground)



#FAMILY-----------
matfam2<-datfam2 %>%
  select(-gall_id,-status,-location,-age,-substrate,-lat,-lon,-tree,-log)


ind_ground <- multipatt(matfam2, datfam2$location, func = "IndVal.g", control = how(nperm = 999))


summary(ind_ground)



