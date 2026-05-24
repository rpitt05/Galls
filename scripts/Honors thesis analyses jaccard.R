#Honors thesis analyses- Jaccard distance
#Rachel Pitt
#4/19/26

#Packages
library(tidyverse)
library(vegan)

#Data----
tree<-read.csv("gall_master_datasheet_v18.csv")%>%
  mutate(structure_id=gsub(".$","",fungal_id))%>%
  distinct(structure_id,species_unite, .keep_all=TRUE)%>% #Gets rid of duplicates per structure
  mutate(structure_id=paste0("t",structure_id), #Make sure all unique ids
         fungal_id=paste0("t",fungal_id))%>%
  select(substrate, structure_id, fungal_id, sequence_id,species_unite)
ant_isolation<-read.csv("ant_nest_isolations_v2.csv")
ant_cultures<-read.csv("ant_nest_cultures_v5.csv")
ground<-left_join(ant_cultures, ant_isolation, by="isolation_id")%>%
  distinct(isolation_id,species_unite, .keep_all=TRUE)%>% #Gets rid of duplicates per structure
  mutate(isolation_id=paste0("g",isolation_id),
         fungal_id=paste0("g",fungal_id))%>% #Make sure all unique ids,
  rename(structure_id=isolation_id)%>%
  filter(substrate!="seed") #Get rid of seeds!!
ground$location<-gsub("log ","log",ground$location)

#Create a joined spreadsheet of tree and ground----
#Create new joined spreadsheet to that has an emphasis on iding by extraction id
t<-tree%>%
  select(substrate, structure_id, fungal_id, sequence_id,species_unite)%>%
  mutate(location=rep("tree"))%>%
  mutate(status=rep("live"))%>%
  mutate(age=rep("0"))

g<-ground%>%
  select(substrate,structure_id, fungal_id, extraction_id,species_unite,location,status,age)%>%
  rename(sequence_id=extraction_id)

#Join
both<-rbind(t,g)

#Beta diversity-------------
##Jaccard distance-----

#Gall body vs Kapello (just tree)
#Convert to presence absence
dat1<-tree%>% #Create presence absence matrix
  filter(!is.na(species_unite) &species_unite!="")%>%
  filter(substrate!="galled_leaf"&substrate!="healthy_leaf")%>%
  mutate(presence=1)%>%
  pivot_wider(
    id_cols = c(structure_id, substrate),
    names_from=species_unite,
    values_from=presence,
    values_fill=0
  )%>%column_to_rownames("structure_id")%>%
  as_tibble(rownames="structure_id")

mat1<-dat1%>%
  select(-substrate,-structure_id)

#Calc jaccard dist
dist1<-vegdist(mat1,method="jaccard",binary=TRUE)

#NMDS
nmds1<-metaMDS(dist1)
str(nmds1)
#Visualize

scores1<-scores(nmds1)%>%
  as.data.frame()%>%
  cbind(dat1)

ggplot(scores1,aes(x=NMDS1,y=NMDS2,color=substrate))+
  geom_point()

#Jaccard between galls found on ground
dat2<-ground%>% #Create presence absence matrix
  filter(!is.na(species_unite) &species_unite!="")%>%
  filter(substrate!="seed"&substrate!="larvae")%>%
  mutate(presence=1)%>%
  pivot_wider(
    id_cols = c(structure_id, substrate,status,location),
    names_from=species_unite,
    values_from=presence,
    values_fill=0
  )%>%column_to_rownames("structure_id")%>%
  as_tibble(rownames="structure_id")

mat2<-dat2%>%
  select(-substrate,-status,-location,-structure_id)

#Calc jaccard dist
dist2<-vegdist(mat2,method="jaccard",binary=TRUE)

#NMDS
nmds2<-metaMDS(dist2)

#Visualize
#Can color by substrate,status, or location
scores2<-scores(nmds2)%>%
  as.data.frame()%>%
  cbind(dat2)

ggplot(scores2,aes(x=NMDS1,y=NMDS2,color=status))+
  geom_point()


#Jaccard between tree fungi/ground fungi 
dat3<-both%>% #Create presence absence matrix
  filter(!is.na(species_unite) &species_unite!="")%>%
  filter(substrate!="seed"&substrate!="larvae"&substrate!="galled_leaf"&substrate!="healthy_leaf")%>%
  mutate(presence=1)%>%
  pivot_wider(
    id_cols = c(structure_id, substrate,location,status),
    names_from=species_unite,
    values_from=presence,
    values_fill=0
  )%>%column_to_rownames("structure_id")%>%
  as_tibble(rownames="structure_id")

mat3<-dat3%>%
  select(-substrate,-structure_id,-location,-status)

#Calc jaccard dist
dist3<-vegdist(mat3,method="jaccard",binary=TRUE)

#NMDS
nmds3<-metaMDS(dist3)

#Visualize
scores3<-scores(nmds3)%>%
  as.data.frame()%>%
  cbind(dat3)

ggplot(scores3,aes(x=NMDS1,y=NMDS2,color=status))+
  geom_point()


