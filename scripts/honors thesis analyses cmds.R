#Honors thesis analyses jaccard PCOA (CMDS) FIRST TIME (uses sep datasheets)
#Rachel Pitt
#4/23/26

#Packages
library(tidyverse)
library(vegan)

#Data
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
  select(-substrate,-structure_id)%>%
  vegdist()

#PCOA 1
pcoa1<-cmdscale(mat1,eig=TRUE,k=2)


pcoa_scores<-dat1%>%
  mutate(PC1=pcoa1$points[,1],
         PC2=pcoa1$points[,2])

ggplot(pcoa_scores,aes(PC1,PC2,color=substrate))+geom_point()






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
  select(-substrate,-status,-location,-structure_id)%>%
  vegdist()

#PCOA 2
pcoa2<-cmdscale(mat2,eig=TRUE,k=2)


pcoa_scores2<-dat2%>%
  mutate(PC1=pcoa2$points[,1],
         PC2=pcoa2$points[,2])

ggplot(pcoa_scores2,aes(PC1,PC2,color=status))+geom_point()+
  labs(title="CMDS of ground galls by under a log or just on the ground")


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
  select(-substrate,-structure_id,-location,-status)%>%
  vegdist()

#PCOA 2
pcoa3<-cmdscale(mat3,eig=TRUE,k=2)


pcoa_scores3<-dat3%>%
  mutate(PC1=pcoa3$points[,1],
         PC2=pcoa3$points[,2])

ggplot(pcoa_scores3,aes(PC1,PC2,color=location))+geom_point()


order(table(tree$species_unite))

test<-tree%>%
  filter(substrate!="galled_leaf"&substrate!="healthy_leaf")
sort(table(test$species_unite), decreasing=TRUE)

test<-tree%>%
  filter(substrate=="galled_leaf"|substrate=="healthy_leaf")
sort(table(test$species_unite), decreasing=TRUE)

test<-ground%>%
  filter(substrate!="seed")
sort(table(test$species_unite), decreasing=TRUE)


test<-both%>%
  filter(substrate!="seed"&substrate!="galled_leaf"&substrate!="healthy_leaf")
sort(table(test$species_unite), decreasing=TRUE)
