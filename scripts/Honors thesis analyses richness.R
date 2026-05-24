#Honors thesis analyses- Species Richness
#Rachel Pitt
#4/19/26

#Goal:
#Establish analyses for alpha and beta diversity that the rest of sequence data can be plugged into once it comes back from eurofins

#Packages
library(tidyverse)

#Data + clean data to keep have only 1 of each species found per substrate (since abundance per gall structure is impossible to determine)
#Keep in mind actually some fungal ids are the same between tree and ground so lets just add 
#an g before each ground for ant nest and a t before each tree one so we avoid this in
#downstream analyses
tree<-read.csv("gall_master_datasheet_v18.csv")%>%
  mutate(structure_id=gsub(".$","",fungal_id))%>%
  distinct(structure_id,species_unite, .keep_all=TRUE)%>% #Gets rid of duplicates per structure
  mutate(structure_id=paste0("t",structure_id), #Make sure all unique ids
         fungal_id=paste0("t",fungal_id))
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

#Alpha diversity-----------------------------

##1)Species richness---------

#Kapello vs gall body (just tree)
#This looks at richness of individual structures
richness1<-tree%>%
  filter(!is.na(species_unite))%>% #Get rid of missing ids
  filter(substrate=="kapello" | substrate=="gall_body")%>% #Filter just kapello and gall body
  group_by(structure_id, substrate) %>% #grouping by structure
  summarise(richness=n_distinct(species_unite)) #Calc richness

ggplot(richness1, aes(substrate,richness,fill=substrate))+
  geom_violin()+
  geom_boxplot(width=0.2)+
  geom_jitter(width = 0.2, alpha = 0.5)+
  theme_classic()+
  labs(title="Richness of Kapellos vs Gall bodies",
       x="Structure",
       y="Richness")


#Kapello vs gall body (just tree)
#This looks at species richness overall of kapello vs gall body
richness1.5<-tree%>%
  filter(!is.na(species_unite))%>% #Get rid of missing ids
  filter(substrate=="kapello" | substrate=="gall_body")%>% #Filter just kapello and gall body
  group_by(substrate) %>% #grouping by structure
  summarise(richness=n_distinct(species_unite)) #Calc richness

ggplot(richness1.5, aes(substrate,richness,fill=substrate))+
  geom_bar(stat="identity")+
  theme_classic()+
  labs(title="Richness of Kapellos vs Gall bodies overall (not per structure)",
       x="Structure",
       y="Richness")



#Galled leaves vs ungalled leaves (just tree) 
#This measure is also of total richness not like per leaf since that's not how we
#measured them
richness2<-tree%>%
  filter(!is.na(species_unite))%>% #Get rid of missing ids
  filter(substrate=="galled_leaf" | substrate=="healthy_leaf")%>% #Filter to just leaves
  group_by(substrate) %>% #grouping by structure
  summarise(richness=n_distinct(species_unite)) #Calc richness

ggplot(richness2, aes(substrate,richness,fill=substrate))+
  geom_bar(stat="identity")+
  theme_classic()+
  labs(title="Richness of galled leaves vs ungalled leaves",
       x="Structure",
       y="Richness")



#Galls vs leaves (just tree)
#I don't think this comparison should be made in the actual paper because
#galls and leaves didn't receive the same isolation effort
richness3<-tree%>%
  filter(!is.na(species_unite))%>% #Get rid of missing ids
  mutate(substrate = recode(substrate, #Group all leaves together and galls
                            "galled_leaf" = "leaf", "healthy_leaf"="leaf"
                            ,"gall_body"="gall","kapello"="gall"))%>%
  group_by(substrate) %>% #grouping by substrate not by individuals
  summarise(richness=n_distinct(species_unite)) #Calc richness

ggplot(richness3, aes(substrate,richness,fill=substrate))+
  geom_bar(stat="identity")+
  theme_classic()+
  labs(title="Richness of leaves vs galls",
       x="Structure",
       y="Richness")




#Ground vs Tree (ground and tree)
richness4<-both%>%
  filter(!is.na(species_unite))%>% #Get rid of missing ids
  filter(substrate!="galled_leaf"| substrate!="healthy_leaf")%>%
  mutate(location=recode(location,"log"="ground"))%>%
  group_by(structure_id,location) %>% 
  summarise(richness=n_distinct(species_unite)) #Calc richness

ggplot(richness4, aes(location,richness,fill=location))+
  geom_violin()+
  geom_boxplot(width=.3)+
  geom_jitter(width = 0.2, alpha = 0.5)+
  theme_classic()+
  labs(title="Richness of tree galls vs ground galls",
       x="Location",
       y="Richness")



#Dispersed vs non dispersed (just ground)
#Aka found in logs vs found under trees on ground
richness5<-ground%>%
  filter(!is.na(species_unite))%>% #Get rid of missing ids
  group_by(structure_id, location) %>% #grouping by location
  summarise(richness=n_distinct(species_unite)) #Calc richness

ggplot(richness5, aes(location,richness,fill=location))+
  geom_violin()+
  geom_boxplot(width=0.2)+
  geom_jitter(width = 0.2, alpha = 0.5)+
  theme_classic()+
  labs(title="Richness of dispersed vs non dispersed",
       x="Location",
       y="Richness")


#Alive vs dead (just ground)
richness6<-ground%>%
  filter(!is.na(species_unite))%>% #Get rid of missing ids
  filter(!is.na(status))%>% #Get rid of seeds 
  group_by(status,structure_id) %>% #grouping by status
  summarise(richness=n_distinct(species_unite)) #Calc richness

ggplot(richness6, aes(status,richness,fill=status))+
  geom_violin()+
  geom_boxplot(width=0.3)+
  geom_jitter(width = 0.2, alpha = 0.5)+
  theme_classic()+
  labs(title="Richness of Live vs Dead galls",
       x="Status",
       y="Richness")

#Gall bodies of tree vs gall bodies of ground (tree and ground)
richness7<-both%>%
  filter(!is.na(species_unite))%>% #Get rid of missing ids
  filter(substrate=="gall_body")%>%
  mutate(location=recode(location,"log"="ground"))%>%
  group_by(structure_id,location) %>% #Groups by indvidual gall bodies
  summarise(richness=n_distinct(species_unite)) #Calc richness

ggplot(richness7, aes(location,richness,fill=location))+
  geom_violin()+
  geom_boxplot(width=.2)+
  geom_jitter(width = 0.2, alpha = 0.5)+
  theme_classic()+
  labs(title="Tree vs ground gall bodies",
       x="Status",
       y="Richness")
