#Honors thesis results 4.4
#Rachel Pitt
#5/3/26


#Packages
library(tidyverse)


#Data
data<-read.csv("final_datasheet_v3.csv")%>%
  filter(substrate!="adult"&substrate!="seed"&substrate!="larvae"&substrate!="kapello")%>%
  mutate(tree=as.factor(tree))

#SPECIES------------
#RIchness of all leaves:
richnesssp2<-data%>%
  filter(substrate=="galled_leaf" | substrate=="healthy_leaf")%>% #Filter to just leaves
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )
richnesssp2

#Galled leaves vs ungalled leaves (just tree) 
richnesssp2<-data%>%
  filter(substrate=="galled_leaf" | substrate=="healthy_leaf")%>% #Filter to just leaves
  group_by(substrate)%>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )
richnesssp2


ggplot(richnesssp2, aes(substrate,richness,fill=substrate))+
  geom_bar(stat="identity")+
  theme_classic()+
  labs(title="Sp Richness of galled leaves vs ungalled leaves",
       x="Structure",
       y="Richness")


#GENUS------------
richnessgen2<-data%>%
  filter(substrate=="galled_leaf" | substrate=="healthy_leaf")%>% #Filter to just leaves
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )
richnessgen2
#Galled leaves vs ungalled leaves (just tree) 
richnessgen2<-data%>%
  filter(substrate=="galled_leaf" | substrate=="healthy_leaf")%>% #Filter to just leaves
  group_by(substrate)%>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )
richnessgen2

ggplot(richnessgen2, aes(substrate,richness,fill=substrate))+
  geom_bar(stat="identity")+
  theme_classic()+
  labs(title="Genus Richness of galled leaves vs ungalled leaves",
       x="Structure",
       y="Richness")


#FAMILY
richnessfam2<-data%>%
  filter(substrate=="galled_leaf" | substrate=="healthy_leaf")%>% #Filter to just leaves
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )
richnessfam2
#Galled leaves vs ungalled leaves (just tree) 
richnessfam2<-data%>%
  filter(substrate=="galled_leaf" | substrate=="healthy_leaf")%>% #Filter to just leaves
  group_by(substrate)%>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

richnessfam2

ggplot(richnessfam2, aes(substrate,richness,fill=substrate))+
  geom_bar(stat="identity")+
  theme_classic()+
  labs(title="Family Richness of galled leaves vs ungalled leaves",
       x="Structure",
       y="Richness")



