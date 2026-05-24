#Honors thesis reuslts 4.3
#Rachel Pitt
#5/3/26


#Packages
library(tidyverse)

#Data
data<-read.csv("final_datasheet_v3.csv")%>%
  filter(substrate=="gall_body")%>%
  mutate(tree=as.factor(tree))


#SPECIES LEVEL----------------
#Richness overall:
richnesssp4<-data%>%
  filter(substrate!="galled_leaf"& substrate!="healthy_leaf")%>%
  mutate(location=recode(location,"log"="ground"))%>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

richnesssp4


#Richness ground vs treee overall
richnesssp4<-data%>%
  filter(substrate!="galled_leaf"& substrate!="healthy_leaf")%>%
  mutate(location=recode(location,"log"="ground"))%>%
  group_by(data)%>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

richnesssp4

#Ground vs Tree (ground and tree)
richnesssp4<-data%>%
  filter(substrate!="galled_leaf"& substrate!="healthy_leaf")%>%
  mutate(location=recode(location,"log"="ground"))%>%
  group_by(gall_id,location) %>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnesssp4, aes(location,richness,fill=location))+
  geom_boxplot(width=.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  theme_classic()+
  scale_fill_manual(values=c("orangered4","palegreen4"))+
  labs(
       x="Dispersal",
       y="Richness by Species")

mean(filter(richnesssp4,location=="tree")$richness)
mean(filter(richnesssp4,location=="ground")$richness)


#GENUS LEVEL---------------------
#Ground vs Tree (ground and tree)

#Richness overall:
  richnessgen4<-data%>%
  filter(substrate!="galled_leaf"& substrate!="healthy_leaf")%>%
  mutate(location=recode(location,"log"="ground"))%>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

richnessgen4


#Richness ground vs treee overall
richnessgen4<-data%>%
  filter(substrate!="galled_leaf"& substrate!="healthy_leaf")%>%
  mutate(location=recode(location,"log"="ground"))%>%
  group_by(data)%>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

richnessgen4

richnessgen4<-data%>%
  filter(substrate!="galled_leaf"& substrate!="healthy_leaf")%>%
  mutate(location=recode(location,"log"="ground"))%>%
  group_by(gall_id,location) %>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessgen4, aes(location,richness,fill=location))+
  geom_boxplot(width=.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  theme_classic()+
  scale_fill_manual(values=c("orangered4","palegreen4"))+
  labs(
       x="Location",
       y="Richness by Genus")

mean(filter(richnessgen4,location=="tree")$richness)
mean(filter(richnessgen4,location=="ground")$richness)


#FAMILY--------------------
#Richness overall:
richnessfam4<-data%>%
  filter(substrate!="galled_leaf"& substrate!="healthy_leaf")%>%
  mutate(location=recode(location,"log"="ground"))%>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

richnessfam4


#Richness ground vs treee overall
richnessfam4<-data%>%
  filter(substrate!="galled_leaf"& substrate!="healthy_leaf")%>%
  mutate(location=recode(location,"log"="ground"))%>%
  group_by(data)%>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

richnessfam4
#Ground vs Tree (ground and tree)
richnessfam4<-data%>%
  filter(substrate!="galled_leaf"& substrate!="healthy_leaf")%>%
  mutate(location=recode(location,"log"="ground"))%>%
  group_by(gall_id,location) %>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessfam4, aes(location,richness,fill=location))+
  geom_boxplot(width=.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  theme_classic()+
  scale_fill_manual(values=c("orangered4","palegreen4"))+
  labs(
       x="Location",
       y="Richness")

mean(filter(richnessfam4,location=="tree")$richness)
mean(filter(richnessfam4,location=="ground")$richness)




#RICHNESS MODELING-----------
#species
mod3sp<-glm(richness~location,data=richnesssp4,family="poisson")
summary(mod3sp)

#genus
mod3gen<-glm(richness~location,data=richnessgen4,family="poisson")
summary(mod3gen)

#Family
mod3fam<-glm(richness~location,data=richnessfam4,family="poisson")
summary(mod3fam)


