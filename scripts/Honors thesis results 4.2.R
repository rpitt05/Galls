#Honors thesis results 4.2
#Rachel Pitt
#5/2/26


#Packages
library(tidyverse)

#Data
data<-read.csv("final_datasheet_v3.csv")%>%
  filter(substrate!="adult"&substrate!="seed"&substrate!="larvae")%>%
  mutate(tree=as.factor(tree),
         age=as.factor(age))


#SPECIES LEVEL----------------------
#Total ground richness:

richnesssp6.1<-data%>%
  filter(data=="ground")%>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

richnesssp6.1

#Dispersed vs non dispersed (just ground)
richnesssp5<-data%>%
  filter(data=="ground")%>%
  group_by(isolation_id, location,status,age,tree) %>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnesssp5, aes(location,richness,fill=location))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  scale_fill_manual(values=c("darkolivegreen4","darkorange4"))+
  theme_classic()+
  labs(
       x="Dispersal Status",
       y="Richness by Species")

mean(filter(richnesssp5,location=="log")$richness)
mean(filter(richnesssp5,location=="ground")$richness)

#Alive vs dead (just ground)
richnesssp6<-data%>%
  filter(data=="ground")%>%
  filter(!is.na(status))%>%
  group_by(status,isolation_id) %>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnesssp6, aes(status,richness,fill=status))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  scale_fill_manual(values=c("indianred4","seagreen"))+
  theme_classic()+
  labs(
       x="Mortality Status",
       y="Richness by Species")

#By Age
richnesssp9<-data%>%
  filter(data=="ground")%>%
  filter(!is.na(status))%>%
  group_by(age,isolation_id) %>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnesssp9, aes(age,richness,fill=age))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  scale_fill_manual(values=c("lightpink","lightpink4"))+
  theme_classic()+
  labs(
    x="Age",
    y="Richness by Species")

#By collection location aka closest tree
richnesssp7<-data%>%
  filter(data=="ground")%>%
  filter(!is.na(status))%>%
  group_by(status,isolation_id,tree) %>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnesssp7, aes(tree,richness,fill=tree))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5)+
  theme_classic()+
  labs(title="Sp Richness of Live vs Dead galls",
       x="Location",
       y="Richness")




#GENUS LEVEL-----------------------------
#Total ground richness:

richnessgen6.1<-data%>%
  filter(data=="ground")%>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

richnessgen6.1

#Digenersed vs non digenersed (just ground)
richnessgen5<-data%>%
  filter(data=="ground")%>%
  group_by(isolation_id, location,status,age,tree) %>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessgen5, aes(location,richness,fill=location))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  scale_fill_manual(values=c("darkolivegreen4","darkorange4"))+
  theme_classic()+
  labs(
       x="Dispersal Status",
       y="Richness by Genus")

mean(filter(richnessgen5,location=="log")$richness)
mean(filter(richnessgen5,location=="ground")$richness)

#Alive vs dead (just ground)
richnessgen6<-data%>%
  filter(data=="ground")%>%
  filter(!is.na(status))%>%
  group_by(status,isolation_id) %>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessgen6, aes(status,richness,fill=status))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  scale_fill_manual(values=c("indianred4","seagreen"))+
  theme_classic()+
  labs(
       x="Mortality Status",
       y="Richness by Genus")


#By Age
richnessgen9<-data%>%
  filter(data=="ground")%>%
  filter(!is.na(status))%>%
  group_by(age,isolation_id) %>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessgen9, aes(age,richness,fill=age))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  scale_fill_manual(values=c("lightpink","lightpink4"))+
  theme_classic()+
  labs(
    x="Age",
    y="Richness by Genus")

#By collection location aka closest tree
richnessgen7<-data%>%
  filter(data=="ground")%>%
  filter(!is.na(status))%>%
  group_by(status,isolation_id,tree) %>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessgen7, aes(tree,richness,fill=tree))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5)+
  theme_classic()+
  labs(title="gen Richness of Live vs Dead galls",
       x="Location",
       y="Richness")




#FAMILY LEVEL-------------------------
#Total ground richness:
  
  richnessfam6.1<-data%>%
  filter(data=="ground")%>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

richnessfam6.1

#Difamersed vs non difamersed (just ground)
richnessfam5<-data%>%
  filter(data=="ground")%>%
  group_by(isolation_id, location,status,age,tree) %>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessfam5, aes(location,richness,fill=location))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  scale_fill_manual(values=c("darkolivegreen4","darkorange4"))+
  theme_classic()+
  labs(
       x="Dipersal Status",
       y="Richness by Family")

mean(filter(richnessfam5,location=="log")$richness)
mean(filter(richnessfam5,location=="ground")$richness)

#Alive vs dead (just ground)
richnessfam6<-data%>%
  filter(data=="ground")%>%
  filter(!is.na(status))%>%
  group_by(status,isolation_id) %>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessfam6, aes(status,richness,fill=status))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  scale_fill_manual(values=c("indianred4","seagreen"))+
  theme_classic()+
  labs(
       x="Mortality Status",
       y="Richness by Family")

#By Age
richnessfam9<-data%>%
  filter(data=="ground")%>%
  filter(!is.na(status))%>%
  group_by(age,isolation_id) %>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessfam9, aes(age,richness,fill=age))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  scale_fill_manual(values=c("lightpink","lightpink4"))+
  theme_classic()+
  labs(
    x="Age",
    y="Richness by Family")

#By collection location aka closest tree
richnessfam7<-data%>%
  filter(data=="ground")%>%
  filter(!is.na(status))%>%
  group_by(status,isolation_id,tree) %>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessfam7, aes(tree,richness,fill=tree))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5)+
  theme_classic()+
  labs(title="fam Richness of Live vs Dead galls",
       x="Location",
       y="Richness")



#RICHNESS MODELING---------------------

#Species
mod2sp<-glm(richness~location+status+age+tree,data=richnesssp5,family="poisson")
summary(mod2sp)


#Genus
mod2gen<-glm(richness~location+status+age+tree,data=richnessgen5,family="poisson")
summary(mod2gen)

#Family
mod2fam<-glm(richness~location+status+age+tree,data=richnessfam5,family="poisson")
summary(mod2fam)
