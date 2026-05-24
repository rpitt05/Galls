#Honors thesis results 4.1
#Rachel Pitt
#5/2/26

#Packages
library(tidyverse)

#Data
data<-read.csv("final_datasheet_v3.csv")%>%
  filter(substrate!="adult"&substrate!="seed"&substrate!="larvae")%>%
  mutate(tree=as.factor(tree))
  
#SPECIES LEVEL---------------------------
#Species richness overall
richnesstotal <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )
richnesstotal

#Richness overall per structure
richnesstotal <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(substrate)%>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

richnesstotal


#Avg sp richness of a gall (not separated by kapello or gall body)
richnessgall <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(gall_id) %>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

mean(richnessgall$richness)


#Kapello vs gall body (just tree)
#This looks at richness of individual structures
richnesssp1 <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(isolation_id, substrate,tree) %>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnesssp1, aes(substrate,richness,fill=substrate))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  theme_classic()+
  labs(
       x="Structure",
       y="Richness by Species")


mean(filter(richnesssp1, substrate=="gall_body")$richness)

mean(filter(richnesssp1, substrate=="kapello")$richness)


#This looks at species richness overall of kapello vs gall body
richnesssp1.5<-data%>%
  filter(data=="tree")%>%
  filter(substrate=="kapello" | substrate=="gall_body")%>% #Filter just kapello and gall body
  group_by(substrate)%>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnesssp1.5, aes(substrate,richness,fill=substrate))+
  geom_bar(stat="identity")+
  theme_classic()+
  labs(title="Sp Richness of Kapellos vs Gall bodies overall",
       x="Structure",
       y="Richness")

richnesssp1.5




#Looking per tree separated by substrate:
richnesssp1.1 <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(isolation_id, substrate,tree) %>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnesssp1.1, aes(tree,richness,fill=substrate))+
  geom_boxplot(width=0.5)+
  theme_classic()+
  labs(
       x="Tree",
       y="Richness by Species")

#Richness of structures in different trees
richnesssp1.25 <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(isolation_id, tree) %>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnesssp1.25, aes(tree,richness))+
  geom_boxplot(width=0.5,fill="darkslategray")+
  theme_classic()+
  theme(legend.position="none")+
  labs(
       x="Tree",
       y="Richness by Species")


#Species richness from galls per tree:
richnesssp1.256 <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(tree) %>%
  summarise(richness = n_distinct(species_id[!is.na(species_id)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

mean(richnesssp1.256$richness)

ggplot(richnesssp1.256, aes(tree,richness))+
  geom_bar(stat="identity",fill="forestgreen")+
  theme_classic()+
  theme(legend.position="none")+
  labs(
       x="Tree",
       y="Richness by Species")


#Gall sampling effort by tree
#How many galls per tree?
galls_per_tree <- data %>%
  filter(data=="tree")%>%
  distinct(tree, gall_id) %>%   # removes duplicate isolates from same gall
  group_by(tree) %>%
  summarise(n_galls = n(), .groups = "drop")


richness_vs_sampling <- richnesssp1.256 %>%
  left_join(galls_per_tree, by = "tree")


ggplot(richness_vs_sampling, aes(n_galls,richness))+geom_point()+theme_classic()+geom_smooth(method="lm")+labs(x="Number Galls",y="Richness by Species")

samplingmod<-glm(richness~n_galls,data=richness_vs_sampling,family="poisson")
summary(samplingmod)




#GENUS LEVEL---------------------------------------
#genus richness overall
richnessgentotal <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )
richnessgentotal


#RIchness total for kapello/gallbody
richnessgentotal <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(substrate)%>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

richnessgentotal

#Avg gen richness of a gall (not separated by kapello or gall body)
richnessgengall <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(gall_id) %>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

mean(richnessgengall$richness)


#Kapello vs gall body (just tree)
#This looks at richness of individual structures
richnessgen1 <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(isolation_id, substrate,tree) %>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessgen1, aes(substrate,richness,fill=substrate))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  theme_classic()+
  labs(
    x="Structure",
    y="Richness by Genus")


mean(filter(richnessgen1, substrate=="gall_body")$richness)

mean(filter(richnessgen1, substrate=="kapello")$richness)


#This looks at genus richness overall of kapello vs gall body
richnessgen1.5<-data%>%
  filter(data=="tree")%>%
  filter(substrate=="kapello" | substrate=="gall_body")%>% #Filter just kapello and gall body
  group_by(substrate)%>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessgen1.5, aes(substrate,richness,fill=substrate))+
  geom_bar(stat="identity")+
  theme_classic()+
  labs(title="gen Richness of Kapellos vs Gall bodies overall",
       x="Structure",
       y="Richness")

richnessgen1.5




#Looking per tree separated by substrate:
richnessgen1.1 <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(isolation_id, substrate,tree) %>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessgen1.1, aes(tree,richness,fill=substrate))+
  geom_boxplot(width=0.5)+
  theme_classic()+
  labs(
       x="Tree",
       y="Richness by Genus")

#Richness of structures in different trees
richnessgen1.25 <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(isolation_id, tree) %>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessgen1.25, aes(tree,richness))+
  geom_boxplot(width=0.5,fill="darkslategray")+
  theme_classic()+
  theme(legend.position="none")+
  labs(
       x="Tree",
       y="Richness by Genus")


#genus richness from galls per tree:
richnessgen1.256 <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(tree) %>%
  summarise(richness = n_distinct(genus[!is.na(genus)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

mean(richnessgen1.256$richness)

ggplot(richnessgen1.256, aes(tree,richness))+
  geom_bar(stat="identity",fill="forestgreen")+
  theme_classic()+
  theme(legend.position="none")+
  labs(
       x="Tree",
       y="Richness by Genus")


#Gall sampling effort by tree
#How many galls per tree?
galls_per_tree <- data %>%
  filter(data=="tree")%>%
  distinct(tree, gall_id) %>%   # removes duplicate isolates from same gall
  group_by(tree) %>%
  summarise(n_galls = n(), .groups = "drop")


richness_vs_sampling <- richnessgen1.256 %>%
  left_join(galls_per_tree, by = "tree")


ggplot(richness_vs_sampling, aes(n_galls,richness))+geom_point()+theme_classic()+geom_smooth(method="lm")+labs(x="Number Galls",y="Richness by Genus")

samplingmod<-glm(richness~n_galls,data=richness_vs_sampling,family="poisson")
summary(samplingmod)







#FAMILY LEVEL------------------------
#family richness overall
richnessfamtotal <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )
richnessfamtotal

#richness total per gall body and kapello
richnessfamtotal <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(substrate)%>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )
richnessfamtotal

#Avg fam richness of a gall (not separated by kapello or gall body)
richnessfamgall <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(gall_id) %>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

mean(richnessfamgall$richness)


#Kapello vs gall body (just tree)
#This looks at richness of individual structures
richnessfam1 <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(isolation_id, substrate,tree) %>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessfam1, aes(substrate,richness,fill=substrate))+
  geom_boxplot(width=0.5)+
  geom_jitter(width = 0.2, alpha = 0.5,height=0.25)+
  theme_classic()+
  labs(
    x="Structure",
    y="Richness by Family")


mean(filter(richnessfam1, substrate=="gall_body")$richness)

mean(filter(richnessfam1, substrate=="kapello")$richness)


#This looks at family richness overall of kapello vs gall body
richnessfam1.5<-data%>%
  filter(data=="tree")%>%
  filter(substrate=="kapello" | substrate=="gall_body")%>% #Filter just kapello and gall body
  group_by(substrate)%>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessfam1.5, aes(substrate,richness,fill=substrate))+
  geom_bar(stat="identity")+
  theme_classic()+
  labs(title="fam Richness of Kapellos vs Gall bodies overall",
       x="Structure",
       y="Richness")

richnessfam1.5




#Looking per tree separated by substrate:
richnessfam1.1 <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(isolation_id, substrate,tree) %>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessfam1.1, aes(tree,richness,fill=substrate))+
  geom_boxplot(width=0.5)+
  theme_classic()+
  labs(
       x="Tree",
       y="Richness by Family")

#Richness of structures in different trees
richnessfam1.25 <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(isolation_id, tree) %>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

ggplot(richnessfam1.25, aes(tree,richness))+
  geom_boxplot(width=0.5,fill="darkslategray")+
  theme_classic()+
  theme(legend.position="none")+
  labs(
       x="Tree",
       y="Richness by Family")


#family richness from galls per tree:
richnessfam1.256 <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(tree) %>%
  summarise(richness = n_distinct(family[!is.na(family)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

mean(richnessfam1.256$richness)

ggplot(richnessfam1.256, aes(tree,richness))+
  geom_bar(stat="identity",fill="forestgreen")+
  theme_classic()+
  theme(legend.position="none")+
  labs(
       x="Tree",
       y="Richness")


#Gall sampling effort by tree
#How many galls per tree?
galls_per_tree <- data %>%
  filter(data=="tree")%>%
  distinct(tree, gall_id) %>%   # removes duplicate isolates from same gall
  group_by(tree) %>%
  summarise(n_galls = n(), .groups = "drop")


richness_vs_sampling <- richnessfam1.256 %>%
  left_join(galls_per_tree, by = "tree")


ggplot(richness_vs_sampling, aes(n_galls,richness))+geom_point()+theme_classic()+geom_smooth(method="lm")+labs(x="Number Galls",y="Richness by Family")

samplingmod<-glm(richness~n_galls,data=richness_vs_sampling,family="poisson")
summary(samplingmod)




#RICHNESS MODELING--------------------------
#Species
mod1sp<-glm(richness~substrate+ tree, data=richnesssp1,family="poisson")
summary(mod1sp)

#Genus
mod1gen<-glm(richness~substrate+ tree, data=richnessgen1,family="poisson")
summary(mod1gen)

#Family
mod1fam<-glm(richness~substrate+ tree, data=richnessfam1,family="poisson")
summary(mod1fam)

