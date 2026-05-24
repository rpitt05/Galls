#Honors thesis analyses statistical tests on beta diversity
#Rachel Pitt
#4/20/26


#Goal: #What are good predictors of fungal community in galls?


library(tidyverse)
library(vegan)

#Need to run all the jaccard distances from other R script- "honors thesis cmds TWO.R"

#SPECIES---------------------------
#All tree
adonis2(matsp1 ~ substrate + tree + group + lat + lon, 
        data = datsp1, 
        by = "terms")

bd <- betadisper(matsp1, datsp1$substrate)
anova(bd)
boxplot(bd)
bd_tree <- betadisper(matsp1, datsp1$tree)
anova(bd_tree)


#All ground
#Ground for location
adonis2(matsp2 ~location+status+age+tree_inat, 
        data = datsp2, 
        by = "terms")

bd_loc <- betadisper(matsp2, datsp2$location)
anova(bd_loc)


#Ground subset for log (dispersed)
datsp2log<-datsp2%>%
  filter(!is.na(log))
  
matsp2log<-datsp2log%>% #Distance matrix without metadata only for logs
  select(-substrate,-isolation_id,-tree_inat,-lat,-lon,-age,-log,-location,-status)%>%
  vegdist(method = "jaccard", binary = TRUE) #Jaccard and pres/abs

adonis2(matsp2log ~log+status+age+tree_inat, 
        data = datsp2log, 
        by = "terms")

#Ground subset for under tree (non-dispersed)
datsp2tree<-datsp2%>%
  filter(is.na(log))

matsp2tree<-datsp2tree%>% #Distance matrix without metadata only for logs
  select(-substrate,-isolation_id,-tree_inat,-lat,-lon,-age,-log,-location,-status)%>%
  vegdist(method = "jaccard", binary = TRUE) #Jaccard and pres/abs

adonis2(matsp2tree ~status+age+tree_inat, 
        data = datsp2tree, 
        by = "terms")


#Examine all substrates from ground (adult,larvae,seed,gall_body,kapello)
adonis2(matsp2sub ~substrate+tree_inat, 
        data = datsp2sub, 
        by = "terms")


#Examine ALL galls
adonis2(matsp3~data+lat+lon,
        data=datsp3,
        by="terms")

bd_loc <- betadisper(matsp3, datsp3$data)
anova(bd_loc)








#GENUS-----------------------------
#All tree
adonis2(matgen1 ~ substrate + tree_inat + group + lat + lon , 
        data = datgen1, 
        by = "terms")


#All ground
#Ground for location
adonis2(matgen2 ~location+status+age+tree_inat, 
        data = datgen2, 
        by = "terms")

#Ground subset for log (dispersed)
datgen2log<-datgen2%>%
  filter(!is.na(log))

matgen2log<-datgen2log%>% #Distance matrix without metadata only for logs
  select(-substrate,-isolation_id,-tree_inat,-lat,-lon,-age,-log,-location,-status)%>%
  vegdist(method = "jaccard", binary = TRUE) #Jaccard and pres/abs

adonis2(matgen2log ~log+status+age+tree_inat, 
        data = datgen2log, 
        by = "terms")

#Ground subset for under tree (non-dispersed)
datgen2tree<-datgen2%>%
  filter(is.na(log))

matgen2tree<-datgen2tree%>% #Distance matrix without metadata only for logs
  select(-substrate,-isolation_id,-tree_inat,-lat,-lon,-age,-log,-location,-status)%>%
  vegdist(method = "jaccard", binary = TRUE) #Jaccard and pres/abs

adonis2(matgen2tree ~status+age+tree_inat, 
        data = datgen2tree, 
        by = "terms")


#Examine all substrates from ground (adult,larvae,seed,gall_body,kapello)
adonis2(matgen2sub ~substrate+tree_inat, 
        data = datgen2sub, 
        by = "terms")


#Examine ALL galls
adonis2(matgen3~data+tree_inat+lat+lon,
        data=datgen3,
        by="terms")



#FAMILY-------------------------
#All tree
adonis2(matfam1 ~ substrate + tree_inat + group + lat + lon , 
        data = datfam1, 
        by = "terms")


#All ground
#Ground for location
adonis2(matfam2 ~location+status+age+tree_inat, 
        data = datfam2, 
        by = "terms")

#Ground subset for log (dispersed)
datfam2log<-datfam2%>%
  filter(!is.na(log))

matfam2log<-datfam2log%>% #Distance matrix without metadata only for logs
  select(-substrate,-isolation_id,-tree_inat,-lat,-lon,-age,-log,-location,-status)%>%
  vegdist(method = "jaccard", binary = TRUE) #Jaccard and pres/abs

adonis2(matfam2log ~log+status+age+tree_inat, 
        data = datfam2log, 
        by = "terms")

#Ground subset for under tree (non-dispersed)
datfam2tree<-datfam2%>%
  filter(is.na(log))

matfam2tree<-datfam2tree%>% #Distance matrix without metadata only for logs
  select(-substrate,-isolation_id,-tree_inat,-lat,-lon,-age,-log,-location,-status)%>%
  vegdist(method = "jaccard", binary = TRUE) #Jaccard and pres/abs

adonis2(matfam2tree ~status+age+tree_inat, 
        data = datfam2tree, 
        by = "terms")



#Examine ALL galls
adonis2(matfam3~data+tree_inat+lat+lon,
        data=datfam3,
        by="terms")


