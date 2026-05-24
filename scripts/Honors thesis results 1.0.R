#Honors Thesis Results 1.0
#Adapted from "honors thesis ground galls model.R"
#Rachel Pitt
#5/2/26

#Packages
library(tidyverse)

#Data
data_all<-read.csv("final_datasheet_v3.csv")
nrow(data_all)

data<-data_all%>%
  filter(substrate!="adult"& substrate!="larvae"&substrate!="seed")


#GENERAL BEGINNING STATS ON # CULTURES/ISOLATES-------------------
#How many tree gall isolates?
tree<-data%>%
  filter(data=="tree")%>%
  filter(substrate!="galled_leaf"&substrate!="healthy_leaf")
nrow(tree)

#How many tree galls?
length(unique(tree$gall_id))

#Gall body vs kapello
table(tree$substrate)


#How many ground gall isolates?
ground<-data%>%
  filter(data=="ground")
nrow(ground)
length(unique(ground$gall_id))

#Number ground galls with kapellos
unique(filter(ground,substrate=="kapello")$gall_id)

#How many leaf isolates?
leaf<-data%>%
  filter(data=="tree")%>%
  filter(substrate=="galled_leaf"|substrate=="healthy_leaf")
nrow(leaf)

#How many dispersed cultures
table(ground$location)

#How many from galled/healthy leaves
table(leaf$substrate)

#How many trees
length(unique(tree$tree))

#ground gall isolation sheet
isolation<-read.csv("ant_nest_isolations_v7.csv")

galls<-isolation%>%
  filter(specimen_type=="gall")
table(galls$status)
table(galls$age)

table(galls$location, galls$age)

#Stats to test if real association
tab <- table(galls$location, galls$age)
chisq.test(tab)
table(galls$location, galls$status)

#status
tab2 <- table(galls$location, galls$status)
chisq.test(tab2)
table(galls$age,galls$status)



#GLMS----------
galls$status <- factor(galls$status, levels = c("dead", "live"))
galls$dispersal <- factor(galls$location, levels = c("log", "ground"))
galls$age <- factor(galls$age, levels = c("1", "2"))

#Mod reported:
statusmod<-glm(status~age*dispersal,data=galls,family="binomial")
summary(statusmod)
anova(statusmod)


#Others:
dispersalmod<-glm(dispersal~age*status,data=galls,family="binomial")
summary(dispersalmod)

agemod<-glm(age~dispersal*status,data=galls,family="binomial")
summary(agemod)




