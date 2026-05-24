#Honors thesis analyses chapter 2 results 1.1
#Rachel Pitt
#4/28/26

data<-read.csv("ultimate_datasheet_v8.csv")
library(tidyverse)
#How many tree gall isolates?
tree<-data%>%
  filter(data=="tree")%>%
  filter(substrate!="galled_leaf"&substrate!="healthy_leaf")
nrow(tree)
#296

#How many ground isolates?
ground<-data%>%
  filter(data=="ground")
nrow(ground)
#285

#How many leaf isoaltes
leaf<-data%>%
  filter(data=="tree")%>%
  filter(substrate=="galled_leaf"|substrate=="healthy_leaf")
nrow(leaf)
#114


table(tree$substrate)
table(ground$location)
table(leaf$substrate)


#isolation sheet
isolation<-read.csv("ant_nest_isolations_v7.csv")

galls<-isolation%>%
  filter(specimen_type=="gall")
table(galls$status)
table(galls$age)

table( galls$location, galls$age)
#Stats to test if real assocation
tab <- table(galls$location, galls$age)

chisq.test(tab)


table(galls$location, galls$status)

#status
tab2 <- table(galls$location, galls$status)

chisq.test(tab2)

table( galls$age,galls$status)
tab3 <- table(galls$status, galls$age)
chisq.test(tab3)



#GLMS:
galls$status <- factor(galls$status, levels = c("dead", "live"))
galls$dispersal <- factor(galls$location, levels = c("log", "ground"))
galls$age <- factor(galls$age, levels = c("1", "2"))


statusmod<-glm(status~age*dispersal,data=galls,family="binomial")
summary(statusmod)

dispersalmod<-glm(dispersal~age*status,data=galls,family="binomial")
summary(dispersalmod)

agemod<-glm(age~dispersal*status,data=galls,family="binomial")
summary(agemod)



