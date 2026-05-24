#Preliminary gall data
#Rachel Pitt
#12/13/25

#Library
library(tidyverse)

#Data
galls<-read.csv("gall_master_datasheet_v12.csv")

#General statistics---------------------

#Number of galls isolated from
length(unique((galls$gall_inat)))

#Number of cultures total
length(unique((galls$fungal_inat)))

#Cultures from galls
nrow((filter(galls, substrate=="gall_body" | substrate=="kapello")))

#Cultures per group
ggplot(galls, aes(group, fill=substrate))+geom_bar()+
  labs(title="Cultures per group")

#Number of cultures by substrate
ggplot(galls, aes(substrate, fill=substrate))+geom_bar()+
  labs(title="Cultures per substrate")


#Ant nest fungi statistics--------------------
ant_isolations<-read.csv("ant_nest_isolations_v1.csv")
ant_cultures<-read.csv("ant_nest_cultures_v1.csv")

#Join
ant_nest<-left_join(ant_isolations, ant_cultures, by="isolation_id")

#Number of galls isolated from
ant_galls<-ant_nest%>%
  filter(specimen_type=="gall")%>%
  mutate(isolation_id=gsub("_.$","",isolation_id))%>%
  distinct(isolation_id, .keep_all=TRUE)

nrow(ant_galls)


#Number of cultures total
nrow(ant_nest)

#Number of cultures from galls
gall_cultures<-ant_nest%>%
  filter(specimen_type=="gall")

nrow(gall_cultures)

#How many galls from ground vs log
ground<-ant_nest%>%
  filter(location=="ground" & specimen_type=="gall")%>%
  mutate(isolation_id=gsub("_.$","",isolation_id))%>%
  distinct(isolation_id, .keep_all=TRUE)

nrow(ground)

log<-ant_nest%>%
  filter(location=="log" & specimen_type=="gall")%>%
  mutate(isolation_id=gsub("_.$","",isolation_id))%>%
  distinct(isolation_id, .keep_all=TRUE)

nrow(log)
