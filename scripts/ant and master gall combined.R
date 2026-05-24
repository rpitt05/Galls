#Combine master gall and ant nest spreadsheets
#Rachel Pitt
#3/26/26


#Packages
library(tidyverse)


#Data
master_galls<-read.csv("gall_master_datasheet_v17.csv")
ant_isolation<-read.csv("ant_nest_isolations_v2.csv")
ant_cultures<-read.csv("ant_nest_cultures_v3.csv")

#Join ant nest together
ants<-left_join(ant_cultures, ant_isolation, by="isolation_id")

#Create new joined spreadsheet to that has an emphasis on iding by extraction id
g<-master_galls%>%
  select(substrate, sequence_id)%>%
  mutate(location=rep("tree"))%>%
  mutate(status=rep("live"))%>%
  mutate(age=rep("0"))

a<-ants%>%
  select(substrate, extraction_id,location,status,age)%>%
  rename(sequence_id=extraction_id)

#Join
together<-rbind(g,a)

write.csv(together, "ant_and_gall_v1.csv")
