#Dealing with inat stuff
#Rachel Pitt
#12/20/25


#Library
library(tidyverse)


#Data
galls<-read.csv("gall_master_datasheet_v6.csv")
inat<-read.csv("gall_inat_v2.csv")

#Subset just group 3
group_3<-filter(galls, group==3)

#Join group 3 to inat
joined<-left_join(inat, group_3, by=c("url"="fungal_inat"))

filtered<-filter(joined, user_login=="ryan_kuhn")%>%
  filter(is.na(collector))%>%
  filter(scientific_name!="Kokkocynips rileyi")%>%
  filter(scientific_name!="Quercus rubra")
