#Connecting gruops 4 and 5 inat numbers to fungal id
#Rachel Pitt
#12/29/25


#Library
library(tidyverse)


#Data and structure
inat<-read.csv("groups_4_5_inat_v2.csv")%>%
  mutate(description=gsub("l","L",description))%>%
  mutate(description=case_when(
    description %in% "4_HL_9" ~ "4_HL.9",
    description %in% "4_HL_10" ~ "4_HL.10",
    TRUE ~ description
  ))
str(inat)

master_data<-read.csv("gall_master_datasheet_v10.csv")
str(master_data)

#Join datasheets based on fungal id
combined<-master_data%>%
  left_join(inat, by=c("fungal_id"="description"))


#Test to see if any from inat did not get combined with master data
test<-left_join(inat, master_data, by=c("description"="fungal_id"))

ids<-data.frame(combined$id)
