#Piecing together sequence ids with unique ids
#Rachel Pitt
#12/27/25


#Library
library(tidyverse)

#Data
sequence_ids<-read.csv("sequence_ids.csv")%>%
  mutate(primer=case_when(
    plate %in% c(1,3,5) ~ "ITS5",
    plate %in% c(2,4,6) ~ "NL4"))%>%
  filter(plate!=c(1,2,3,6))%>%
  select(-well, -plate)

master_data<-read.csv("gall_master_datasheet_v7.csv")

#Team 0-------------------------------------------
team_0_data<-read.csv("team_0.csv")
sequenced_2024<-read.csv("team_0_sequenced_2024.csv")%>%
  select(id, host, sequence_id)
sequenced_2025<-read.csv("team_0_sequenced_2025.csv")%>%
  rename(sequence_id=sequenced.id)

#Get gall unique ids connected with sequence ids
team_0_sequenced<-sequenced_2025%>%
  left_join(team_0_data, by=c("id"="Fungal.Isolate.ID"))%>%
  select(sequence_id, New.ID)%>%
  rename(id=New.ID)%>%
  mutate(sequence_id=as.numeric(gsub("G_","",sequence_id)))

#Join 2025 to sequence ids
team_0_sequence_ids_2025<-sequence_ids%>%
  filter(grepl("RP",id))%>%
  mutate(id=as.numeric(gsub("G|_RP","",id)))%>%
  rename(sequence_id=id)%>%
  left_join(team_0_sequenced, by="sequence_id")%>%
  select(-primer)%>%
  distinct(sequence_id, .keep_all=TRUE)

#Join 2024 to sequence ids
team_0_sequence_ids_2024<-sequenced_2024%>%
  select(-host)%>%
  left_join(team_0_data, by=c("id"="Fungal.Isolate.ID"))%>%
  select(New.ID,sequence_id)%>%
  mutate(sequence_id=as.numeric(gsub("G_","",sequence_id)))%>%
  rename(id=New.ID)

#Join 2024 and 2025 sequence ids to master gall spreadsheet
team_0_ids<-team_0_sequence_ids_2024%>%
  rbind(team_0_sequence_ids_2025)%>%
  mutate(id=gsub("NL","HL",id))%>%
  select(sequence_id,id)%>%
  mutate(sequence_id=as.character(sequence_id/100))%>%
  mutate(sequence_id=case_when(
    sequence_id %in% "0.1" ~ "0.10",
    sequence_id %in% "0.2" ~ "0.20",
    sequence_id %in% "0.3" ~ "0.30",
    sequence_id %in% "0.4" ~ "0.40",
    sequence_id %in% "0.5" ~ "0.50",
    sequence_id %in% "0.6" ~ "0.60",
    sequence_id %in% "0.7" ~ "0.70",
    sequence_id %in% "0.8" ~ "0.80",
    sequence_id %in% "0.9" ~ "0.90",
    TRUE ~ sequence_id
  ))
 



#Team 1--------------------------------------
team_1_data<-read.csv("team_1_v2.csv")%>%
  rename(
    id=Fungal.Isolate.ID,
    sequence_id=DNA.Extraction.ID)%>%
  select(id, sequence_id)%>%
  mutate(id=gsub("NL","HL",id))%>%
  filter(id!="1_HL.9 ")

#Pull out and format team 1 sequence ids
team_1_sequenced<-sequence_ids%>%
  filter(grepl("D-1", id)| grepl("D_1", id))%>%
  rename(sequence_id=id)%>%
  mutate(sequence_id=gsub("D-","",sequence_id))%>%
  mutate(sequence_id=gsub("-",".",sequence_id))%>%
  distinct(sequence_id, .keep_all=TRUE)

#Join sequence ids to corresponding fungal ids
team_1_ids<-team_1_sequenced%>%
  left_join(team_1_data, by="sequence_id")%>%
  filter(sequence_id!="1.45"&sequence_id!="1.46")%>%
  select(-primer)



#Team 2-------------------------------------
team_2_data<-read.csv("team_2_v2.csv")%>%
  select(Fungal.Isolate.ID,Extraction.ID)%>%
  rename(
    id=Fungal.Isolate.ID,
    sequence_id=Extraction.ID
  )%>%
  filter(!is.na(sequence_id))%>%
  mutate(id=case_when(
    id %in% "2_NL.4 (a)" ~ "2_NL.4",
    id %in% "2_NL.6 (4b)" ~ "2_NL.6",
    TRUE ~ id
  ))%>%
  mutate(
    id=gsub("NL", "HL", id)
  )%>%
  mutate(sequence_id=as.character(sequence_id))%>%
  mutate(sequence_id=case_when(
    sequence_id %in% "2.1" ~ "2.10",
    sequence_id %in% "2.2" ~ "2.20",
    sequence_id %in% "2.3" ~ "2.30",
    TRUE ~ sequence_id
  ))

#Pull out and format team 2's sequence ids
team_2_sequenced<-sequence_ids%>%
  rename(sequence_id=id)%>%
  filter(grepl("D_2",sequence_id)| grepl("D-2",sequence_id))%>%
  distinct(sequence_id, .keep_all=TRUE)%>%
  mutate(sequence_id=gsub("D-","",sequence_id))%>%
  mutate(sequence_id=gsub("^D_|_ITS$|_NL4$","",sequence_id))%>%
  mutate(sequence_id=gsub("-",".",sequence_id))%>%
  select(-primer)

#Join sequence ids with original ids and to master data sheet
team_2_ids<-team_2_sequenced%>%
  right_join(team_2_data, by="sequence_id")


#Team 3-------------------------------------
team_3_data<-read.csv("team_3_v4.csv")%>%
  select(Fungal.Isolate.ID,Extraction.Isolate.ID)%>%
  rename(
    id=Fungal.Isolate.ID,
    sequence_id=Extraction.Isolate.ID
  )%>%
  filter(!is.na(sequence_id))%>%
  mutate(id=case_when(
    id %in% "3_12_B.7 (plate) " ~ "3_12_B.7",
    TRUE ~ id
  ))%>%
  mutate(sequence_id=as.character(sequence_id))%>%
  mutate(sequence_id=gsub("`","",sequence_id))

#Pick out team 3 sequence ids
team_3_sequenced<-sequence_ids%>%
  rename(sequence_id=id)%>%
  filter(grepl("D_3",sequence_id)| grepl("D-3", sequence_id))%>%
  mutate(sequence_id=gsub("^D-|^D_|_ITS$|_NL4$","",sequence_id))%>%
  distinct(sequence_id, .keep_all=TRUE)%>%
  select(-primer)%>%
  mutate(sequence_id=gsub("-|_",".",sequence_id))

#Join sequenced ids to the fungal ids
team_3_ids<-team_3_sequenced%>%
  left_join(team_3_data, by="sequence_id")%>%
  distinct(sequence_id, .keep_all=TRUE)
  
  
  
  
  
#Team 4-----------------------------------------
team_4_data<-read.csv("team_4.csv")%>%
  select(id,Extraction.ID)%>%
  rename(sequence_id=Extraction.ID)%>%
  filter(!is.na(sequence_id))%>%
  filter(id!="")%>%
  mutate(sequence_id=as.character(sequence_id))%>%
  mutate(sequence_id=case_when(
    sequence_id %in% "4.2" ~ "4.20",
    sequence_id %in% "4.3" ~ "4.30",
    TRUE ~ sequence_id
  ))

#Pull out team 4 sequence ids
team_4_sequenced<-sequence_ids%>%
  rename(sequence_id=id)%>%
  filter(grepl("D_4|D-4", sequence_id))%>%
  mutate(sequence_id=gsub("^D_|^D-|_ITS$|_NL4$","",sequence_id))%>%
  distinct(sequence_id, .keep_all=TRUE)%>%
  mutate(sequence_id=gsub("_|-", ".",sequence_id))%>%
  select(-primer)

#Join sequence ids and fungal ids
team_4_ids<-team_4_sequenced%>%
  left_join(team_4_data, by="sequence_id")%>%
  distinct(sequence_id, .keep_all=TRUE)
  



#Team 5-------------------------
team_5_data<-read.csv("team_5.csv")%>%
  select(Fungal.Isolate.ID,DNA.exctraction.ID)%>%
  rename(id=Fungal.Isolate.ID,
         sequence_id=DNA.exctraction.ID)%>%
  filter(!is.na(sequence_id))%>%
  mutate(sequence_id=as.character(sequence_id))%>%
  mutate(sequence_id=case_when(
    sequence_id %in% "5.1" ~ "5.10",
    sequence_id %in% "5.2" ~ "5.20",
    sequence_id %in% "5.3" ~ "5.30",
    TRUE ~ sequence_id
  ))

#Pick out team 5 sequence ids
team_5_sequenced<-sequence_ids%>%
  rename(sequence_id=id)%>%
  filter(grepl("D_5|D-5",sequence_id))%>%
  mutate(sequence_id=gsub("D-","",sequence_id))%>%
  mutate(sequence_id=gsub("-",".",sequence_id))%>%
  select(-primer)%>%
  distinct(sequence_id, .keep_all=TRUE)

#Join sequence ids to fungal ids
team_5_ids<-team_5_sequenced%>%
  left_join(team_5_data, by="sequence_id")








#Team 6---------------------------------
team_6_data<-read.csv("team_6_v3.csv")%>%
  select(Fungal.Isolate.ID,Extraction.ID)%>%
  rename(id=Fungal.Isolate.ID,
         sequence_id=Extraction.ID)%>%
  mutate(id=gsub(" .*","",id))%>%
  mutate(sequence_id=as.character(sequence_id))%>%
  mutate(sequence_id=case_when(
    sequence_id %in% "6.1" ~ "6.10",
    sequence_id %in% "6.2" ~ "6.20",
    sequence_id %in% "6.3" ~ "6.30",
    TRUE ~ sequence_id
  ))

#Get teak 6 sequence ids
team_6_sequenced<-sequence_ids%>%
  rename(sequence_id=id)%>%
  filter(grepl("D_6|D-6",sequence_id))%>%
  mutate(sequence_id=gsub("D_|D-|_ITS|_NL4","",sequence_id))%>%
  mutate(sequence_id=gsub("_|-",".",sequence_id))%>%
  distinct(sequence_id, .keep_all=TRUE)%>%
  select(-primer)

#Join sequence ids to fungal ids
team_6_ids<-team_6_sequenced%>%
  left_join(team_6_data, by="sequence_id")%>%
  distinct(sequence_id, .keep_all=TRUE)




#Combine all team sequence and fungal ids-------------
master_ids<-rbind(team_0_ids,team_1_ids,team_2_ids,team_3_ids,team_4_ids,team_5_ids,team_6_ids)%>%
  mutate(id=gsub("NL","HL",id))

#Combine to the master gall spread sheet
master_gall_data<-master_data%>%
  left_join(master_ids, by=c("fungal_id"="id"))%>%
  mutate(sequence_id=gsub("\\.","_",sequence_id))


#Export data set
library(writexl)
write_xlsx(master_gall_data, "master_gall_sequence_ids_v3.xlsx")
