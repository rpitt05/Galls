#Account for isolating 0 species from structures
#Rachel Pitt
#4/24/26

library(tidyverse)

tree<-read.csv("gall_master_datasheet_v19.csv")%>%
  filter(!grepl("HL", gall_id))%>%
  filter(!grepl("GL", gall_id))

gall_ids<-tree%>%
  select(gall_id)
gall_ids<-unique(gall_ids$gall_id)
  
Kapellos<-as.data.frame(gall_ids)%>%
  mutate(isolation_id=paste0(gall_ids,"_K"))
head(Kapellos)


Bodies<-as.data.frame(gall_ids)%>%
  mutate(isolation_id=paste0(gall_ids,"_B"))


isolation_ids<-rbind(Kapellos,Bodies)%>%
  select(-gall_ids)%>%
  mutate(gall_id=str_extract(isolation_id, "^\\d+_\\d+"))

leaves<-data.frame(isolation_id=c("0_HL","0_GL","1_HL","1_GL","2_HL","2_GL","3_HL","3_GL","4_HL","4_GL","5_HL","5_GL","6_HL","6_GL"),
                   gall_id=NA)

isolation_ids<-rbind(isolation_ids,leaves)

#Not shared aka no fungus from:
c(setdiff(unique(tree$isolation_id), isolation_ids$isolation_id), setdiff(isolation_ids$isolation_id, unique(tree$isolation_id)))

write.csv(isolation_ids,"isolation_ids_tree_v3.csv")

#NEVER MINDDD ACCOUTNING FOR IT STRAIGHT IN THE ORIGINAL SPREADSHEET
#REFER TO THIS SCRIPT IF YOU JUST WANT TO SEE HOW TO FIGURE WHAT IS
#DIFF BETWEEN TWO VECTORS!





