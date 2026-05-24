#Which isolates have to be re sequenced?
#Rachel Pitt
#3/20/26


library(tidyverse)
library(readxl)

#Get data imported and workable
galls<-read.csv("gall_master_datasheet_v16.csv")%>%
  select(fungal_id,sequence_id)
ants<-read.csv("ant_nest_cultures_v2")
sequenced<-read_excel("3.16.26_sequences.xlsx")

sequenced<-data.frame(id=gsub("-ITS","",sequenced$sequenced))

files<-list.files(path="C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/Spring 2026 sequences/fasta_files",pattern="\\ Assembly.fasta$",full.names=TRUE)
head(successful)

successful<-data.frame(id=basename(files))

successful<-data.frame(id=gsub(" Assembly.fasta$","",successful$id))



missing<-setdiff(sequenced$id,successful$id)



