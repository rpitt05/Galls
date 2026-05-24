#Filter local unite blast
#Rachel Pitt
#4/19/26

#Filter to just the top 10 of each sample from the local unite blast
unite<-read.csv("third local blast second attempt.csv")%>%
  group_by(Column1)%>% #Group by sample
  slice_head(n=20)%>% #Only examine top 20
  arrange(desc(Column3),.by_group=TRUE)%>% #Order by percent ID
  slice_head(n=10) #Select top 10

write.csv(unite,"third_local_blast_results.csv")


#Second local blast filtering
unite<-read.csv("local_unite_second_full.csv")%>%
  group_by(Column1)%>% #Group by sample
  slice_head(n=20)%>% #Only examine top 20
  arrange(desc(Column3),.by_group=TRUE)%>% #Order by percent ID
  slice_head(n=10) #Select top 10

write.csv(unite,"second_local_blast_results.csv")
