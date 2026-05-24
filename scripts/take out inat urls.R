#Turn inat urls into inat numbers in gall master spreadsheet
#Rachel Pitt
#12/30/25


#Library
library(tidyverse)


#Data and structure
gall_master<-read.csv("gall_master_datasheet_v11.csv")
str(gall_master)


#If in url format only save last 9 digits
gall_master_final<-gall_master%>%
  mutate(fungal_inat=gsub("https://www.inaturalist.org/observations/","",fungal_inat)
  )

#Save
fungal_inat<-data.frame(gall_master_final$fungal_inat)
