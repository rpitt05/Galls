#Honors Thesis Results 2.1
#Rachel Pitt
#5/2/26

#Packages
library(tidyverse)

#Data
data<-read.csv("final_datasheet_v3.csv")

#How many clusters?
length(unique(data$vsearch_cluster97))
length(filter(data,species_id=="unknown_singleton"))

#How many singletons from clustering
sum(table(data$vsearch_cluster97) == 1)
