#Split up fastas again
#Rachel Pitt
#4/22/26

#Packages
library(tidyverse)

#Data
setwd("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/Spring 2026 sequences/spring 2026 half fastas")
combined_fasta<-read_lines("non_assembeled_first_26.fasta")
header_lines<-grep("^>",combined_fasta,value=TRUE)
sample_names<-unique(header_lines)

for (sample in sample_names) {
  idx <- which(combined_fasta == sample)
  read_lines <- unlist(lapply(idx, function(i) combined_fasta[i:(i+3)]))
  writeLines(read_lines, file.path("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/Spring 2026 sequences/spring 2026 half fastas", paste0(gsub("^>", "", sample), ".fasta")))
}

#Ok now rename the spring 2026 fastas
files <- list.files(pattern = "\\.fasta$")
new_names <- sub(" Assembly consensus sequence\\.fasta$", ".fasta", files)
file.rename(files, new_names)

