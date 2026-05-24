#Sequence file name cleaning
#3/12/26
#Rachel Pitt

#Packages
library(tidyverse)

#Renaming ab1 files------------
#Make a list of all files
files<-list.files(path="C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/Gall sequence data 12.31.25/fall_2025_ab1s",pattern="\\.ab1$",full.names=TRUE)

#df of OG file names
old_names<-basename(files)

#Cut longer part of name
new_names<-gsub("(NL4|ITS5).*(\\.ab1)$","\\1\\2",old_names)

new_names<-gsub("D-|D_","",new_names)
  

#Lets just clean the fasta files--------------------
setwd("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/Gall sequence data 12.31.25/fall_2025_fastas")

#Read in team 1
team_1<-readLines("team_1.fasta")

team_1_clean <- ifelse(
  grepl("^>", team_1),
  paste0(">", gsub("-", "_", sub("^>D-(\\S+?)_.*", "\\1", team_1))),
  team_1
)


team_2<-readLines("team_2.fasta")

team_2_clean <- ifelse(
  grepl("^>", team_2),
  ifelse(
    grepl("^>D-", team_2),  
    paste0(">", gsub("-", "_", sub("^>D-(\\S+?)_.*", "\\1", team_2))),
    paste0(">", sub("^>D_(\\d+_\\S+?)_.*", "\\1", team_2))
  ),
  team_2
)

team_3.1<-readLines("team_3_first_half.fasta")

team_3.1_clean <- ifelse(
  grepl("^>", team_3.1),
  ifelse(
    grepl("^>D-", team_3.1),  
    paste0(">", gsub("-", "_", sub("^>D-(\\S+?)_.*", "\\1", team_3.1))),
    paste0(">", sub("^>D_(\\d+_\\S+?)_.*", "\\1", team_3.1)) 
  ),
  team_3.1
)

team_3.2<-readLines("team_3_second_half.fasta")

team_3.2_clean <- ifelse(
  grepl("^>", team_3.2),
  ifelse(
    grepl("^>D-", team_3.2),  
    paste0(">", gsub("-", "_", sub("^>D-(\\S+?)_.*", "\\1", team_3.2))),
    paste0(">", sub("^>D_(\\d+_\\S+?)_.*", "\\1", team_3.2)) 
  ),
  team_3.2
)


team_4<-readLines("team_4.fasta")

team_4_clean <- ifelse(
  grepl("^>", team_4),
  ifelse(
    grepl("^>D-", team_4),  
    paste0(">", gsub("-", "_", sub("^>D-(\\S+?)_.*", "\\1", team_4))),
    paste0(">", sub("^>D_(\\d+_\\S+?)_.*", "\\1", team_4))
  ),
  team_4
)


team_5<-readLines("team_5.fasta")

team_5_clean <- ifelse(
  grepl("^>", team_5),
  ifelse(
    grepl("^>D-", team_5),  
    paste0(">", gsub("-", "_", sub("^>D-(\\S+?)_.*", "\\1", team_5))),
    paste0(">", sub("^>D_(\\d+_\\S+?)_.*", "\\1", team_5))
  ),
  team_5
)


team_6<-readLines("team_6.fasta")

team_6_clean <- ifelse(
  grepl("^>", team_6),
  ifelse(
    grepl("^>D-", team_6),  
    paste0(">", gsub("-", "_", sub("^>D-(\\S+?)_.*", "\\1", team_6))),
    paste0(">", sub("^>D_(\\d+_\\S+?)_.*", "\\1", team_6))
  ),
  team_6
)

team_0.1<-readLines("team_0.fasta")

team_0.1_clean <- ifelse(
  grepl("^>", team_0.1),
  paste0(">0_", sub("^>G(\\d+)_.*", "\\1", team_0.1)),
  team_0.1
)


#Now work with fall 2024 fa files-----------
fa_files <- list.files(path = "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/Gall sequence data 12.31.25/fall_2024_fas", pattern = "\\.fa$", full.names = TRUE)

clean_headers <- function(file) {
  lines <- readLines(file)
  sample_num <- sub("^G(\\d+)_.*\\.fa$", "\\1", basename(file))
  sample_num <- str_pad(sample_num, width = 2, pad = "0")
  new_header <- paste0(">0_", sample_num)
  ifelse(grepl("^>", lines), new_header, lines)
}

combined <- unlist(lapply(fa_files, clean_headers))

# Preview headers
combined[grepl("^>", combined)]


#Yay now everything is clean let's combine them!
combined_all <- c(team_1_clean, team_2_clean, team_3.1_clean,team_3.2_clean,team_4_clean,team_5_clean,team_6_clean,team_0.1_clean, combined)

writeLines(combined_all, "fall_2425_clean.fasta")



#Ok now same thing but with fastq!
setwd("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/Gall sequence data 12.31.25/fall_2025_fastqs")
team_1_fastq <- readLines("team_1.fastq")

team_1_fastq_clean <- ifelse(
  grepl("^@", team_1_fastq),
  paste0("@", gsub("-", "_", sub("^@D-(\\S+?(?:ITS5|NL4)).*", "\\1", team_1_fastq, perl = TRUE))),
  team_1_fastq
)


team_2_fastq <- readLines("team_2.fastq")

team_2_fastq_clean <- ifelse(
  grepl("^@", team_2_fastq),
  ifelse(
    grepl("^@D-", team_2_fastq),  # Pattern 1: D-2-33 (hyphens)
    paste0("@", gsub("-", "_", sub("^@D-(\\S+?(?:ITS5|NL4)).*", "\\1", team_2_fastq, perl = TRUE))),
    paste0("@", sub("^@D_(\\d+_\\S+?(?:ITS5|NL4)).*", "\\1", team_2_fastq, perl = TRUE))  # Pattern 2
  ),
  team_2_fastq
)

team_3_fastq <- readLines("team_3.fastq")

team_3_fastq_clean <- ifelse(
  grepl("^@", team_3_fastq),
  ifelse(
    grepl("^@D-", team_3_fastq),  # Pattern 1: D-2-33 (hyphens)
    paste0("@", gsub("-", "_", sub("^@D-(\\S+?(?:ITS5|NL4)).*", "\\1", team_3_fastq, perl = TRUE))),
    paste0("@", sub("^@D_(\\d+_\\S+?(?:ITS5|NL4)).*", "\\1", team_3_fastq, perl = TRUE))  # Pattern 2
  ),
  team_3_fastq
)

team_4_fastq <- readLines("team_4.fastq")

team_4_fastq_clean <- ifelse(
  grepl("^@", team_4_fastq),
  ifelse(
    grepl("^@D-", team_4_fastq),  # Pattern 1: D-2-33 (hyphens)
    paste0("@", gsub("-", "_", sub("^@D-(\\S+?(?:ITS5|NL4)).*", "\\1", team_4_fastq, perl = TRUE))),
    paste0("@", sub("^@D_(\\d+_\\S+?(?:ITS5|NL4)).*", "\\1", team_4_fastq, perl = TRUE))  # Pattern 2
  ),
  team_4_fastq
)

team_5_fastq <- readLines("team_5.fastq")

team_5_fastq_clean <- ifelse(
  grepl("^@", team_5_fastq),
  ifelse(
    grepl("^@D-", team_5_fastq),  # Pattern 1: D-2-33 (hyphens)
    paste0("@", gsub("-", "_", sub("^@D-(\\S+?(?:ITS5|NL4)).*", "\\1", team_5_fastq, perl = TRUE))),
    paste0("@", sub("^@D_(\\d+_\\S+?(?:ITS5|NL4)).*", "\\1", team_5_fastq, perl = TRUE))  # Pattern 2
  ),
  team_5_fastq
)

team_6_fastq <- readLines("team_6.fastq")

team_6_fastq_clean <- ifelse(
  grepl("^@", team_6_fastq),
  ifelse(
    grepl("^@D-", team_6_fastq),  # Pattern 1: D-2-33 (hyphens)
    paste0("@", gsub("-", "_", sub("^@D-(\\S+?(?:ITS5|NL4)).*", "\\1", team_6_fastq, perl = TRUE))),
    paste0("@", sub("^@D_(\\d+_\\S+?(?:ITS5|NL4)).*", "\\1", team_6_fastq, perl = TRUE))  # Pattern 2
  ),
  team_6_fastq
)

#Ok now save them all together
combined_fastq <- c(team_1_fastq_clean, team_2_fastq_clean,team_3_fastq_clean,team_4_fastq_clean,team_5_fastq_clean,team_6_fastq_clean)
combined_fastq <- gsub("ITS_ITS5", "ITS", combined_fastq)
combined_fastq <- gsub("ITS5","ITS", combined_fastq)


setwd("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/Gall sequence data 12.31.25/fall_2025_fastqs")
writeLines(combined_fastq, "fall2425_clean_v2.fastq")

#Now also save them as separate fastqs...------
header_lines<-grep("^@",combined_fastq,value=TRUE)
sample_names<-unique(header_lines)

for (sample in sample_names) {
  idx <- which(combined_fastq == sample)
  read_lines <- unlist(lapply(idx, function(i) combined_fastq[i:(i+3)]))
  writeLines(read_lines, file.path("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/Gall sequence data 12.31.25/fall_2025_fastqs/individual_fastqs", paste0(gsub("^@", "", sample), ".fastq")))
}


