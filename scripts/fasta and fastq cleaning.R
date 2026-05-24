#Clean fastas and fastqs and separate into individual files to upload to cluster
#Rachel Pitt
#3/25/26

#Data
library(tidyverse)


#FASTAs------------------------------
#First lets split up the fall 24/25 fastas
setwd("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/all_fastas")
combined_fasta<-read_lines("fall_2425_clean.fasta")
header_lines<-grep("^>",combined_fasta,value=TRUE)
sample_names<-unique(header_lines)

for (sample in sample_names) {
  idx <- which(combined_fasta == sample)
  read_lines <- unlist(lapply(idx, function(i) combined_fasta[i:(i+3)]))
  writeLines(read_lines, file.path("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/all_fastas", paste0(gsub("^>", "", sample), ".fasta")))
}

#Ok now rename the spring 2026 fastas
files <- list.files(pattern = "\\.fasta$")
new_names <- sub(" Assembly consensus sequence\\.fasta$", ".fasta", files)
file.rename(files, new_names)


#FASTQs----------------------------------
setwd("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/all_fastqs")
fastqs <- readLines("all_fastqs.fastq")

#This cleans last years
fastqs_clean <- ifelse(
  grepl("^@", fastqs),
  ifelse(
    grepl("^@D-", fastqs),  
    paste0("@", gsub("-", "_", sub("^@D-(\\S+?(?:ITS5|NL4)).*", "\\1", fastqs, perl = TRUE))),
    paste0("@", sub("^@D_(\\d+_\\S+?(?:ITS5|NL4)).*", "\\1", fastqs, perl = TRUE))  
  ),
  fastqs
)

#Clean this years
#@@0_71-ITS_ITS5_Plate_PCR_00006950_D02.ab1
fastqs_clean_2 <- ifelse(
  grepl("^@", fastqs_clean),   # Only modify header lines
  ifelse(
    grepl("^@D-", fastqs_clean),  
    # Last year's style
    paste0("@", gsub("-", "_", sub("^@D-(\\S+?(?:ITS5|NL4)).*", "\\1", fastqs_clean, perl = TRUE))),
    ifelse(
      grepl("^@D_", fastqs_clean),
      # Last year's alternate style
      paste0("@", sub("^@D_(\\d+_\\S+?(?:ITS5|NL4)).*", "\\1", fastqs_clean, perl = TRUE)),
      # New style: @a23-ITS_ITS5… or @b45-NL4_NL4…
      paste0("@", sub("^@([^-_]+)-?(ITS|NL4).*", "\\1-\\2", fastqs_clean, perl = TRUE))
    )
  ),
  # Non-header lines stay the same
  fastqs_clean
)
view(fastqs_clean_2)

#Clean the G ones
fastqs_clean_3 <- ifelse(
  grepl("^@", fastqs_clean_2),  # only header lines
  ifelse(
    grepl("^@0_", fastqs_clean_2),
    # pattern like @0_... -> keep as-is
    fastqs_clean_2,
    ifelse(
      grepl("^@G", fastqs_clean_2),
      # pattern like @G123_... -> extract just 123
      paste0("@", sub("^@G(\\d+)_.*", "\\1", fastqs_clean_2, perl = TRUE)),
      # fallback: keep original header
      fastqs_clean_2
    )
  ),
  # non-header lines stay the same
  fastqs_clean_2
)
view(fastqs_clean_3)
