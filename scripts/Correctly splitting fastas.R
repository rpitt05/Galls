#WHy the fuck are there multiple samples per fasta
#Rachel Pitt
#4/30/26


#Packages
library(tidyverse)


#3 combined fastas:

third<-read_lines("combined_2024.fasta")
second<-read_lines("3.26.26-combined_fastas.fasta")
first<-read_lines("4.22.26-combined_fastas.fasta")
all<-c(third,second,first)

sample_names<-grep("^>",all,value=TRUE)

sample_names[333]
view(sample_names)

#CLean long names
sample_names <- sub("_Assembly.*$", "", sample_names)
sample_names <- sub(" 2 reads.*$", "", sample_names)
sample_names <- sub(" 3 reads.*$", "", sample_names)
sample_names <- sub("-NL4.*$", "", sample_names)
sample_names <- sub("-ITS.*$", "", sample_names)
sample_names <- sub("_NL4.*$", "", sample_names)
sample_names <- sub("_ITS.*$", "", sample_names)
sample_names <- sub("-NL4.*$", "", sample_names)
sample_names <- sub("D-", "", sample_names)
sample_names <- sub("D", "", sample_names)
sample_names <- sub("_Consensus.*$", "", sample_names)
sample_names <- sub("_Forward.*$", "", sample_names)
sample_names <- sub("_Reverse.*$", "", sample_names)
sample_names <- sub("-RP.*$", "", sample_names)
sample_names <- sub("_RP.*$", "", sample_names)
sample_names <- sub("-", "_", sample_names)
sample_names <- sub("__F.*$", "", sample_names)
sample_names <- sub("__R.*$", "", sample_names)
sample_names <- sub("_F.*$", "", sample_names)
sample_names <- sub("_R.*$", "", sample_names)

#Fix 2024 isolates

is_G <- grepl("^>G", sample_names)

sample_names[is_G] <- paste0(
  ">0_",
  sprintf("%02d", as.numeric(sub("^>G", "", sample_names[is_G])))
)


#Ok. Combine back to data now that names are clean
header_idx <- grep("^>", all)

headers <- all[header_idx]
seqs <- all[-header_idx]
length(sample_names) == length(seqs)

names(seqs) <- sample_names








#Ok apparantly above did it wrong but here:
library(Biostrings)

files <- c(
  "combined_2024.fasta",
  "3.26.26-combined_fastas.fasta",
  "4.22.26-combined_fastas.fasta"
)

seqs <- do.call(c, lapply(files, readDNAStringSet))
names(seqs) <- names(seqs)

names(seqs) <- sub("_Assembly.*$", "", names(seqs))
names(seqs) <- sub(" 2 reads.*$", "", names(seqs))
names(seqs) <- sub(" 3 reads.*$", "", names(seqs))
names(seqs) <- sub("-NL4.*$", "", names(seqs))
names(seqs) <- sub("_NL4.*$", "", names(seqs))
names(seqs) <- sub("-ITS.*$", "", names(seqs))
names(seqs) <- sub("_ITS.*$", "", names(seqs))
names(seqs) <- sub("_Consensus.*$", "", names(seqs))
names(seqs) <- sub("_Forward.*$", "", names(seqs))
names(seqs) <- sub("_Reverse.*$", "", names(seqs))
names(seqs) <- sub("-RP.*$", "", names(seqs))
names(seqs) <- sub("_RP.*$", "", names(seqs))
names(seqs) <- sub("^D-", "", names(seqs))
names(seqs) <- sub("^D", "", names(seqs))
names(seqs) <- sub("-$", "", names(seqs))
names(seqs) <- gsub("__+", "_", names(seqs))
names(seqs) <- gsub("-+", "_", names(seqs))

is_G <- grepl("^G", names(seqs))

g_vals <- sub("^G([0-9]+).*$", "\\1", names(seqs)[is_G])

names(seqs)[is_G] <- paste0(
  "0_",
  sprintf("%02d", as.numeric(g_vals))
)


seqs_unique <- seqs[!duplicated(names(seqs))]
view(seqs)


writeXStringSet(seqs_unique, "4.30.26_master_fasta.fasta")

