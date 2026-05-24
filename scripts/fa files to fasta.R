#Fa files to fasta files
#Rachel Pitt
#4/26/26

getwd()
files <- list.files(pattern = "\\.fa$")
file.rename(files, sub("\\.fa$", ".fasta", files))

library(Biostrings)

files <- list.files(pattern = "\\.fasta$", full.names = TRUE)

seqs <- lapply(files, function(f) {
  s <- readDNAStringSet(f)
  
  # Get filename without extension
  fname <- sub("\\.fasta$", "", basename(f))
  
  # Replace ALL sequence names with filename
  names(s) <- fname
  
  return(s)
})

# Combine into one object
seqs_combined <- do.call(c, seqs)

# Write out
writeXStringSet(seqs_combined, "combined_2024.fasta")


