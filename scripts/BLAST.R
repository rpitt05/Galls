#BLASTing FASTA files from Genious Prime
#Rachel Pitt
#12/31/25

#Load library and set working directory
library(tidyverse)
library(rentrez)
library(Biostrings)

setwd("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/Gall sequence data 12.31.25/Consensus sequences")


#Import FASTA files and view data structure----
team_0_seqs<-readDNAStringSet("team_0.fasta")
str(team_0_seqs)

team_1_seqs<-readDNAStringSet("team_1.fasta")
str(team_1_seqs)

team_2_seqs<-readDNAStringSet("team_2.fasta")
str(team_2_seqs)

team_3.1_seqs<-readDNAStringSet("team_3_first_half.fasta")
str(team_3.1_seqs)

team_3.2_seqs<-readDNAStringSet("team_3_second_half.fasta")
str(team_3.2_seqs)

team_4_seqs<-readDNAStringSet("team_4.fasta")
str(team_4_seqs)

team_5_seqs<-readDNAStringSet("team_5.fasta")
str(team_5_seqs)

team_6_seqs<-readDNAStringSet("team_6.fasta")
str(team_6_seqs)


#Organize all seqs together----
fasta_list <- list(
  team_0 = team_0_seqs,
  team_1 = team_1_seqs,
  team_2 = team_2_seqs,
  team_3.1 = team_3.1_seqs,
  team_3.2 = team_3.2_seqs,
  team_4 = team_4_seqs,
  team_5 = team_5_seqs,
  Iteam_6 = team_6_seqs
)


#Rename ids for simplicity
names(fasta_list$team_0) <- sub("_.*", "", names(fasta_list$team_0))
names(fasta_list$team_1) <- sub("_.*", "", names(fasta_list$team_1))
names(fasta_list$team_2) <- sub("_.*", "", names(fasta_list$team_2))
names(fasta_list$team_3.1) <- sub("_.*", "", names(fasta_list$team_3.1))
names(fasta_list$team_3.2) <- sub("_.*", "", names(fasta_list$team_3.2))
names(fasta_list$team_4) <- sub("_.*", "", names(fasta_list$team_4))
names(fasta_list$team_5) <- sub("_.*", "", names(fasta_list$team_5))
names(fasta_list$team_6) <- sub("_.*", "", names(fasta_list$team_6))

all_seqs <- Reduce(c, fasta_list)
names(all_seqs) <- sub(" .*", "", names(all_seqs))

writeXStringSet(
  all_seqs,
  "all_fungal_sequences.fasta",
  format = "fasta"
)

#BLAST----

system('"C:/Program Files/NCBI/blast-2.17.0+/bin/blastn.exe" -version')

query_fasta_path <- "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/query/all_fungal_sequences.fasta"

writeXStringSet(all_seqs, filepath = query_fasta_path, format = "fasta")
file.exists(query_fasta_path)

file.exists("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/db/fungi.ITS.fna")
system(
  '"C:/Program Files/NCBI/blast-2.17.0+/bin/makeblastdb.exe" -in "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/db/fungi.ITS.fna" -dbtype nucl -out "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/db/ITS_RefSeq_Fungi" -parse_seqids'
)

list.files("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/db/", pattern = "ITS_RefSeq_Fungi")

blast_cmd <- paste(
  '"C:/Program Files/NCBI/blast-2.17.0+/bin/blastn.exe"',
  '-query "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/query/all_fungal_sequences.fasta"',
  '-db "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/db/ITS_RefSeq_Fungi"',
  '-out "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/results/all_seqs_blast.tsv"',
  '-outfmt "6 qseqid sseqid pident length mismatch gapopen evalue bitscore stitle"',
  '-max_target_seqs 10',
  '-perc_identity 85',
  '-qcov_hsp_perc 60'
)

system(blast_cmd)
file.exists("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/results/all_seqs_blast.tsv")

#Blast results----
blast_results <- read.delim(
  "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/results/all_seqs_blast.tsv",
  header = FALSE,
  stringsAsFactors = FALSE
)
status <- system(blast_cmd)
status
file.info("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/results/all_seqs_blast.tsv")$size


system('"C:/Program Files/NCBI/blast-2.17.0+/bin/blastn.exe" -query "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/query/all_fungal_sequences.fasta" -db "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/db/ITS_RefSeq_Fungi" -out "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/results/all_seqs_blast.tsv" -outfmt 6 -max_target_seqs 1')

blast_results <- read.delim(
  "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/results/all_seqs_blast.tsv",
  header = FALSE,
  stringsAsFactors = FALSE
)

head(blast_results)

colnames(blast_results) <- c(
  "QueryID", "SubjectID", "PercIdentity", "AlignmentLength", "Mismatches", 
  "GapOpens", "QueryStart", "QueryEnd", "SubjectStart", "SubjectEnd", "Evalue", "BitScore"
)


top_hits <- blast_results %>%
  group_by(QueryID) %>%
  slice_max(BitScore, n = 1, with_ties = FALSE) %>%
  ungroup()

#Get species names----
library(taxize)

writeLines(
  unique(blast_results$SubjectID),
  "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/results/subject_ids.txt"
)

blast_results <- read.delim(
  "C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/results/all_seqs_blast.tsv",
  header = FALSE,
  stringsAsFactors = FALSE
)


colnames(blast_results) <- c(
  "QueryID","SubjectID","PercIdentity","AlignmentLength",
  "Mismatches","GapOpens","QueryStart","QueryEnd",
  "SubjectStart","SubjectEnd","Evalue","BitScore"
)
unique_subjects <- unique(blast_results$SubjectID)

blastdbcmd <- '"C:/Program Files/NCBI/blast-2.17.0+/bin/blastdbcmd.exe"'
db_path <- '"C:/Users/rlpit/OneDrive/Documents/R.Files/Galls/blast_work/db/ITS_RefSeq_Fungi"'

tax_lookup <- lapply(unique_subjects, function(id) {
  cmd <- paste(
    blastdbcmd,
    "-db", db_path,
    "-entry", id,
    '-outfmt "%a %t"'
  )
  
  res <- system(cmd, intern = TRUE)
  
  data.frame(
    SubjectID = id,
    Annotation = res,
    stringsAsFactors = FALSE
  )
})

tax_table <- do.call(rbind, tax_lookup)
blast_annotated <- blast_results %>%
  left_join(tax_table, by = "SubjectID")

blast_annotated <- blast_annotated %>%
  mutate(
    Species = sub("^[^ ]+ ", "", Annotation)
  )%>%
  mutate(Species= sub("^((\\S+\\s+){1}\\S+).*", "\\1", Species),
         Genus = sub(" .*", "", Species),)




#Join to gall master data----
setwd("C:/Users/rlpit/OneDrive/Documents/R.Files/Galls")
galls<-read.csv("gall_master_datasheet_v13.csv")
blast<-blast_annotated%>%
  mutate(sequence_id=QueryID,
         subject_id=SubjectID,
         p_id=PercIdentity,
         species=Species,
         genus=Genus)%>%
  select(sequence_id,subject_id,p_id,species,genus)%>%
  mutate(sequence_id=gsub("D-","",sequence_id))%>%
  mutate(sequence_id=gsub("G","0_",sequence_id))%>%
  mutate(sequence_id=gsub("_Assembly_consensus_sequence","",sequence_id))%>%
  mutate(sequence_id=gsub("D_","",sequence_id))%>%
  mutate(sequence_id=gsub("-","_",sequence_id))

together<-galls%>%
  left_join(blast,by="sequence_id")

#Grab nucleotide sequence from fasta files to add to spreadsheet----

team_0_seq_df <- data.frame(
  sequence_id = names(team_0_seqs),
  sequence = as.character(team_0_seqs),
  stringsAsFactors = FALSE
)
team_1_seq_df <- data.frame(
  sequence_id = names(team_1_seqs),
  sequence = as.character(team_1_seqs),
  stringsAsFactors = FALSE
)

team_2_seq_df <- data.frame(
  sequence_id = names(team_2_seqs),
  sequence = as.character(team_2_seqs),
  stringsAsFactors = FALSE
)
team_3.1_seq_df <- data.frame(
  sequence_id = names(team_3.1_seqs),
  sequence = as.character(team_3.1_seqs),
  stringsAsFactors = FALSE
)
team_3.2_seq_df <- data.frame(
  sequence_id = names(team_3.2_seqs),
  sequence = as.character(team_3.2_seqs),
  stringsAsFactors = FALSE
)
team_4_seq_df <- data.frame(
  sequence_id = names(team_4_seqs),
  sequence = as.character(team_4_seqs),
  stringsAsFactors = FALSE
)
team_5_seq_df <- data.frame(
  sequence_id = names(team_5_seqs),
  sequence = as.character(team_5_seqs),
  stringsAsFactors = FALSE
)
team_6_seq_df <- data.frame(
  sequence_id = names(team_6_seqs),
  sequence = as.character(team_6_seqs),
  stringsAsFactors = FALSE
)

all_seqs_df<-rbind(team_0_seq_df,team_1_seq_df,team_2_seq_df,team_3.1_seq_df,team_3.2_seq_df,team_4_seq_df,team_5_seq_df,team_6_seq_df)
rownames(all_seqs_df) <- NULL
all_seqs_df<-all_seqs_df%>%
  mutate(sequence_id=gsub("D-","",sequence_id))%>%
  mutate(sequence_id=gsub("G","0_",sequence_id))%>%
  mutate(sequence_id=sub("_Assembly_consensus_sequence.*$","",sequence_id))%>%
  mutate(sequence_id=gsub("D_","",sequence_id))%>%
  mutate(sequence_id=gsub("-","_",sequence_id))

together<-together%>%
  left_join(all_seqs_df, by="sequence_id")%>%
  select(-genus)

write.csv(together,"galls_with_sequences.csv")

                   


#Alternative online blasting----

# Install packages if needed
library(rentrez)
library(xml2)
library(tidyverse)

# ---- 1. Load your sequences ----
# Assume CSV has columns: sequence_id, sequence
seq_df <- all_seqs_df

# Make sure your column names match
# head(seq_df)
# sequence_id | sequence

# ---- 2. Function to query NCBI BLAST ----
blast_online <- function(seq, program = "blastn", database = "nt") {
  # Submit BLAST search via NCBI BLAST API
  # Using POST via NCBI's Blast.cgi
  library(httr)
  
  base_url <- "https://blast.ncbi.nlm.nih.gov/Blast.cgi"
  
  # Submit query
  res <- POST(
    url = base_url,
    body = list(
      CMD = "Put",
      PROGRAM = program,
      DATABASE = database,
      QUERY = seq,
      FORMAT_TYPE = "XML"
    )
  )
  
  # Parse RID from response
  content_text <- content(res, as="text")
  rid <- sub(".*RID = ([A-Z0-9]+).*", "\\1", content_text)
  
  if(length(rid) == 0 || rid == "") return(NA)
  
  # Poll for results (wait until ready)
  Sys.sleep(5)  # initial wait
  
  repeat {
    check <- GET(base_url, query = list(CMD = "Get", FORMAT_TYPE = "XML", RID = rid))
    xml_text <- content(check, as="text")
    
    # Check if ready
    if(!grepl("Status=WAITING", xml_text) & !grepl("Status=UNKNOWN", xml_text)) break
    Sys.sleep(3)
  }
  
  # Parse XML
  xml_doc <- read_xml(xml_text)
  
  # Get first hit info
  hit_node <- xml_find_first(xml_doc, ".//Hit")
  
  if(is.na(hit_node)) return(NA)
  
  hit_def <- xml_text(xml_find_first(hit_node, "Hit_def"))
  hit_acc <- xml_text(xml_find_first(hit_node, "Hit_accession"))
  hit_identity <- xml_text(xml_find_first(hit_node, ".//Hsp_identity"))
  hit_hsp_len <- xml_text(xml_find_first(hit_node, ".//Hsp_align-len"))
  
  # Calculate percent identity
  pct_id <- as.numeric(hit_identity) / as.numeric(hit_hsp_len) * 100
  
  return(data.frame(
    top_hit = hit_def,
    accession = hit_acc,
    pct_identity = round(pct_id, 2),
    stringsAsFactors = FALSE
  ))
}

# ---- 3. Run BLAST for each sequence ----
results <- lapply(1:nrow(seq_df), function(i) {
  cat("Querying sequence", i, "/", nrow(seq_df), "\n")
  Sys.sleep(2)  # polite delay to avoid NCBI throttling
  res <- try(blast_online(seq_df$sequence[i]))
  if(inherits(res, "try-error")) res <- data.frame(top_hit=NA, accession=NA, pct_identity=NA)
  cbind(sequence_id = seq_df$sequence_id[i], res)
})

# Combine into single data frame
blast_results <- bind_rows(results)

# ---- 4. Merge with your original metadata ----
final_df <- left_join(seq_df, blast_results, by = "sequence_id")

# ---- 5. Export ----
write.csv(final_df, "sequences_with_online_blast.csv", row.names = FALSE)





#Data combining------
sequences<-read.csv("galls_with_sequences.csv")%>%
  select(sequence_id,sequence)%>%
  filter(sequence_id!="")%>%
  filter(sequence_id!="3_04"& sequence_id!="4_24"&sequence_id!="4_28")
master_gall_data<-read.csv("gall_master_datasheet_v13.csv")%>%
  select(-sequence)
combined<-left_join(master_gall_data,sequences, by="sequence_id")
write.csv(combined,"galls_with_sequences_v5.csv")













