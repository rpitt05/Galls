#Honors thesis results 3.0
#Rachel Pitt
#5/2/26


#Packages
library(tidyverse)

#Data
data<-read.csv("final_datasheet_v3.csv")%>%
  select(-X,-other_unite_id,-unite_accession,-species_unite,-perc_id,-align_length,-bitscore,-read_type,-species_morphological,-vsearch_cluster97,-ncbi_accession,-species_unite_by_hand)%>% #Don't need this metadata
  distinct(isolation_id,species_id, .keep_all=TRUE)%>% #Keep distinct
  mutate(age=as.factor(age),
         tree_inat=as.factor(tree_inat),
         tree=as.factor(tree),
         log=as.factor(log))%>%
  filter(species_id!="unkown_singleton")%>%
  filter(!is.na(species_id))%>%
  filter(substrate!="adult"& substrate!="larvae"&substrate!="seed")%>%
  filter(species_id!="unkown_singleton")


view(data)


#SPECIES------------------
#Tree data only
#Frequency per structure
freq <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  distinct(isolation_id, species_id, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  group_by(substrate, species_id) %>%
  summarise(freq = sum(presence), .groups = "drop")

#Normalize by number of substrates
totals <- data %>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  distinct(isolation_id, substrate) %>%
  count(substrate, name = "n_structures")

freq <- freq %>%
  left_join(totals, by = "substrate") %>%
  mutate(rel_freq = freq / n_structures)

#Calc frequency + diff
freq_wide <- freq %>%
  select(substrate, species_id, rel_freq) %>%
  pivot_wider(names_from = substrate, values_from = rel_freq, values_fill = 0) %>%
  mutate(diff = gall_body - kapello)

#GALL
freq_wide %>%
  arrange(desc(diff))  

#KAPELLO
freq_wide %>%
  arrange(diff)  


#VISUALIZE:
top_species <- freq %>%
  group_by(species_id) %>%
  summarise(max_freq = max(rel_freq)) %>%
  arrange(desc(max_freq)) %>%
  dplyr::slice(1:15) %>%
  pull(species_id)


ggplot(freq %>% filter(species_id %in% top_species),
       aes(x = species_id, y = rel_freq, fill = substrate)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "Species",
    y = "Proportion"
  )





#Ground data only
#Frequency overall
# Ground data only
freq_ground <- data %>%
  filter(data == "ground") %>%
  filter(substrate == "gall_body") %>%
  distinct(gall_id, species_id, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  group_by(species_id) %>%
  summarise(freq = sum(presence), .groups = "drop")

# Normalize by number of galls (NOT substrates)
n_galls <- data %>%
  filter(data == "ground", substrate == "gall_body") %>%
  distinct(gall_id) %>%
  nrow()

freq_ground <- freq_ground %>%
  mutate(rel_freq = freq / n_galls)

freq_ground %>%
  arrange(desc(rel_freq))

top_species <- freq_ground %>%
  arrange(desc(rel_freq)) %>%
  dplyr::slice(1:15) %>%
  pull(species_id)

ggplot(freq_ground %>% filter(species_id %in% top_species),
       aes(x = reorder(species_id, rel_freq), y = rel_freq)) +
  geom_col(fill = "darkslategray") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "Species",
    y = "Proportion"
  )



#FOR LEAVES (POOLED)--------------
freq_leaf <- data %>%
  filter(data == "tree") %>%
  filter(substrate != "gall_body"&substrate!="kapello") %>%
  mutate(presence = 1) %>%
  group_by(species_id) %>%
  summarise(freq = sum(presence), .groups = "drop")



freq_leaf <- freq_leaf %>%
  mutate(rel_freq = freq / sum(freq))

freq_leaf %>%
  arrange(desc(rel_freq))

top_species <- freq_leaf %>%
  arrange(desc(rel_freq)) %>%
  dplyr::slice(1:15) %>%
  pull(species_id)

ggplot(freq_leaf %>% filter(species_id %in% top_species),
       aes(x = reorder(species_id, rel_freq), y = rel_freq)) +
  geom_col(fill = "forestgreen") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "Species",
    y = "Proportion"
  )


#LEAVES VS GALLS (REL FREQS)

#Accounting for sample size:
leaf <- data %>%
  filter(substrate %in% c("healthy_leaf", "galled_leaf")) %>%
  filter(!is.na(species_id) & species_id != "") %>%
  distinct(species_id, isolation_id) %>%
  group_by(species_id) %>%
  summarise(leaf_n = n(), .groups = "drop")

gall <- data %>%
  filter(data == "tree") %>%
  filter(substrate!="kapello")%>%
  filter(!is.na(species_id) & species_id != "") %>%
  distinct(gall_id, species_id) %>%
  group_by(species_id) %>%
  summarise(gall_n = n(), .groups = "drop")

#normalize:
leaf <- leaf %>%
  mutate(leaf_rel = leaf_n / sum(leaf_n))

gall <- gall %>%
  mutate(gall_rel = gall_n / sum(gall_n))

#Look for differences
diff_table <- full_join(
  leaf %>% select(species_id, leaf_rel),
  gall %>% select(species_id, gall_rel),
  by = "species_id"
) %>%
  mutate(across(c(leaf_rel, gall_rel), ~replace_na(.x, 0))) %>%
  mutate(
    diff = gall_rel - leaf_rel,
    abs_diff = abs(diff)
  )

gall_enriched <- diff_table %>%
  arrange(desc(diff)) %>%
  select(species_id, gall_rel, leaf_rel, diff)

leaf_enriched <- diff_table %>%
  arrange(diff) %>%
  select(species_id, gall_rel, leaf_rel, diff)


#Differences in relative frequency:
strong_diff <- diff_table %>%
  filter(abs(diff) > 0.01) %>%
  arrange(desc(abs(diff)))


arrange(strong_diff)


plot_data <- strong_diff %>%
  slice_max(order_by = abs_diff, n = 15) %>%
  pivot_longer(
    cols = c(leaf_rel, gall_rel),
    names_to = "substrate",
    values_to = "rel_freq"
  )

ggplot(plot_data,
       aes(x = reorder(species_id, diff), y = rel_freq, fill = substrate)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "Species",
    y = "Relative frequency",
    fill = "Substrate"
  )


#Gall bodies of tree galls vs ground galls
#Frequency per gall body (by habitat)
freq <- data %>%
  filter(substrate == "gall_body") %>%             
  filter(data %in% c("tree", "ground")) %>%         
  filter(!is.na(species_id) & species_id != "") %>%
  distinct(isolation_id, species_id, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  group_by(data, species_id) %>%                   
  summarise(freq = sum(presence), .groups = "drop")

#Normalize by number of gall bodies per habitat
totals <- data %>%
  filter(substrate == "gall_body") %>%
  filter(data %in% c("tree", "ground")) %>%
  distinct(isolation_id, data) %>%                
  count(data, name = "n_structures")

freq <- freq %>%
  left_join(totals, by = "data") %>%
  mutate(rel_freq = freq / n_structures)

#Calc diff
freq_wide <- freq %>%
  select(data, species_id, rel_freq) %>%
  pivot_wider(names_from = data, values_from = rel_freq, values_fill = 0) %>%
  mutate(diff = tree - ground,
         abs_diff = abs(diff))

#Sort
#Common tree
freq_wide %>%
  arrange(desc(diff))   

#Common ground
freq_wide %>%
  arrange(diff)         

#Largest diffs
top_species <- freq_wide %>%
  arrange(desc(abs_diff)) %>%
  slice(1:15) %>%
  pull(species_id)

#Visualize
ggplot(freq %>% filter(species_id %in% top_species),
       aes(x = reorder(species_id, rel_freq), y = rel_freq, fill = data)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "Species",
    y = "Proportion",
    fill = "Habitat"
  )




#GENUS----------------------------------------------------
#Tree data only
#Frequency per structure
freq <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  distinct(isolation_id, genus, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  group_by(substrate, genus) %>%
  summarise(freq = sum(presence), .groups = "drop")

#Normalize by number of substrates
totals <- data %>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  distinct(isolation_id, substrate) %>%
  count(substrate, name = "n_structures")

freq <- freq %>%
  left_join(totals, by = "substrate") %>%
  mutate(rel_freq = freq / n_structures)

#Calc frequency + diff
freq_wide <- freq %>%
  select(substrate, genus, rel_freq) %>%
  pivot_wider(names_from = substrate, values_from = rel_freq, values_fill = 0) %>%
  mutate(diff = gall_body - kapello)

#GALL
freq_wide %>%
  arrange(desc(diff))  

#KAPELLO
freq_wide %>%
  arrange(diff)  


#VISUALIZE:
top_genus <- freq %>%
  group_by(genus) %>%
  summarise(max_freq = max(rel_freq)) %>%
  arrange(desc(max_freq)) %>%
  dplyr::slice(1:15) %>%
  pull(genus)


ggplot(freq %>% filter(genus %in% top_genus),
       aes(x = genus, y = rel_freq, fill = substrate)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "genus",
    y = "Proportion"
  )





#Ground data only
#Frequency overall
# Ground data only
freq_ground <- data %>%
  filter(data == "ground") %>%
  filter(substrate == "gall_body") %>%
  distinct(gall_id, genus, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  group_by(genus) %>%
  summarise(freq = sum(presence), .groups = "drop")

# Normalize by number of galls (NOT substrates)
n_galls <- data %>%
  filter(data == "ground", substrate == "gall_body") %>%
  distinct(gall_id) %>%
  nrow()

freq_ground <- freq_ground %>%
  mutate(rel_freq = freq / n_galls)

freq_ground %>%
  arrange(desc(rel_freq))

top_genus <- freq_ground %>%
  arrange(desc(rel_freq)) %>%
  dplyr::slice(1:15) %>%
  pull(genus)

ggplot(freq_ground %>% filter(genus %in% top_genus),
       aes(x = reorder(genus, rel_freq), y = rel_freq)) +
  geom_col(fill = "darkslategray") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "genus",
    y = "Proportion"
  )



#FOR LEAVES (POOLED)--------------
freq_leaf <- data %>%
  filter(data == "tree") %>%
  filter(substrate != "gall_body"&substrate!="kapello") %>%
  mutate(presence = 1) %>%
  group_by(genus) %>%
  summarise(freq = sum(presence), .groups = "drop")



freq_leaf <- freq_leaf %>%
  mutate(rel_freq = freq / sum(freq))

freq_leaf %>%
  arrange(desc(rel_freq))

top_genus <- freq_leaf %>%
  arrange(desc(rel_freq)) %>%
  dplyr::slice(1:15) %>%
  pull(genus)

ggplot(freq_leaf %>% filter(genus %in% top_genus),
       aes(x = reorder(genus, rel_freq), y = rel_freq)) +
  geom_col(fill = "forestgreen") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "genus",
    y = "Proportion"
  )


#LEAVES VS GALLS (REL FREQS)

#Accounting for sample size:
leaf <- data %>%
  filter(substrate %in% c("healthy_leaf", "galled_leaf")) %>%
  filter(!is.na(genus) & genus != "") %>%
  distinct(genus, isolation_id) %>%
  group_by(genus) %>%
  summarise(leaf_n = n(), .groups = "drop")

gall <- data %>%
  filter(data == "tree") %>%
  filter(!is.na(genus) & genus != "") %>%
  distinct(gall_id, genus) %>%
  group_by(genus) %>%
  summarise(gall_n = n(), .groups = "drop")

#normalize:
leaf <- leaf %>%
  mutate(leaf_rel = leaf_n / sum(leaf_n))

gall <- gall %>%
  mutate(gall_rel = gall_n / sum(gall_n))

#Look for differences
diff_table <- full_join(
  leaf %>% select(genus, leaf_rel),
  gall %>% select(genus, gall_rel),
  by = "genus"
) %>%
  mutate(across(c(leaf_rel, gall_rel), ~replace_na(.x, 0))) %>%
  mutate(
    diff = gall_rel - leaf_rel,
    abs_diff = abs(diff)
  )

gall_enriched <- diff_table %>%
  arrange(desc(diff)) %>%
  select(genus, gall_rel, leaf_rel, diff)

leaf_enriched <- diff_table %>%
  arrange(diff) %>%
  select(genus, gall_rel, leaf_rel, diff)

#Differences in relative frequency:
strong_diff <- diff_table %>%
  filter(abs(diff) > 0.01) %>%
  arrange(desc(abs(diff)))


arrange(strong_diff)


plot_data <- strong_diff %>%
  slice_max(order_by = abs_diff, n = 15) %>%
  pivot_longer(
    cols = c(leaf_rel, gall_rel),
    names_to = "substrate",
    values_to = "rel_freq"
  )

ggplot(plot_data,
       aes(x = reorder(genus, diff), y = rel_freq, fill = substrate)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "genus",
    y = "Relative frequency",
    fill = "Substrate"
  )

#Gall bodies of tree galls vs ground galls
#Frequency per gall body (by habitat)
freq <- data %>%
  filter(substrate == "gall_body") %>%             
  filter(data %in% c("tree", "ground")) %>%         
  filter(!is.na(genus) & genus != "") %>%
  distinct(isolation_id, genus, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  group_by(data, genus) %>%                   
  summarise(freq = sum(presence), .groups = "drop")

#Normalize by number of gall bodies per habitat
totals <- data %>%
  filter(substrate == "gall_body") %>%
  filter(data %in% c("tree", "ground")) %>%
  distinct(isolation_id, data) %>%                
  count(data, name = "n_structures")

freq <- freq %>%
  left_join(totals, by = "data") %>%
  mutate(rel_freq = freq / n_structures)

#Calc diff
freq_wide <- freq %>%
  select(data, genus, rel_freq) %>%
  pivot_wider(names_from = data, values_from = rel_freq, values_fill = 0) %>%
  mutate(diff = tree - ground,
         abs_diff = abs(diff))

#Sort
#Common tree
freq_wide %>%
  arrange(desc(abs_diff))   

#Common ground
freq_wide %>%
  arrange(diff)         

#Largest diffs
top_genus <- freq_wide %>%
  arrange(desc(abs_diff)) %>%
  slice(1:15) %>%
  pull(genus)

#Visualize
ggplot(freq %>% filter(genus %in% top_genus),
       aes(x = reorder(genus, rel_freq), y = rel_freq, fill = data)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "genus",
    y = "Proportion",
    fill = "Habitat"
  )





#FAMILY-------------------------------
#Tree data only
#Frequency per structure
freq <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  distinct(isolation_id, family, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  group_by(substrate, family) %>%
  summarise(freq = sum(presence), .groups = "drop")

#Normalize by number of substrates
totals <- data %>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  distinct(isolation_id, substrate) %>%
  count(substrate, name = "n_structures")

freq <- freq %>%
  left_join(totals, by = "substrate") %>%
  mutate(rel_freq = freq / n_structures)

#Calc frequency + diff
freq_wide <- freq %>%
  select(substrate, family, rel_freq) %>%
  pivot_wider(names_from = substrate, values_from = rel_freq, values_fill = 0) %>%
  mutate(diff = gall_body - kapello)

#GALL
freq_wide %>%
  arrange(desc(diff))  

#KAPELLO
freq_wide %>%
  arrange(diff)  


#VISUALIZE:
top_family <- freq %>%
  group_by(family) %>%
  summarise(max_freq = max(rel_freq)) %>%
  arrange(desc(max_freq)) %>%
  dplyr::slice(1:15) %>%
  pull(family)


ggplot(freq %>% filter(family %in% top_family),
       aes(x = family, y = rel_freq, fill = substrate)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "family",
    y = "Proportion"
  )





#Ground data only
#Frequency overall
# Ground data only
freq_ground <- data %>%
  filter(data == "ground") %>%
  filter(substrate == "gall_body") %>%
  distinct(gall_id, family, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  group_by(family) %>%
  summarise(freq = sum(presence), .groups = "drop")

# Normalize by number of galls (NOT substrates)
n_galls <- data %>%
  filter(data == "ground", substrate == "gall_body") %>%
  distinct(gall_id) %>%
  nrow()

freq_ground <- freq_ground %>%
  mutate(rel_freq = freq / n_galls)

freq_ground %>%
  arrange(desc(rel_freq))

top_family <- freq_ground %>%
  arrange(desc(rel_freq)) %>%
  dplyr::slice(1:15) %>%
  pull(family)

ggplot(freq_ground %>% filter(family %in% top_family),
       aes(x = reorder(family, rel_freq), y = rel_freq)) +
  geom_col(fill = "darkslategray") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "family",
    y = "Proportion"
  )



#FOR LEAVES (POOLED)--------------
freq_leaf <- data %>%
  filter(data == "tree") %>%
  filter(substrate != "gall_body"&substrate!="kapello") %>%
  mutate(presence = 1) %>%
  group_by(family) %>%
  summarise(freq = sum(presence), .groups = "drop")



freq_leaf <- freq_leaf %>%
  mutate(rel_freq = freq / sum(freq))

freq_leaf %>%
  arrange(desc(rel_freq))

top_family <- freq_leaf %>%
  arrange(desc(rel_freq)) %>%
  dplyr::slice(1:15) %>%
  pull(family)

ggplot(freq_leaf %>% filter(family %in% top_family),
       aes(x = reorder(family, rel_freq), y = rel_freq)) +
  geom_col(fill = "forestgreen") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "family",
    y = "Proportion"
  )


#LEAVES VS GALLS (REL FREQS)

#Accounting for sample size:
leaf <- data %>%
  filter(substrate %in% c("healthy_leaf", "galled_leaf")) %>%
  filter(!is.na(family) & family != "") %>%
  distinct(family, isolation_id) %>%
  group_by(family) %>%
  summarise(leaf_n = n(), .groups = "drop")

gall <- data %>%
  filter(data == "tree") %>%
  filter(!is.na(family) & family != "") %>%
  distinct(gall_id, family) %>%
  group_by(family) %>%
  summarise(gall_n = n(), .groups = "drop")

#normalize:
leaf <- leaf %>%
  mutate(leaf_rel = leaf_n / sum(leaf_n))

gall <- gall %>%
  mutate(gall_rel = gall_n / sum(gall_n))

#Look for differences
diff_table <- full_join(
  leaf %>% select(family, leaf_rel),
  gall %>% select(family, gall_rel),
  by = "family"
) %>%
  mutate(across(c(leaf_rel, gall_rel), ~replace_na(.x, 0))) %>%
  mutate(
    diff = gall_rel - leaf_rel,
    abs_diff = abs(diff)
  )

gall_enriched <- diff_table %>%
  arrange(desc(diff)) %>%
  select(family, gall_rel, leaf_rel, diff)

leaf_enriched <- diff_table %>%
  arrange(diff) %>%
  select(family, gall_rel, leaf_rel, diff)

#Differences in relative frequency:
strong_diff <- diff_table %>%
  filter(abs(diff) > 0.01) %>%
  arrange(desc(abs(diff)))


arrange(strong_diff)


plot_data <- strong_diff %>%
  slice_max(order_by = abs_diff, n = 15) %>%
  pivot_longer(
    cols = c(leaf_rel, gall_rel),
    names_to = "substrate",
    values_to = "rel_freq"
  )

ggplot(plot_data,
       aes(x = reorder(family, diff), y = rel_freq, fill = substrate)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "family",
    y = "Relative frequency",
    fill = "Substrate"
  )




#Gall bodies of tree galls vs ground galls
#Frequency per gall body (by habitat)
freq <- data %>%
  filter(substrate == "gall_body") %>%             
  filter(data %in% c("tree", "ground")) %>%         
  filter(!is.na(family) & family != "") %>%
  distinct(isolation_id, family, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  group_by(data, family) %>%                   
  summarise(freq = sum(presence), .groups = "drop")

#Normalize by number of gall bodies per habitat
totals <- data %>%
  filter(substrate == "gall_body") %>%
  filter(data %in% c("tree", "ground")) %>%
  distinct(isolation_id, data) %>%                
  count(data, name = "n_structures")

freq <- freq %>%
  left_join(totals, by = "data") %>%
  mutate(rel_freq = freq / n_structures)

#Calc diff
freq_wide <- freq %>%
  select(data, family, rel_freq) %>%
  pivot_wider(names_from = data, values_from = rel_freq, values_fill = 0) %>%
  mutate(diff = tree - ground,
         abs_diff = abs(diff))

#Sort
#Common tree
freq_wide %>%
  arrange(desc(abs_diff))   

#Common ground
freq_wide %>%
  arrange(diff)         

#Largest diffs
top_family <- freq_wide %>%
  arrange(desc(abs_diff)) %>%
  slice(1:15) %>%
  pull(family)

#Visualize
ggplot(freq %>% filter(family %in% top_family),
       aes(x = reorder(family, rel_freq), y = rel_freq, fill = data)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_classic() +
  labs(
    x = "family",
    y = "Proportion",
    fill = "Habitat"
  )



