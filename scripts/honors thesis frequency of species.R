#Honors thesis analyses frequency
#Rachel Pitt
#4/26/26


library(tidyverse)


#Data taken from honors thesis cmds TWO.R
data<-data%>%
  filter(!is.na(species))

#SPECIES--------------------------
#Tree data only
#Frequency per structure
freq <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  distinct(isolation_id, species, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  group_by(substrate, species) %>%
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
  select(substrate, species, rel_freq) %>%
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
  group_by(species) %>%
  summarise(max_freq = max(rel_freq)) %>%
  arrange(desc(max_freq)) %>%
  dplyr::slice(1:15) %>%
  pull(species)


ggplot(freq %>% filter(species %in% top_species),
       aes(x = species, y = rel_freq, fill = substrate)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_classic() +
  labs(
    title = "Frequency of fungal species in tree galls",
    x = "Species",
    y = "Proportion"
  )


#Ground data only
#Frequency overall
# Ground data only
freq_ground <- data %>%
  filter(data == "ground") %>%
  filter(substrate == "gall_body") %>%
  distinct(gall_id, species, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  group_by(species) %>%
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
  pull(species)

ggplot(freq_ground %>% filter(species %in% top_species),
       aes(x = reorder(species, rel_freq), y = rel_freq)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  theme_classic() +
  labs(
    title = "Frequency of fungal species in ground galls",
    x = "Species",
    y = "Proportion"
  )



#COMPARE TREE TO GROUND
freq <- data %>%
  filter(substrate %in% c("gall_body", "kapello")) %>%  # keep only gall structures
  filter(!is.na(species) & species != "") %>%
  distinct(isolation_id, species, .keep_all = TRUE) %>%
  mutate(presence = 1)

freq <- freq %>%
  group_by(data, species) %>%
  summarise(freq = sum(presence), .groups = "drop")

totals <- data %>%
  filter(substrate %in% c("gall_body", "kapello")) %>%
  distinct(isolation_id, data) %>%
  count(data, name = "n_structures")

freq <- freq %>%
  left_join(totals, by = "data") %>%
  mutate(rel_freq = freq / n_structures)

freq_wide <- freq %>%
  select(data, species, rel_freq) %>%
  pivot_wider(names_from = data, values_from = rel_freq, values_fill = 0) %>%
  mutate(diff = tree - ground)

freq_wide %>%
  arrange(desc(diff))

freq_wide %>%
  arrange(diff)

top_species <- freq %>%
  group_by(species) %>%
  summarise(max_freq = max(rel_freq)) %>%
  arrange(desc(max_freq)) %>%
  dplyr::slice(1:15) %>%
  pull(species)

ggplot(freq %>% filter(species %in% top_species),
       aes(x = species, y = rel_freq, fill = data)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_classic() +
  labs(
    title = "Frequency of fungal species: Tree vs Ground galls",
    x = "Species",
    y = "Proportion of structures"
  )




#FOR LEAVES (POOLED)--------------
freq_leaf <- data %>%
  filter(data == "tree") %>%
  filter(substrate != "gall_body"&substrate!="kapello") %>%
  mutate(presence = 1) %>%
  group_by(species) %>%
  summarise(freq = sum(presence), .groups = "drop")



freq_leaf <- freq_leaf %>%
  mutate(rel_freq = freq / sum(freq))

freq_leaf %>%
  arrange(desc(rel_freq))

top_species <- freq_leaf %>%
  arrange(desc(rel_freq)) %>%
  dplyr::slice(1:15) %>%
  pull(species)

ggplot(freq_leaf %>% filter(species %in% top_species),
       aes(x = reorder(species, rel_freq), y = rel_freq)) +
  geom_col(fill = "forestgreen") +
  coord_flip() +
  theme_classic() +
  labs(
    title = "Frequency of fungal species in Leaves",
    x = "Species",
    y = "Proportion"
  )




#FORE LEAVES SEPARATED BY HEALTHY/GALLED LEAVED
#Frequency per structure
freq <- data %>%
  filter(data=="tree")%>%
  filter(substrate != "gall_body"&substrate!="kapello") %>%
  mutate(presence = 1) %>%
  group_by(substrate, species) %>%
  summarise(freq = sum(presence), .groups = "drop")

#Normalize by number of substrates
totals <- data %>%
  filter(substrate %in% c("healthy_leaf", "galled_leaf")) %>%
  count(substrate, name = "n_structures")

freq <- freq %>%
  left_join(totals, by = "substrate") %>%
  mutate(rel_freq = freq / n_structures)

#Calc frequency + diff
freq_wide <- freq %>%
  select(substrate, species, rel_freq) %>%
  pivot_wider(names_from = substrate, values_from = rel_freq, values_fill = 0) %>%
  mutate(diff = healthy_leaf - galled_leaf)

#healthy
freq_wide %>%
  arrange(desc(diff))  

#galled
freq_wide %>%
  arrange(diff)  


#VISUALIZE:
top_species <- freq %>%
  group_by(species) %>%
  summarise(max_freq = max(rel_freq)) %>%
  arrange(desc(max_freq)) %>%
  dplyr::slice(1:15) %>%
  pull(species)


ggplot(freq %>% filter(species %in% top_species),
       aes(x = species, y = rel_freq, fill = substrate)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_classic() +
  labs(
    title = "Frequency of fungal species in tree galls",
    x = "Species",
    y = "Proportion"
  )

