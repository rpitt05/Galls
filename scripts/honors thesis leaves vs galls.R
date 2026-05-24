#Honors thesis anlyses comparing leaf to gall species
#Rachel Pitt
#4/26/26

library(tidyverse)

data<-read.csv("ultimate_datasheet_v10.csv")


#Accounting for sample size:
leaf <- data %>%
  filter(substrate %in% c("healthy_leaf", "galled_leaf")) %>%
  filter(!is.na(species) & species != "") %>%
  distinct(species, isolation_id) %>%
  group_by(species) %>%
  summarise(leaf_n = n(), .groups = "drop")

gall <- data %>%
  filter(data == "tree") %>%
  filter(!is.na(species) & species != "") %>%
  distinct(gall_id, species) %>%
  group_by(species) %>%
  summarise(gall_n = n(), .groups = "drop")

#normalize:
leaf <- leaf %>%
  mutate(leaf_rel = leaf_n / sum(leaf_n))

gall <- gall %>%
  mutate(gall_rel = gall_n / sum(gall_n))

#Look for differences
diff_table <- full_join(
  leaf %>% select(species, leaf_rel),
  gall %>% select(species, gall_rel),
  by = "species"
) %>%
  mutate(across(c(leaf_rel, gall_rel), ~replace_na(.x, 0))) %>%
  mutate(
    diff = gall_rel - leaf_rel,
    abs_diff = abs(diff)
  )

gall_enriched <- diff_table %>%
  arrange(desc(diff)) %>%
  select(species, gall_rel, leaf_rel, diff)

leaf_enriched <- diff_table %>%
  arrange(diff) %>%
  select(species, gall_rel, leaf_rel, diff)

#Differences in relative frequency:
strong_diff <- diff_table %>%
  filter(abs(diff) > 0.01) %>%
  arrange(desc(abs(diff)))


arrange(strong_diff)


plot_data <- strong_diff %>%
  pivot_longer(
    cols = c(leaf_rel, gall_rel),
    names_to = "substrate",
    values_to = "rel_freq"
  )

ggplot(plot_data,
       aes(x = reorder(species, diff), y = rel_freq, fill = substrate)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_classic() +
  labs(
    title = "Fungal species relative frequency of leaves and galls",
    x = "Species",
    y = "Relative frequency",
    fill = "Substrate"
  )




#COMPARING ACROSS THREE GROUPS------------------------\#---------------------------
# 1. LEAF FREQUENCY
#---------------------------
leaf <- data %>%
  filter(substrate %in% c("healthy_leaf", "galled_leaf")) %>%
  filter(!is.na(species) & species != "") %>%
  group_by(species) %>%
  summarise(leaf_n = n(), .groups = "drop")


#---------------------------
# 2. TREE GALL FREQUENCY
#---------------------------
tree <- data %>%
  filter(data == "tree") %>%
  filter(!is.na(species) & species != "") %>%
  distinct(gall_id, species) %>%
  group_by(species) %>%
  summarise(tree_n = n(), .groups = "drop")


#---------------------------
# 3. GROUND GALL FREQUENCY
#---------------------------
ground <- data %>%
  filter(data == "ground") %>%
  filter(!is.na(species) & species != "") %>%
  distinct(gall_id, species) %>%
  group_by(species) %>%
  summarise(ground_n = n(), .groups = "drop")


#---------------------------
# 4. COMBINE ALL HABITATS
#---------------------------
freq_table <- full_join(leaf, tree, by = "species") %>%
  full_join(ground, by = "species") %>%
  mutate(across(c(leaf_n, tree_n, ground_n), ~replace_na(.x, 0)))


#---------------------------
# 5. NORMALIZE (RELATIVE FREQUENCY)
#---------------------------
freq_table <- freq_table %>%
  mutate(
    leaf_rel = leaf_n / sum(leaf_n),
    tree_rel = tree_n / sum(tree_n),
    ground_rel = ground_n / sum(ground_n)
  )


#---------------------------
# 6. COMPUTE DIFFERENCES (PAIRWISE OPTIONS)
#---------------------------

freq_table <- freq_table %>%
  mutate(
    tree_vs_leaf = tree_rel - leaf_rel,
    ground_vs_tree = ground_rel - tree_rel,
    ground_vs_leaf = ground_rel - leaf_rel
  )

