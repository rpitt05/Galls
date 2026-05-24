#Honors thesis analyses indicator sp analysis
#Rachel Pitt
#4/26/26

library(indicspecies)

#Finding indicator species

#Just tree
dat_tree <- data %>%
  filter(data == "tree") %>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  filter(!is.na(species) & species != "") %>%
  distinct(isolation_id, species, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  pivot_wider(
    id_cols = c(isolation_id, substrate),
    names_from = species,
    values_from = presence,
    values_fill = 0
  )


mat <- dat_tree %>%
  select(-isolation_id, -substrate)

group <- dat_tree$substrate

ind_tree <- multipatt(mat, group, func = "IndVal.g", control = how(nperm = 999))
summary(ind_tree)


#Ground

dat_ground <- data %>%
  filter(data == "ground") %>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  filter(!is.na(species) & species != "") %>%
  distinct(gall_id, species, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  pivot_wider(
    id_cols = c(gall_id, status,location,age),
    names_from = species,
    values_from = presence,
    values_fill = 0
  )


mat <- dat_ground %>%
  select(-gall_id,-status,-location,-age)


#Interaction between predictors for indicator sp:
dat_ground <- dat_ground %>%
  mutate(group_combo = interaction(location, status, age, drop = TRUE))

ind_ground <- multipatt(mat, dat_ground$group_combo,
                        func = "IndVal.g",
                        control = how(nperm = 999))
summary(ind_ground)


#Single predictor:
group_ground <- dat_ground$location

ind_ground <- multipatt(mat, group_ground, func = "IndVal.g", control = how(nperm = 999))

summary(ind_ground)


#Tree vs ground
dat_tg <- data %>%
  filter(substrate %in% c("gall_body", "kapello")) %>%
  filter(!is.na(species) & species != "") %>%
  distinct(gall_id, species, .keep_all = TRUE) %>%
  mutate(presence = 1) %>%
  pivot_wider(
    id_cols = c(gall_id, data),
    names_from = species,
    values_from = presence,
    values_fill = 0
  )

mat <- dat_tg %>%
  select(-gall_id, -data)

group <- dat_tg$data

ind_tg <- multipatt(mat, group, func = "IndVal.g", control = how(nperm = 999))
summary(ind_tg)

tg_sig <- ind_tg$sign %>%
  as.data.frame() %>%
  mutate(species = rownames(ind_tg$sign)) %>%
  filter(p.value < 0.05)
