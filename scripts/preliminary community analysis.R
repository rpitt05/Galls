#Preliminary community analysis
#Rachel Pitt
#2/11/26-2/18/26

#Packages
library(tidyverse)

#Load data
galls<-read.csv("gall_master_datasheet_v16.csv")%>%
  mutate(structure_id=gsub(".$","",fungal_id))%>% #Create new column thats by structure but not fungus
  distinct(structure_id,species, .keep_all=TRUE) #Sort out repeated species per individual structure

sort(unique(galls$species))

ggplot(galls, aes(substrate,mean(unique(galls$species))))+geom_bar(stat="identity")

plot(galls$substrate,(length(galls$species)))

#I should do a PCOA community analysis by structure to see if species group together and
#if its actually by structure
#Would I do presence absence data for this? I don't think I necessarily have to

str(galls)

#Assessment of richness-----------
richness<-galls%>%
  filter(species!="")%>% #get rid of blanks
  filter(substrate=="kapello"|substrate=="gall_body")%>%
  group_by(structure_id,substrate)%>%
  summarise(n_species=n_distinct(species))

structure_richness<-richness%>%
  group_by(substrate)%>%
  summarise(mean_richness=mean(n_species),
            se=sd(n_species)/sqrt(n()))


ggplot(structure_richness, aes(substrate,mean_richness))+
  geom_col() +
  geom_errorbar(aes(ymin =mean_richness - se,
                    ymax = mean_richness + se),
                width = 0.2)

t.test(n_species ~ substrate, data = richness) 








communities<-galls%>%
  filter(substrate=="kapello"|substrate=="gall_body")%>%
  filter(species != "", !is.na(species)) %>% 
  group_by(structure_id, substrate, species) %>%
  summarise(abund = n(), .groups = "drop") %>%
  pivot_wider(names_from = species,
              values_from = abund,
              values_fill = 0)

meta <- communities %>% select(structure_id, substrate)
mat  <- communities %>% select(-structure_id, -substrate)

library(vegan)

dist_mat <- vegdist(mat, method = "bray")

adonis2(dist_mat ~ substrate, data = meta)

nmds <- metaMDS(mat, distance = "bray")

plot(nmds, type = "n")
points(nmds, display = "sites",
       col = as.factor(meta$substrate),
       pch = 19)

bd <- betadisper(dist_mat, meta$substrate)
anova(bd)
boxplot(bd)

install.packages("indicspecies")
library(indicspecies)

ind <- multipatt(
  mat,
  meta$substrate,
  func = "IndVal.g",
  control = how(nperm = 999)
)
summary(ind, indvalcomp = TRUE)
