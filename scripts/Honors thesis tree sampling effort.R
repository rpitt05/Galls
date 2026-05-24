#Honors thesis anlyses- sampling effort per tree?
#Rachel Pitt
#5/2/26



#Species richness from galls per tree:
richnesssp1.256 <- data %>%
  filter(data=="tree")%>%
  filter(substrate %in% c("kapello", "gall_body")) %>%
  group_by(tree) %>%
  summarise(richness = n_distinct(species[!is.na(species)]),
            .groups = "drop" #Makes sure 0 isolations are included
  )

mean(richnesssp1.256$richness)

ggplot(richnesssp1.256, aes(tree,richness,fill="forestgreen"))+
  geom_bar(stat="identity")+
  theme_classic()+
  theme(legend.position="none")+
  labs(title="Species Richness of galls pooled by Tree",
       x="Tree",
       y="Richness")



#How many galls per tree?
galls_per_tree <- data %>%
  filter(data=="tree")%>%
  distinct(tree, gall_id) %>%   # removes duplicate isolates from same gall
  group_by(tree) %>%
  summarise(n_galls = n(), .groups = "drop")

plot(richness~n_galls, data=richness_vs_sampling)

richness_vs_sampling <- richnesssp1.256 %>%
  left_join(galls_per_tree, by = "tree")


ggplot(richness_vs_sampling, aes(n_galls,richness))+geom_point()+theme_classic()+geom_smooth(method="lm")

samplingmod<-glm(richness~n_galls,data=richness_vs_sampling,family="poisson")
summary(samplingmod)
