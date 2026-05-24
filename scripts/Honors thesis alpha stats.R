#Honors thesis statistics on sp richness
#Rachel Pitt
#4/25/26


library(tidyverse)

#All data taken from "Honors thesis analyses RICHNESS TWO.R"


#Checking assumptions for normality and variance: 
shapiro.test(richnesssp1$richness)
shapiro.test(richnesssp1.1$richness)
shapiro.test(richnesssp1.256$richness)

shapiro.test(richnesssp4$richness)
shapiro.test(richnesssp5$richness)
shapiro.test(richnesssp6$richness)
shapiro.test(richnesssp7$richness)

shapiro.test(richnessgen1$richness)
shapiro.test(richnessgen4$richness)
shapiro.test(richnessgen5$richness)
shapiro.test(richnessgen6$richness)
shapiro.test(richnessgen7$richness)


shapiro.test(richnessfam1$richness)
shapiro.test(richnessfam4$richness)
shapiro.test(richnessfam5$richness)
shapiro.test(richnessfam6$richness)
shapiro.test(richnessfam7$richness)

car::leveneTest(richness ~ substrate, data = richnesssp1)
car::leveneTest(richness ~ tree, data = richnesssp1.1)
car::leveneTest(richness ~ tree, data = richnesssp1.256)

car::leveneTest(richness ~ location, data = richnesssp4)
car::leveneTest(richness ~ location, data = richnesssp5)
car::leveneTest(richness ~ status, data = richnesssp6)
car::leveneTest(richness ~ location, data = richnesssp7)


car::leveneTest(richness ~ substrate, data = richnessgen1)
car::leveneTest(richness ~ location, data = richnessgen4)
car::leveneTest(richness ~ location, data = richnessgen5)
car::leveneTest(richness ~ status, data = richnessgen6)
car::leveneTest(richness ~ location, data = richnessgen7)


car::leveneTest(richness ~ substrate, data = richnessfam1)
car::leveneTest(richness ~ location, data = richnessfam4)
car::leveneTest(richness ~ location, data = richnessfam5)
car::leveneTest(richness ~ status, data = richnessfam6)
car::leveneTest(richness ~ location, data = richnessfam7)


#Wilcoxon rank sum test:
wilcox.test(richness ~ substrate, data = richnesssp1)
wilcox.test(richness ~ location, data = richnesssp4)
wilcox.test(richness ~ location, data = richnesssp5)
wilcox.test(richness ~ status, data = richnesssp6)
wilcox.test(richness ~ location, data = richnesssp7)

wilcox.test(richness ~ substrate, data = richnessgen1)
wilcox.test(richness ~ location, data = richnessgen4)
wilcox.test(richness ~ location, data = richnessgen5)
wilcox.test(richness ~ status, data = richnessgen6)
wilcox.test(richness ~ location, data = richnessgen7)

wilcox.test(richness ~ substrate, data = richnessfam1)
wilcox.test(richness ~ location, data = richnessfam4)
wilcox.test(richness ~ location, data = richnessfam5)
wilcox.test(richness ~ status, data = richnessfam6)
wilcox.test(richness ~ location, data = richnessfam7)


#Kruskal-Wallis test for trees predicting richness
kruskal.test(richness ~ tree, data = richnesssp1.1)
kruskal.test(richness ~ tree, data = richnesssp1.25)


kruskal.test(richness ~ tree, data = richnesssp1.256)
kruskal.test(richness ~ tree_inat, data = richnessgen1.25)
kruskal.test(richness ~ tree_inat, data = richnessfam1.25)






