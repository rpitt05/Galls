#HOnors thesis alpha modeling
#Rachel Pitt
#4/30/26



#3.1 tree galls
richnesssp1

mod1<-glm(richness~substrate+ tree, data=richnesssp1,family="poisson")
summary(mod1)

#3.2 ground galls
richnesssp5

mod2<-glm(richness~location+status+age+tree,data=richnesssp5,family="poisson")
summary(mod2)


#3.3 all galls
richnesssp4

mod3<-glm(richness~location,data=richnesssp4,family="poisson")
summary(mod3)












