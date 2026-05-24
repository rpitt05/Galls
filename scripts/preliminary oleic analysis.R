#Oleic growth rate analysis
#Rachel Pitt
#3/21/26


#Packages
library(tidyverse)
library(lme4)

#Data
oleic<-read.csv("preliminary_oleic_assay_v1.csv")%>%
  filter(day!=6)

#Clean ids
oleic$id<-gsub("b","B",oleic$id)
oleic$id<-gsub("k","K",oleic$id)
oleic$id<-gsub("2_NL_1","2_NL.1",oleic$id)
oleic$id<-gsub("3_3_K.1","3_03_K.1",oleic$id)
oleic$id<-gsub("5_13_B.1 ","5_13_B.1",oleic$id)
oleic$id<-gsub("3_13_B.1","5_13_B.1",oleic$id)


#Clean treatments
oleic$treatment<-gsub("2%","2.00%",oleic$treatment)
oleic$treatment<-gsub("tweem","tween",oleic$treatment)
oleic$treatment<-gsub("0.07%","0.70%",oleic$treatment)

#Calculate area
oleic$area<-oleic$measurment_1*oleic$measurment_2

#Calculate growth rate
RGR<-function(i, f, t1, t2){
  (log(f)-log(i))/(t2-t1)
}
RGR(i=1,f=2,t1=1,t2=4)

#Order treatments for graphing
oleic$treatment<-factor(oleic$treatment, levels=c("PDA","tween","0.70%","1.40%","2.00%"))

#Subset
trichoderma<-filter(oleic, id=="0_06_B.2")
coprinellus<-filter(oleic, id=="1_07_K.1")
microsphaeropsis<-filter(oleic, id=="2_NL.1")
alternaria<-filter(oleic, id=="3_03_K.1")
aureobasidium<-filter(oleic, id=="3_14_B.1")
epicoccum<-filter(oleic, id=="4_08_K.2")
neocucurbitaria<-filter(oleic, id=="5_13_B.1")
cladosporium<-filter(oleic, id=="6_03_K.2")

#Graph area of growth per species on each day filled by treatment
ggplot(trichoderma, aes(as.factor(day), area, fill=treatment))+
  geom_bar(stat="identity", position="dodge")+
  theme_classic()+
  labs(title="trichoderma")

ggplot(coprinellus, aes(as.factor(day), area, fill=treatment))+
  geom_bar(stat="identity", position="dodge")+
  theme_classic()+
  labs(title="coprinellus")

ggplot(microsphaeropsis, aes(as.factor(day), area, fill=treatment))+
  geom_bar(stat="identity", position="dodge")+
  theme_classic()+
  labs(title="microsphaeropsis")

ggplot(alternaria, aes(as.factor(day), area, fill=treatment))+
  geom_bar(stat="identity", position="dodge")+
  theme_classic()+
  labs(title="alternaria")

ggplot(aureobasidium, aes(as.factor(day), area, fill=treatment))+
  geom_bar(stat="identity", position="dodge")+
  theme_classic()+
  labs(title="aureobasidium")

ggplot(epicoccum, aes(as.factor(day), area, fill=treatment))+
  geom_bar(stat="identity", position="dodge")+
  theme_classic()+
  labs(title="epicoccum")

ggplot(neocucurbitaria, aes(as.factor(day), area, fill=treatment))+
  geom_bar(stat="identity", position="dodge")+
  theme_classic()+
  labs(title="neocucurbitaria")

ggplot(cladosporium, aes(as.factor(day), area, fill=treatment))+
  geom_bar(stat="identity", position="dodge")+
  theme_classic()+
  labs(title="cladosporium")


#Visualize in a better way
ggplot(oleic, aes(day,log(area),color=id))+geom_point()+geom_smooth()

#Model 
mod1<-lmer(log(area)~day*treatment+(1|id), data=oleic)
summary(mod1)
mod2<-lm(log(area) ~ day * treatment * id,data=oleic)
summary(mod2)
mod3<-lmer(log(area)~day * treatment + (day|id),data=oleic)
summary(mod3)
