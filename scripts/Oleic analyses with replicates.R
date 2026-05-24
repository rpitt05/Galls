#Oleic acid with 2 replicates
#Rachel Pitt
#4/21/26


#Library
library(tidyverse)
library(lme4)

#Data
rep1<-read.csv("oleic_acid_replicate_1.csv")%>%
  dplyr::rename(id=ID,
         measurment.2=measurement.2)%>%
  filter(treatment!="oleic")
rep2<-read.csv("oleic_acid_replicate_2.csv")%>%
  dplyr::rename(id=ID,
         measurment.2=measurement.2)
rep3<-read.csv("oleic_acid_replicate_3.csv")%>%
  dplyr::rename(id=ID,
         measurment.2=measurement.2,
         measurment.1=Measurement.1)

#Combine
oleic<-rbind(rep1,rep2,rep3)
view(oleic)

#Clean ids
oleic$id<-gsub("5_NL.2","5_NL_02",oleic$id)
oleic$id<-gsub("3_3_k.1","3_03_K.1",oleic$id)
oleic$id<-gsub("3_3_k.1","3_03_K.1 ",oleic$id)
oleic$id<-gsub("4_8_k.2","4_08_K.2",oleic$id)
oleic$id<-gsub("4_08_k.2","4_08_K.2",oleic$id)
oleic$id<-gsub("0_6_B.2","0_06_B.2",oleic$id)
oleic$id<-gsub("2_NL_1","2_NL.1",oleic$id)
oleic$id<-gsub("3_03_k.1","3_03_K.1",oleic$id)
oleic$id<-gsub("5_NL_4","5_NL.4",oleic$id)
oleic$id<-gsub("5_NL_02 ","5_NL.2",oleic$id)
oleic$id<-gsub("5_NL.02","5_NL.2",oleic$id)
oleic$id<-gsub("5_NL.1","2_NL.1",oleic$id)
oleic$id<-gsub("2_NL.2","5_NL.2",oleic$id)

#Clean treatment
oleic$treatment<-gsub("tweem","tween",oleic$treatment)
oleic$treatment<-gsub("0.9","0.7",oleic$treatment)

#Clean measurments
oleic$measurment.1<-gsub("N/A","",oleic$measurment.1)
oleic$measurment.1<-gsub("NA","",oleic$measurment.1)
oleic$measurment.2<-gsub("N/A","",oleic$measurment.2)
oleic$measurment.2<-gsub("NA","",oleic$measurment.2)
oleic$measurment.1<-as.numeric(oleic$measurment.1)
oleic$measurment.2<-as.numeric(oleic$measurment.2)

#Calculate area
oleic$area<-(oleic$measurment.1*oleic$measurment.2*3.14159)

#Order treatments for graphing
oleic$treatment<-factor(oleic$treatment, levels=c("PDA","tween","0.7","1.4","2"))

#Subset
trichoderma<-filter(oleic, id=="0_06_B.2")
microsphaeropsis<-filter(oleic, id=="2_NL.1")
alternaria1<-filter(oleic, id=="3_03_K.1")
aureobasidium<-filter(oleic, id=="3_14_B.1")
epicoccum<-filter(oleic, id=="4_08_K.2")
neocucurbitaria<-filter(oleic, id=="5_13_B.1")
alternaria2<-filter(oleic,id=="5_NL.2")
nigrospora<-filter(oleic,id=="5_NL.4")

#Graph per one
ggplot(trichoderma, aes(as.factor(day), log(area), color=treatment,group=treatment))+
  geom_point()+geom_smooth(se=FALSE)+
  theme_classic()+
  labs(title="trichoderma")

ggplot(microsphaeropsis, aes(as.factor(day), log(area), color=treatment,group=treatment))+
  geom_point()+geom_smooth(se=FALSE)+
  theme_classic()+
  labs(title="microsphaeropsis")

ggplot(alternaria1, aes(as.factor(day), log(area), color=treatment,group=treatment))+
  geom_point()+geom_smooth(se=FALSE)+
  theme_classic()+
  labs(title="alternaria1")

ggplot(alternaria2, aes(as.factor(day), log(area), color=treatment,group=treatment))+
  geom_point()+geom_smooth(se=FALSE)+
  theme_classic()+
  labs(title="alternaria2")

ggplot(aureobasidium, aes(as.factor(day), log(area), color=treatment,group=treatment))+
  geom_point()+geom_smooth(se=FALSE)+
  theme_classic()+
  labs(title="aureobasidium")

ggplot(epicoccum, aes(as.factor(day), log(area), color=treatment,group=treatment))+
  geom_point()+geom_smooth(se=FALSE)+
  theme_classic()+
  labs(title="epicoccum")

ggplot(neocucurbitaria, aes(as.factor(day), log(area), color=treatment,group=treatment))+
  geom_point()+geom_smooth(se=FALSE)+
  theme_classic()+
  labs(title="neocucurbitaria")

ggplot(nigrospora, aes(as.factor(day), log(area), color=treatment,group=treatment))+
  geom_point()+geom_smooth(se=FALSE)+
  theme_classic()+
  labs(title="nigrospora")

#Visualize in a better way
ggplot(oleic, aes(day,(area),color=id))+geom_point()+
  geom_smooth(se=FALSE)+theme_classic()

#Model
mod1<-lmer(log(area)~treatment*day*id+(1|replicate),data=oleic)

summary(mod1)

#Individual models:
mod2<-lmer(log(area)~treatment*day+(1|replicate),data=aureobasidium)
summary(mod2)

#Reduced model
mod_reduced <- lmer(log(area) ~ treatment * day + day * id + (1|replicate), data = oleic)



summary(mod_reduced)



