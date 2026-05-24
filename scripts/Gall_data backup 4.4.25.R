#04.04.25 Gall data analysis by Rachel


#set spreadsheet to variable named "data"
data <- read.csv("./Data/12.10.24_gall_data.csv")
data

library(ggplot2)


#Determines unique Species ID
unique(data$Species.ID)

#Determines amount of unique Species ID
length(unique(data$Species.ID))



#Species in Gall body
Gal<- unique(data$Species.ID[data$Host.substrate == "Gall body; K. rileyi"])
Gal

#Species in Capello
Cap<- unique(data$Species.ID[data$Host.substrate == "Capello; K. rileyi"])
Cap

#Species in Not Galled leaves
NG<- unique(data$Species.ID[data$Host.substrate == "Not Galled leaf; Q. rubra"])
NG

#Species in Galled leaves
G<- unique(data$Species.ID[data$Host.substrate == "Galled leaf; Q. rubra"])
G

#Makes a graph that shows the quantity of unique isolates per host.substrate
table<-data.frame(Host.substrate= c("Gal","Cap","NG","G"), Unique.isolates= c(length(Gal), length(Cap), length(NG), length(G)))
table
ggplot(table, aes(x= Host.substrate, y= Unique.isolates, fill=Host.substrate)) + geom_bar(stat="identity") + 
         scale_fill_manual(values=c("Gal"="orange","Cap"="red", "NG"="purple", G="green"))+ 
         labs(title="Unique Isolates per Host Substrate according to Genomic Data", x= "Host Substrate", y= "Unique Isolates")+theme_minimal()

#Unique species (Ugal) in Galls (Gall body & Capello) Filters out species found in oak leaves
Ugal<-c(c(Gal,Cap)[!c(Gal,Cap) %in% c(NG,G)])
Ugal

#Unique species (Uoak) in oak leaves (Not galled & Galled) Filters out species found in galls
Uoak<-c(c(NG,G)[!c(NG,G) %in% c(Gal,Cap)])
Uoak

#Shared species within galls and oak leaves
sfungi<-c(c(Gal,Cap)[c(Gal,Cap) %in% c(NG,G)])
sfungi



#Phylogeny analysis
phydata<-read.csv("./Data/04.04.25_sequenced_phylogeny.csv")
phydata

#Looks at phylum, class, order, family and genus level diversity in galls, kapellos, NG leaves, and G leaves
#phy, cla, ord, fam, and gen abbreviated for variables and paired with gal, cap, NG, and G.

#phylum:
phygal<- unique(phydata$phylum[phydata$host=="Gall body; K. rileyi"])
phygal

phycap<- unique(phydata$phylum[phydata$host=="Capello; K. rileyi"])
phycap

phyG<-unique(phydata$phylum[phydata$host=="Galled leaf; Q. rubra"])
phyG

phyNG<-unique(phydata$phylum[phydata$host=="Not Galled leaf; Q. rubra"])
phyNG


#class:
clagal<- unique(phydata$class[phydata$host=="Gall body; K. rileyi"])
clagal

clacap<- unique(phydata$class[phydata$host=="Capello; K. rileyi"])
clacap

claG<-unique(phydata$class[phydata$host=="Galled leaf; Q. rubra"])
claG

claNG<-unique(phydata$class[phydata$host=="Not Galled leaf; Q. rubra"])
claNG

#order:
ordgal<- unique(phydata$order[phydata$host=="Gall body; K. rileyi"])
ordgal

ordcap<-unique(phydata$order[phydata$host=="Capello; K. rileyi"])
ordcap

ordG<-unique(phydata$order[phydata$host=="Galled leaf; Q. rubra"])
ordG

ordNG<-unique(phydata$order[phydata$host=="Not Galled leaf; Q. rubra"])
ordNG

#family:
famgal<-unique(phydata$family[phydata$host=="Gall body; K. rileyi"])
famgal

famcap<- unique(phydata$family[phydata$host=="Capello; K. rileyi"])
famcap

famG<-unique(phydata$family[phydata$host=="Galled leaf; Q. rubra"])
famG

famNG<-unique(phydata$family[phydata$host=="Not Galled leaf; Q. rubra"])
famNG

#genus:
gengal<-unique(phydata$genus[phydata$host=="Gall body; K. rileyi"])
gengal

gencap <-unique(phydata$genus[phydata$host=="Capello; K. rileyi"])
gencap

genG<-unique(phydata$genus[phydata$host=="Galled leaf; Q. rubra"])
genG

genNG<-unique(phydata$genus[phydata$host=="Not Galled leaf; Q. rubra"])
genNG

#Phylogeny unique to the gall
uphygal<-unique(c(c(phygal,phycap)[!c(phygal,phycap) %in% c(phyNG,phyG)]))
uphygal

uclagal<-unique(c(c(clagal,clacap)[!c(clagal,clacap) %in% c(claNG,claG)]))
uclagal

uordgal<-unique(c(c(ordgal,ordcap)[!c(ordgal,ordcap) %in% c(ordNG,ordG)]))
uordgal

ufamgal<-unique(c(c(famgal,famcap)[!c(famgal,famcap) %in% c(famNG,famG)]))
ufamgal

ugengal<-unique(c(c(gengal,gencap)[!c(gengal,gencap) %in% c(genNG,genG)]))
ugengal


#Phylogeny unique to oak leaves
uphyoak<-unique(c(c(phyNG,phyG)[!c(phyNG,phyG) %in% c(phygal,phycap)]))
uphyoak

uclaoak<-unique(c(c(claNG,claG)[!c(claNG,claG) %in% c(clagal,clacap)]))
uclaoak

uordoak<-unique(c(c(ordNG,ordG)[!c(ordNG,ordG) %in% c(ordgal,ordcap)]))
uordoak

ufamoak<-unique(c(c(famNG,famG)[!c(famNG,famG) %in% c(famgal,famcap)]))
ufamoak

ugenoak<-unique(c(c(genNG,genG)[!c(genNG,genG) %in% c(gengal,gencap)]))
ugenoak

#Phylogeny shared by galls and oak leaves
sphyfungi<-unique(c(c(phyNG,phyG)[c(phyNG,phyG) %in% c(phygal,phycap)]))
sphyfungi

sclafungi<-unique(c(c(claNG,claG)[c(claNG,claG) %in% c(clagal,clacap)]))
sclafungi

sordfungi<-unique(c(c(ordNG,ordG)[c(ordNG,ordG) %in% c(ordgal,ordcap)]))
sordfungi

sfamfungi<-unique(c(c(famNG,famG)[c(famNG,famG) %in% c(famgal,famcap)]))
sfamfungi

sgenfungi<-unique(c(c(genNG,genG)[c(genNG,genG) %in% c(gengal,gencap)]))
sgenfungi


#Attempting to visualize the phylogenetic diversity in a quantitative way
table2<-data.frame(phylogeny=c("phylum", "phylum", "phylum", "phylum", "class", "class", "class", "class",
                               "order", "order", "order", "order", "family", "family", "family", 'family',
                               "genus", "genus", "genus", "genus" ), host=c("gal", "cap", "G", "NG","gal", 
                                "cap", "G", "NG","gal", "cap", "G", "NG","gal", "cap", "G", "NG","gal", 
                                "cap", "G", "NG"),quantity=c(length(phygal),length(phycap), 
                                 length(phyG),length(phyNG),length(clagal),length(clacap),length(claG),length(claNG), 
                                 length(ordgal),length(ordcap),length(ordG),length(ordNG),length(famgal),length(famcap), 
                                 length(famG),length(famNG), length(gengal), length(gencap), length(genG), length(genNG)))


table2

dodge<-position_dodge(width = 0.9)
ggplot(table2, aes(x=interaction(host, phylogeny), y=quantity, fill=factor(phylogeny))) + 
geom_bar(stat = "identity", position = position_dodge())

#Does same as above but groups gall bodies and kapellos together and G leaves and NG leaves together and the numbers are representative of phylogeny unique to that 
table3<-data.frame(phylogeny=c("phylum", "phylum", "class", "class", "order", "order", "family", "family", "genus", "genus"), 
                   host=c("gall","leaf","gall", "leaf","gall","leaf","gall", "leaf","gall", "leaf"), quantity=c(length(uphygal), 
                           length(uphyoak), length(uclagal), length(uclaoak), length(uordgal), length(uordoak), length(ufamgal), 
                           length(ufamoak), length(ugengal), length(ugenoak)))
table3

#Better version of above:
table4<-data.frame(phylogeny=c("phylum", "phylum", "class", "class", "order", "order", "family", "family", "genus", "genus"), 
                   host=c("gall","leaf","gall", "leaf","gall","leaf","gall", "leaf","gall", "leaf"), quantity=c(length(phygal)+length(phycap), 
                        length(phyG)+length(phyNG),length(clagal)+length(clacap),length(claG)+length(claNG), 
                        length(ordgal)+length(ordcap),length(ordG)+length(ordNG),length(famgal)+length(famcap), 
                       length(famG)+length(famNG), length(gengal)+ length(gencap), length(genG)+ length(genNG)))
table4                   
ggplot(table4, aes(x=interaction(host, phylogeny), y=quantity, fill=factor(phylogeny))) + 
  geom_bar(stat = "identity", position = position_dodge())
#How do I make it non alphaebetical?, oh this is wrong because it adds together not on the basis if they're the same or not