#3.30.25 Gall data analysis by Rachel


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

