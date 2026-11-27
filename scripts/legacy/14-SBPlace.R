
# install / load packages
install.packages("http://lereps.sciencespo-toulouse.fr/IMG/gz/places_0.2.3.tar.gz", repos = NULL, type = "source")
library(Places)
library(tidyverse)
library(igraph)



## Preparatory work on the edge list file
# Some coding is missing; I process only the uncoded entries
# Upload file
IndustSB_NLean <- read_csv("IndustSB_NLean.csv",
col_types = cols(CodOrg = col_character(),
CodOrg2 = col_character(), CodOrg3 = col_character()))
# I join with Institution_Coding
IndustSB_NLean2 <- left_join(IndustSB_NLean, Institution_Coding, by = "ID")
# I rename  the relevant columns
IndustSB_NLean2 <- IndustSB_NLean2 %>% rename(Type = Type.y)
IndustSB_NLean2 <- IndustSB_NLean2 %>% rename(CodOrg = CodOrg.y)
IndustSB_NLean2 <- IndustSB_NLean2 %>% rename(CodOrg2 = CodOrg2.y)
IndustSB_NLean2 <- IndustSB_NLean2 %>% rename(CodOrg3 = CodOrg3.y)
# I select only the relevant columns
IndustSB_NLean3 <- IndustSB_NLean2 %>% select(ID, Type, CodOrg, CodOrg2, CodOrg3, Source)
# Save results
write_csv(IndustSB_NLean3, "IndustSB_NLean3.csv")
# I integrated the results in 


## Start of the script for Places
# I started with the full IndustSB_Edge file with 6895 edges
# It included the meganodes which created very large places (by sets)
# Range goes 1-284 for Institutions and 1-139 for Persons
# I removed these meganodes as I did in my processing of the same files in Cytoscape for the IMHind data

## load leaned data
library(readr)
SBeL <- IndustSB_EdgeLean <- IndustSB_EdgeLean <- read_delim("IndustSB_EdgeLean.csv",
delim = ";", escape_double = FALSE, trim_ws = TRUE)

# SBeLhas 5230 edges

# Rename file
indedge2 <- SBeL
# Transform file into data frame
indedge2 <- as.data.frame(indedge2)
# Check nature of file
class(indedge2)
# Answer is [1] "data.frame"


# apply function "places"  - places(data, col.elements, col.sets)
# The two lines below are two different ways to write the script
Result <- places(data = indedge2, col.elements = "Name_Zh", col.sets = "Institution")
Result <- places(indedge2, "Name_Zh", "Institution") 
# 976 places 
# 2340 elements = persons and 614 sets = institutions

View(Result$PlacesData)
# PLacesData is one of the three elements in Result (with Data and Places)
# it gives the details of the produced data on Places
# Range goes 1-62 for Institutions and 1-127 for Persons

hist(Result$PlacesData$NbElements)
hist(Result$PlacesData$NbSets)
# For Sets the distribution shows a very high number of institutions with very few individuals
# For Elements the distribution shows a very high number of persons linked to very few institutions
# At this stage, it does not tell me much that I can interpret beyond the obvious

# Expe on filtered data to reduce number of institutions (inst > 7 persons)
# Do groupby for Per and Inst + Count 

# I filter the original edge data to retain institutions above a certain level and persons above 1
# count persons per institutions (institution frequency)
# The count below shows that the median is 5 for institutions and the mean is 8.50
ninst <- indedge2 %>% group_by(Institution) %>% count()
summary(ninst$n)
#    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#    1.000   2.000   5.000   8.504  11.000  92.000

# I do the same for persons
# The count below shows that the median is 1 for institutions and the mean is 2.224
# I have extremes that are not representative at all of the sample
# Basically my threshold is simply >1
ninst2 <- indedge2 %>% group_by(Name_Zh) %>% count()
summary(ninst2$n)
#  Min.    1st Qu. Median  Mean    3rd Qu.  Max. 
#  1.000   1.000   1.000   2.229   2.000 126.000   


indedge3 <- indedge2 %>% group_by(Institution) %>% add_tally()
indedge3 <- indedge3 %>% filter(n>1)
# indedge3 includes only the institutions with at least 2 mentions
# The range is 2-92
# 5082 rows

# count institutions per person
npers <- indedge3 %>% group_by(Name_Zh) %>% add_tally()
hist(npers$nn)
summary(npers$nn)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
# 1.00    1.00    4.00   15.1    13.0  118.0 
# I still have extremes that are not representative at all of the sample
# but I have a different distribution with a median at 4 and Mean at 15.13


# Transform indedge3 into a data frame
indedge3 <- as.data.frame(indedge3)
Result3 <- places(indedge3, "Name_Zh", "Institution") 
# 2265 elements and 466 sets
# 889 places
View(Result3$PlacesData)
# I have 598/897 places with 1 element and 1 set
# They represent unique configurations
# I have 313/897 places with 1 set and a varying number of elements
# They represent star-like networks around a single set


# I filter places with at least 2 elements and 2 sets 
result3df <- as.data.frame(Result3$PlacesData) 
nn3 <- result3df %>% filter(NbElements >1 & NbSets>1) 
#Save results
write_csv(nn3, "nn3.csv")
# I have 38 Places left


# apply k places 
Result3K3 <- kplaces(indedge3, "Name_Zh", "Institution", 3)
#  3 operates as a threshold tolerance for differences (namely there can be up to three different institutions apart from the common institutions)
# 875 places and 7 k-places have been identified
View(Result3K3$KPlacesData)
View(Result3K3$kPlaces)

#The places P221(1-4) P224(1-4) P231(1-4) are an ambiguous case


Result3K5 <- kplaces(indedge3, "Name_Zh", "Institution", 5)
#  5 operates as a tolerance for having at east 5 elements in common
# 1071 places and 3 k-places have been identified
View(Result3K5$KPlacesData)
View(Result3K5$kPlaces)

Result3K2 <- kplaces(indedge3, "Name_Zh", "Institution", 2)
#  3 operates as a threshold tolerance for differences (namely there can be up to three different institutions apart from the common institutions)
# 1071 places and 3 k-places have been identified
View(Result3K2$KPlacesData)
View(Result3K2$kPlaces)

#The places P0122(1-5) P0126(1-5) P0143(1-4) P0144(1-4) P0387(1-3) are an ambiguous case
#The places P0096(1-5) P0208(1-4) P0220(1-4) P0359(1-3) are an ambiguous case
#The places P0085(1-5) P0180(1-4) P0239(1-3) are an ambiguous case
#The places P0150(1-4) P0194(1-4) P0338(1-3) are an ambiguous case
#The places P0252(1-3) P0308(1-3) P0407(1-3) are an ambiguous case
#The places P0312(1-3) P0328(1-3) P0333(1-3) P0348(1-3) P0383(1-3) P0387(1-3) are an ambiguous case
#The places P0251(1-3) P0277(1-3) P0290(1-3) are an ambiguous case
#The places P0258(1-3) P0380(1-3) P0393(1-3) P0401(1-3) are an ambiguous case
#The places P0255(1-3) P0323(1-3) P0386(1-3) are an ambiguous case
#The places P0249(1-3) P0341(1-3) P0377(1-3) are an ambiguous case
#The places P0314(1-3) P0375(1-3) P0385(1-3) are an ambiguous case
#The places P0262(1-3) P0294(1-3) P0316(1-3) P0357(1-3) P0359(1-3) P0369(1-3) are an ambiguous case
#The places P0233(2-3) P0239(1-3) P0259(1-3) P0344(1-3) are an ambiguous case
#The places P0264(1-3) P0332(1-3) P0408(1-3) are an ambiguous case
#The places P0358(1-3) P0394(1-3) P0408(1-3) are an ambiguous case
#The places P0262(1-3) P0294(1-3) P0316(1-3) P0369(1-3) are an ambiguous case
#The places P0262(1-3) P0294(1-3) P0316(1-3) P0359(1-3) P0369(1-3) P0373(1-3) are an ambiguous case
#The places P0358(1-3) P0244(1-3) P0403(1-3) are an ambiguous case
#A total of 995 places and 41 k-places have been identified


### Return to original dataset based on the original edge list
resultdf <- as.data.frame(Result$PlacesData) # create dataframe from list of results
# Here I return to the original set of 1,600 Places
# I filter places with at least 2 elements and 2 sets 
nn2 <- resultdf %>% filter(NbElements >1 & NbSets>1) 
nn1 <- resultdf %>% filter(NbElements >1) 
# I filter by different criteria above
# nn2 selects Places that have at least 2 elements (Person) and 2 sets (Institution)
# I obtain a list of 81 Places
# nn1 selects Places that have at least 2 sets (Institution)
# I obtain a list of 560 Places

write_csv(resultdf, "resultdf.csv")
write_csv(nn2, "nn2.csv")
write_csv(nn1, "nn1.csv")

# plot 
ggplot(data = resultdf) + 
  geom_jitter(mapping = aes(x = NbElements, y = NbSets), width = 10, height = 10) 
# The graph shows the distribution by Sets (Inst) on the Y axis and Elements (Pers) on the X axis
# High concentration of Places near zero
# Fairly similar distribution along the x/y axis for the sets that have a higher number of elements or elements with many sets


ggplot(data = resultdf) +
  geom_boxplot(mapping = aes(x = as.factor(NbSets), y = NbElements))
# This graph plots the same data with Sets "as factor"
# I do ,not understand what is displayed here ???
# Why is the upper limit for Elements at 80+ (why not 155 as in resultdf1) ??
# What does the flat line on X indicate (144 =max. number of Sets in a Place)

ggplot(data = resultdf) +
  geom_boxplot(mapping = aes(x = as.factor(NbElements), y = NbSets))
# This graph plots the same data with Elements "as factor"
# I do ,not understand what is displayed here ???
# What does the flat line on X indicate (84 =max. number of Elements in a Place)


## atomize details
# split individuals (elements) and institutions (sets) - "-" as separator and remove special characters (-, {})
# List all places with their respective individuals and institutions under their proper name
split1 <- resultdf %>% mutate(PlaceDetail,
                              Person=str_extract(resultdf$PlaceDetail,"[^\\}]+\\}"),
                              Institution=str_extract(resultdf$PlaceDetail,"\\} - \\{.*")) %>% 
  mutate(Person = str_remove_all(Person,"\\}")) %>% 
  mutate(Person = str_remove_all(Person,"\\{")) %>% 
  mutate(Institution = str_remove_all(Institution,"\\} - \\{")) %>% 
  mutate(Institution = str_remove_all(Institution,"\\}")) 
write_csv(split1, "split1.csv")

# split multiple individuals = one row per individual  ";" as separator
# List all individuals with their respective places and set of institutions
# This "unlists" the data in Split1
split2 <- split1 %>% separate_rows(Person, sep=";")
write_csv(split2, "split2.csv")

# split multiple institutions = one row per institution ";" as separator
# List all individual institutions with their respective places and set of individuals
# This "unlists" the data in Split2
# This corresponds to the original edge list in terms of rows
split3 <- split2 %>% separate_rows(Institution, sep=";") 


## 

# projection places-places by institutions

# one-mode projection places-places (= set of individuals = individual affiliations) linked by the institutions in which they participated
# create adjacency matrix from Edgelist 
bimod<-table(Result$Edgelist$Places, Result$Edgelist$Set)
PlacesMat<-bimod %*% t(bimod)
diag(PlacesMat)<-0

# create one-mode projection of sets (institutions) linked by places (P*) (cf. Pizarro 2009)
bimod2<-table(Result$Edgelist$Set, Result$Edgelist$Places)
PlacesMat2<-bimod2 %*% t(bimod2)
diag(PlacesMat2)<-0

# build network from adjacency matrix with igraph
library(igraph)
Pla1Net<-graph_from_adjacency_matrix(PlacesMat, mode="undirected", weighted = TRUE)
Pla2Net<-graph_from_adjacency_matrix(PlacesMat2, mode="undirected", weighted = TRUE)

# transform into edge list to re-use in Cytoscape
edgelist1 <- as_edgelist(Pla1Net)
# export edge list and node list 
write.csv(edgelist1, "edgelist1.csv")
write.csv(resultdf, "nodelist1.csv")

# plot network as a graph with igraph
plot(Pla1Net, vertex.size = 5, vertex.label.color = "black", vertex.label.cex = 0.5)

# Customize size of vertices and ties with meaningful information 
# index size of vertices on the number of elements that each place contains
# index size of ties on the weight (number of institutions = sets) 

# Network of Places linked by Institutions
plot(Pla1Net, vertex.label.color = "black", vertex.label.cex = 0.9, 
     vertex.size = Result$PlacesData$NbElements*0.02, 
     edge.width=E(Pla1Net)$weight)
# Institutions linked by Places
plot(Pla2Net, vertex.label.color = "black", 
     vertex.label.cex = 0.7, 
     vertex.size = Result$PlacesData$NbSets*0.02, 
     edge.width=E(Pla2Net)$weight)




# Basic description 

Pla1Net 
summary(Pla1Net) # 1600 places, 31618 ties 
graph.density(Pla1Net) # 0.02471701
no.clusters(Pla1Net) # number of components (?) : 141
clusters(Pla1Net)$csize # size of components (one big connected component with 1419 nodes
table(E(Pla1Net)$weight) # edge weight 

# Edge weight:
#  1     2     3     4     5     6     7     8    10 
# 28168  2863   439    95    29    16     3     3     2 


# extract main component (MC = main component)
Pla1NetMC <- induced.subgraph(Pla1Net,vids=clusters(Pla1Net)$membership==1)
summary(Pla1NetMC) # 1419 nodes (places) 31575 edges 
# plot the main component: edge width has been set to equal the square root of weight edge attribute
plot(Pla1NetMC,vertex.color="red",
     vertex.label.color = "black", vertex.label.cex = 0.5, 
     edge.width=sqrt(E(Pla1NetMC)$weight),
     vertex.shape="circle",
     vertex.size=Result$PlacesData$NbElements*0.05)
# I have a graph with 10 distinctive places/groups of places
# I have larger nodes (red): why red = intercluster link; black = intracluster link What do they represent?

# Introduce measures of centrality
# Introduce cutpoints
# Clustering



# identify the higher density cores of the graph (degree)
table(graph.coreness(Pla1NetMC))
# focus on the more connected parts with a degree >2 
Pla1NetMCk2 <- induced.subgraph(Pla1NetMC,
                                vids=graph.coreness(Pla1NetMC)>2)
summary(Pla1NetMCk2) # 1202 nodes (places) and 31259 edges
# plot the core network
plot(Pla1NetMCk2,vertex.color="red",
     vertex.label.color = "black", vertex.label.cex = 0.5, 
     edge.width=sqrt(E(Pla1NetMC)$weight),
     vertex.shape="circle",
     vertex.size=0.5,
     main = "Core network of places (kcore>2)")
# I obtain a leaner network still with a few distinct groupings
# What do these groupings represent?


# Cutpoints 

# cut points 
articulation.points(Pla1Net) #102
articulation.points(Pla1NetMC) #95

cutpointsMC <- Pla1NetMC %>%
  articulation_points() %>%
  as.list() %>%
  names() %>%
  as.data.frame() %>%
  `colnames<-`("Cut.Points")

cutpointsMC <- cutpointsMC %>% rename(PlaceLabel = Cut.Points)
cutpointsMCjoin <- inner_join(cutpointsMC, resultdf, by = "PlaceLabel") # join with place detail

write_csv(cutpointsMCjoin, "cutpointsMCjoin.csv")

# Join with measures of centrality


### CENTRALITIES 

# Degree (normalized)
# What does normalization mean here : number of degree divided by total number of possible degrees
DegreeMC_n <- degree(Pla1NetMC, normalized = TRUE)
hist(DegreeMC_n)
table(DegreeMC_n)


# Eigenvector Centrality
EigMC <- evcent(Pla1NetMC)$vector
hist(EigMC)

# Hubs and Authorities (prominence)
HubMC <- hub.score(Pla1NetMC)$vector
AuthorityMC <- authority.score(Pla1NetMC)$vector
hist(HubMC)
hist(AuthorityMC)

# Closeness 
ClosenessMC <- closeness(Pla1NetMC)
hist(ClosenessMC)

# Betweenness
BetweennessMC <- betweenness(Pla1NetMC)
hist(BetweennessMC)


# compile all centrality measures in the same dataframe (main component only)
centralitiesMC <- cbind(DegreeMC_n, EigMC, BetweennessMC, ClosenessMC)
centralitiesMCdf <- as.data.frame(centralitiesMC)
# convert row names into column variables (PlaceLabel)
centralitiesMCdf <- tibble::rownames_to_column(centralitiesMCdf, "PlaceLabel")
# join with place detail (placedetails2)
centralitiesMC2 <- inner_join(placedetails2, centralitiesMCdf) # Need to create my own placedetails2 file to add attributes
# select variables for PCA
centralitiesMC2pca<- select(centralitiesMC2, -c(PlaceNumber, NbElements, NbSets, PlaceDetail))
centralitiesplacespca <- tibble::column_to_rownames(centralitiesMC2pca, "PlaceLabel")

# apply PCA 
library(FactoMineR)
library(Factoshiny)

Factoshiny(centralitiesplacespca)


# transform NbSets and Nb Elements into categorical (factor) variables
# NbSets: 2 categories: >20 ; <20
centralitiesMC2 <- within(centralitiesMC2, {
  NbSets.cat <- NA # need to initialize variable
  NbSets.cat[NbSets < 20] <- "<20"
  NbSets.cat[NbSets >= 20] <- "20+"
} )
centralitiesMC2$NbSets.cat <- factor(centralitiesMC2$NbSets.cat, levels = c("<20", "20+"))
# NbElements: >15 ; <15
centralitiesMC2 <- within(centralitiesMC2, {
  NbElements.cat <- NA # need to initialize variable
  NbElements.cat[NbElements < 15] <- "<15"
  NbElements.cat[NbElements >= 15] <- "15+"
} )
centralitiesMC2$NbElements.cat <- factor(centralitiesMC2$NbElements.cat, levels = c("<15", "15+"))
# select variables for PCA
centralitiesMC2pca <- select(centralitiesMC2, -c(PlaceNumber, NbElements, NbSets, PlaceDetail))
centralitiesMC2pca2 <- tibble::column_to_rownames(centralitiesMC2pca, "PlaceLabel") 

# save/export results
write.csv(centralitiesMC2pca2, file="centralitiesMC2pca2.csv")

Factoshiny(centralitiesMC2pca2)

# Describe basic results here
res.PCA<-PCA(centralitiesMC2pca2,ncp=4,quali.sup=c(5,6),graph=FALSE)
res.HCPC<-HCPC(res.PCA,nb.clust=3,consol=FALSE,graph=FALSE)
summary(res.HCPC)

# No idea what this means (above) ???

### Clustering

#Apply “Louvain” algorithm on the whole network and on the main component only:
lvcMC <- cluster_louvain(Pla1NetMC) # main component only 

#Inspect results
print(lvcMC) # 10 groups, modularity score: 0.36

#Communities sizes
sizes(lvcMC)
# I have 13 clusters with a number of Places ranging from 6 to 251

#Distribution of communities according to their sizes
par(mfrow = c(2, 1))

# What does the above do: creates 2 columns for 1 line

hist(sizes(lvcMC), main = "Communities sizes in main component") # histogram showing size distribution 

par(mfrow = c(1, 1))


#Store membership data:

# Main component 
LouvMC <- data.frame(lvcMC$membership,
                     lvcMC$names)  %>% 
  group_by(lvcMC.membership) %>% 
  add_tally() 
# This adds the size of clusters
LouvMCdf <- LouvMC %>% rename(PlaceLabel = lvcMC.names)
LouvMCdf <- inner_join(result1df, LouvMCdf) 
# This adds place details
LouvMCdf <- LouvMCdf %>% rename(LouvainGroup = lvcMC.membership, GroupSize = n) %>%
  select(LouvainGroup, GroupSize, PlaceLabel, NbElements, NbSets, PlaceDetail)
# This reorder and simplifies the columns

# For markdown
library(DT)
datatable(LouvMCdf)

#Plot communities in the main component:

V(Pla1NetMC)$group <- LouvMC$lvcMC.membership
V(Pla1NetMC)$color <- LouvMC$lvcMC.membership # node color reflects group membership 
V(Pla1NetMC)$size <- Result1$PlacesData$NbElements # node size proportionate to number of elements (students) in each place

plot(lvcMC, Pla1NetMC, vertex.label=V(Pla1NetMC)$id,
     vertex.label.color = "black", 
     vertex.label.cex = 0.5, 
     vertex.size=1.8,
     main="Louvain Method (Main Component)")

##### export to cyto
# Join by place label: 

cyto <- inner_join(LouvMCdf, )

# This graph delimits the clusters in the Places data for the MC
#Ellipse and node colors reflect group membership. 
# Black ties represent intra-group links, red ties represent inter-group links. 
# Node sizes are proportionate to the number of elements (persons) in each place.

# I do not see much difference in the size of nodes ???
# I can see two colors for edges

#Extract communities:

glvc13 <- induced_subgraph(Pla1NetMC, V(Pla1NetMC)$group==13) 
glvc12 <- induced_subgraph(Pla1NetMC, V(Pla1NetMC)$group==12)
glvc11 <- induced_subgraph(Pla1NetMC, V(Pla1NetMC)$group==11) 
glvc10 <- induced_subgraph(Pla1NetMC, V(Pla1NetMC)$group==10) 
glvc9 <- induced_subgraph(Pla1NetMC, V(Pla1NetMC)$group==9)
glvc8 <- induced_subgraph(Pla1NetMC, V(Pla1NetMC)$group==8) 
glvc7 <- induced_subgraph(Pla1NetMC, V(Pla1NetMC)$group==7) 
glvc6 <- induced_subgraph(Pla1NetMC, V(Pla1NetMC)$group==6) 
glvc5 <- induced_subgraph(Pla1NetMC, V(Pla1NetMC)$group==5) 
glvc4 <- induced_subgraph(Pla1NetMC, V(Pla1NetMC)$group==4) 
glvc3 <- induced_subgraph(Pla1NetMC, V(Pla1NetMC)$group==3) 
glvc2 <- induced_subgraph(Pla1NetMC, V(Pla1NetMC)$group==2) 
glvc1 <- induced_subgraph(Pla1NetMC, V(Pla1NetMC)$group==1) 

# Plot the largest communities:

par(mfrow = c(3, 2))

par(mfrow = c(1, 1))

plot(glvc13, vertex.label=V(Pla1NetMC)$id,
     vertex.label.color = "black", 
     vertex.label.cex = 0.25, 
     vertex.size = degree(glvc13)*0.05, 
     main="Louvain Group 1 (XXX)")

plot(glvc1, vertex.label=V(Pla1NetMC)$id,
     vertex.label.color = "black", 
     vertex.label.cex = 0.25, 
     vertex.size = degree(glvc1)*0.05, 
     main="Louvain Group 1 (XXX)")

plot(glvc2, vertex.label=V(Pla1NetMC)$id,
     vertex.label.color = "black", 
     vertex.label.cex = 0.25, 
     vertex.size = degree(glvc1)*0.05, 
     main="Louvain Group 2 (XXXX)")

plot(glvc3, vertex.label=V(Pla1NetMC)$id,
     vertex.label.color = "black", 
     vertex.label.cex = 0.25, 
     vertex.size = degree(glvc3)*0.05,   
     main="Louvain Group 3 (XXXXX)")

plot(glvc4, vertex.label=V(Pla1NetMC)$id,
     vertex.label.color = "black", 
     vertex.label.cex = 0.25, 
     vertex.size = degree(glvc4)*0.05,   
     main="Louvain Group 2 (XX)")

plot(glvc5, vertex.label=V(Pla1NetMC)$id,
     vertex.label.color = "black", 
     vertex.label.cex = 0.25, 
     vertex.size = degree(glvc5)*0.05, 
     main="Louvain Group 5 (XXXXXX)")

plot(glvc6, vertex.label=V(Pla1NetMC)$id,
     vertex.label.color = "black", 
     vertex.label.cex = 0.25, 
     vertex.size = degree(glvc6)*0.05, 
     main="Louvain Group 6 (XXXXXXX)")

#Nodes colors reflect cluster membership. Nodes sizes are proportionate to degree centrality. Square nodes refer to cut points (nodes which removal would break down the network).


# Hypothesis: Filter by Louvain cluster


### Topographical metrics
# The next section relies on this tutorial [https://rpubs.com/pjmurphy/308024].

#General Descriptive Measures
#Order/Size

#Number of nodes (order)

nnod1 <- gorder(glvc1)
nnod2 <- gorder(glvc2)
nnod3 <- gorder(glvc3)
nnod4 <- gorder(glvc4)
nnod5 <- gorder(glvc5)
nnod6 <- gorder(glvc6)
nnod7 <- gorder(glvc7)

order <- c(nnod1, nnod2, nnod3, nnod4, nnod5, nnod6, nnod7)
order
## [1] 251 228 165 203 220 119 124


#Number of edges (size)

nedg1 <- gsize(glvc1)
nedg2 <- gsize(glvc2)
nedg3 <- gsize(glvc3)
nedg4 <- gsize(glvc4)
nedg5 <- gsize(glvc5)
nedg6 <- gsize(glvc6)
nedg7 <- gsize(glvc7)

size <- c(nedg1, nedg2, nedg3, nedg4, nedg5, nedg6, nedg7)
size
## [1] 4875 2783 4041 1822 2284 2201  448


#Diameter What is the length of the longest geodesic, i.e. the longest path to join the most distant nodes in the network?

d1 <- diameter(glvc1) 
d2 <- diameter(glvc2)  
d3 <-diameter(glvc3) 
d4 <-diameter(glvc4)
d5 <-diameter(glvc5) 
d6 <-diameter(glvc6) 
d7 <-diameter(glvc7) 

diameter <- c(d1, d2, d3, d4, d5, d6, d7)
diameter
## [1] 6  8  7  8  6  6 12


#Cluster 7 () presents the largest diameter (6), which impedes or reduces circulations between places in the cluster. 
# Next we find clusters 1 (9), 2 and 4 (8)
# there are 2 clusters with a  diameter of 7 (3, 5)
# Finally 1 cluster with diameter of 5 which implies higher degree of mobility, more intense circulations between places in each cluster. Notice that there is no linear relation between the size and the diameter (Yale and Columbia have the same diameter, although the former is 3 times smaller than the latter).

#Average Distance

avdist1 <- average.path.length(glvc1) # 3 
avdist2 <- average.path.length(glvc2) # 6 
avdist3 <-average.path.length(glvc3) # 3 
avdist4 <-average.path.length(glvc4)# 3 
avdist5 <-average.path.length(glvc5) # 5
avdist6 <-average.path.length(glvc6) # 5
avdist7 <-average.path.length(glvc7) # 3

avpath <- c(avdist1, avdist2, avdist3, avdist4, avdist5, avdist6, avdist7)
avpath
## [1] 2.119904 2.728225 1.942498 2.581915 2.484516 2.066942 3.480068


#The maximum distance between places is to be found in clusters 7 (over 3) and 3 , 4 (over 2)
# Cluster 6 () presents the minimum diameter.

#Interconnectedness
#There are several options to measure interconnectedness

#Density

#How densely connected are the nodes in these networks?

ed1 <- edge_density(glvc1) # 0.84
ed2 <- edge_density(glvc2)  # 0.19
ed3 <-edge_density(glvc3)  # 0.82
ed4 <-edge_density(glvc4)  # 0.59
ed5 <-edge_density(glvc5)  # 0.14
ed6 <-edge_density(glvc6)  # 0.50
ed7 <-edge_density(glvc7)  # 0.55

density <- c(ed1, ed2, ed3, ed4, ed5, ed6, ed7)
density
## [1] 0.10395821 0.04860678 0.13545092 0.04696894 0.19188291 0.22156509 0.10054773

#Clusters  () and  () show higher densities (0.84 and 0.82 respectively). 
# Clusters  (),  () and  () show intermediate densities (between 0.5 and 0.6). 
# Clusters 2 () and 5 () present lower densities (less than 0.2).

#Average Degree

#How many ties do the nodes in these networks have, on average?

deg1 <- mean(degree(glvc1))  # 28
deg2 <-mean(degree(glvc2))  # 4
deg3 <-mean(degree(glvc3))  # 16
deg4 <-mean(degree(glvc4)) # 11
deg5 <-mean(degree(glvc5)) # 6
deg6 <-mean(degree(glvc6)) # 12
deg7 <-mean(degree(glvc7)) # 5

avdegree <- c(deg1, deg2, deg3, deg4, deg5, deg6, deg7)
avdegree
## [1] 32.746835 17.158192 36.978102 17.002755 49.505792 52.067797  7.138889

#The largest number of ties on average is to be found in cluster 


#Compactness/Breadth
#Is the network generally more spaced out or bunched up? Igraph offer no built-in function, so we need to write our own:

Name_of_New_Function <- function(arguments){
  some_value <- some_process_or_set_of_functions(arguments)
  return(some_value)
}

Compactness <- function(g) {
  gra.geo <- distances(g) ## get geodesics
  gra.rdist <- 1/gra.geo  ## get reciprocal of geodesics
  diag(gra.rdist) <- NA   ## assign NA to diagonal
  gra.rdist[gra.rdist == Inf] <- 0 ## replace infinity with 0
  # Compactness = mean of reciprocal distances
  comp.igph <- mean(gra.rdist, na.rm=TRUE) 
  return(comp.igph)
}

#Apply the function to our network’s main component (it is important to remove isolated nodes)

comp1 <- Compactness(glvc1) # 0.9142857
comp2 <- Compactness(glvc2) # 0.5080556
comp3 <- Compactness(glvc3) # 0.9031746
comp4 <- Compactness(glvc4) # 0.7912281
comp5 <- Compactness(glvc5) # 0.4751047
comp6 <- Compactness(glvc6) # 0.7161026
comp7 <- Compactness(glvc7) # 0.7703704

compactness <- c(comp1, comp2, comp3, comp4, comp5, comp6, comp7)
compactness
## [1] 0.4862634 0.3636867 0.4708972 0.3879134 0.5210030 0.5589614 0.3562947

#Lower values reflect that distances, on average, are shorter (more compact communities). 
# 5-California (0.47) (5) and 2-NYU-Princeton (0.5) are the most compact communities. 
# Higher values (less compact) are to be found in 1-Columbia (0.91) and 3-Pennsylvania (0.9).

#Transivity or balance (Clustering Coefficient)

#To what extent could we expect these communities to easily break down into subgroups? How many triangles can we find in each communities?

#Transitivity in the entire network and main component:

transitivity(Pla1NetMC) # main component = 0.4014283
## [1] 0.4014283

#Communities’ transitivities

trans1 <- transitivity(glvc1) # 0.9918694
trans2 <-transitivity(glvc2) # 0.6517572
trans3 <-transitivity(glvc3) # 0.9877676
trans4 <-transitivity(glvc4) # 0.951624
trans5 <-transitivity(glvc5) # 0.662531
trans6 <-transitivity(glvc6) # 0.9639922
trans7 <-transitivity(glvc7) # 0.8571429

transitivity <- c(trans1, trans2, trans3, trans4, trans5, trans6, trans7)
transitivity
## [1] 0.5186989 0.5153365 0.7293611 0.5262230 0.7856560 0.7047866 0.6751412

#Columbia (1), Pennsylvania (3), Harvard (6) and Chicago (4) are more likely to break down into subgroups 
# On the opposite, smaller clusters - NYU-Princeton (2), California (5), Yale (7) - are less likely to form subgroups.

#Dominance and Egalitarianism

# How dominated a network is by one or a few nodes?

# There are several options to analyze the degree of dominance/egalitarianism in a networ. The first option relies on centralization: Is the network dominated by one, or a few, central actors? The second option relies on standard deviation.

# For each method, we can compare several centralization metrics - degree, betweenness, closeness, or eigenvector. In the following example, we focus on eigenvector centrality:

eigen1 <- centr_eigen(glvc1)$centralization
eigen2 <- centr_eigen(glvc2)$centralization
eigen3 <- centr_eigen(glvc3)$centralization
eigen4 <- centr_eigen(glvc4)$centralization
eigen5 <- centr_eigen(glvc5)$centralization
eigen6 <- centr_eigen(glvc6)$centralization
eigen7 <- centr_eigen(glvc7)$centralization

dominance <- c(eigen1, eigen2, eigen3, eigen4, eigen5, eigen6, eigen7)
dominance
## [1] 0.7600191 0.8497787 0.7257807 0.8308162 0.6550279 0.6162975 0.7635380

#Based on eigenvector centrality, California is the most dominated by a central or central nodes among the seven groups under study. 
# On the opposite, Columbia is most “egalitarian” of all clusters.

#If you want to use other metrics:

# XXX (1)
centr_degree(glvc1)$centralization  # 0.1008403
## [1] 0.1008403
centr_betw(glvc1)$centralization # 0.05541575
## [1] 0.05541575
centr_clo(glvc1)$centralization # 0.1231642
## [1] 0.1231642
eigen1 <- centr_eigen(glvc1)$centralization # 0.08877289

# XXXX (7)
centr_degree(glvc7)$centralization # 0.3333333
## [1] 0.3333333
centr_betw(glvc7)$centralization # 0.3641975
## [1] 0.3641975
centr_clo(glvc7)$centralization # 0.4720594
## [1] 0.4720594
centr_eigen(glvc7)$centralization # 0.3448062
## [1] 0.3448062

#In the above example, we compare the largest (Columbia) and the smallest community (Yale). Yale is more dominated by a central node (or nodes) than is Columbia.

# The second option is standard deviation. We will not use it in this example, but we provide the code for those who are interested more specifically in this method:

# XXX (1)
sd(degree(glvc1))      # 8.468925
## [1] 8.468925
sd(betweenness(glvc1)) # 36.39355
## [1] 8.433657
sd(closeness(glvc1)) # 0.03096268
## [1] 0.003524615
sd(evcent(glvc1)$vector) # 0.2394552
## [1] 0.259046
# XXXX (7)
sd(degree(glvc7))      # 2.403701
## [1] 2.403701
sd(betweenness(glvc7)) # 4.848826
## [1] 4.848826
sd(closeness(glvc7)) # 0.01553289
## [1] 0.01553289
sd(evcent(glvc7)$vector) # 0.373184
## [1] 0.373184
#In the above example, we compare the largest (XXX) and the smallest community (XXXX) again. Based on standard deviation, Columbia is more dominated than Yale, except if we rely on eigenvector centrality as a measure.

#Homophily and Heterophily
#To what extent to similar nodes tend to group with each other? To compute homophily (or assortativity) index, we rely on the package assortnet

#Apply to the main component first:

library(assortnet)

adj=as_adjacency_matrix(Pla1NetMC, sparse=F) # first we convert the network into an adjacency matrix
assortment.continuous(adj, V(Pla1NetMC)$size) # we compute assortativity: 0.4327668 : the main component exhibits relatively high level of assortativity 
## $r
## [1] -0.03928414
#Compare communities’ homophily:

# Cluster 1 - XXX 
adj1=as_adjacency_matrix(glvc1, sparse=F)
homo1 <- assortment.continuous(adj1, V(glvc1)$size) # -0.02271899 : the Columbia community exhibits little homophily/assortativity  
# Cluster 2 - XXXX
adj2=as_adjacency_matrix(glvc2, sparse=F)
homo2 <-assortment.continuous(adj2, V(glvc2)$size) # 0.2580753 : higher level of assortativity/homophily
# Cluster 3 - XXXX
adj3=as_adjacency_matrix(glvc3, sparse=F)
homo3 <-assortment.continuous(adj3, V(glvc3)$size) # -0.09715678 : little assortativity/ homophily
# Cluster 4 - Chicago
adj4=as_adjacency_matrix(glvc4, sparse=F)
homo4 <-assortment.continuous(adj4, V(glvc4)$size) # 0.2602275 : higher level of assortativity


homophily <- c(homo1, homo2, homo3, homo4)
homophily
## $r
[1] -0.02825704

$r
[1] -0.03281929

$r
[1] -0.003037957

$r
[1] -0.01828074

#Harvard (6) shows the highest level of homophily. 
# Columbia (1) and Pennsylvania (3) show lower (negative) levels of homophily. 
# NYU-Princeton (2), Chicago (4), California (5) and Yale (7) show medium to high level of assortativity.

#Finally we compile these metrics in a single dataframe to facilitate comparisons:

order <- c(nnod1, nnod2, nnod3, nnod4, nnod5, nnod6, nnod7)
size <- c(nedg1, nedg2, nedg3, nedg4, nedg5, nedg6, nedg7)
diameter <- c(d1, d2, d3, d4, d5, d6, d7)
avpath <- c(avdist1, avdist2, avdist3, avdist4, avdist5, avdist6, avdist7)
density <- c(ed1, ed2, ed3, ed4, ed5, ed6, ed7)
avdegree <- c(deg1, deg2, deg3, deg4, deg5, deg6, deg7)
compactness <- c(comp1, comp2, comp3, comp4, comp5, comp6, comp7)
transitivity <- c(trans1, trans2, trans3, trans4, trans5, trans6, trans7)
dominance <- c(eigen1, eigen2, eigen3, eigen4, eigen5, eigen6, eigen7)
homophily <- c(homo1, homo2, homo3, homo4)
grouplabel <- c("Columbia", "NYU-Princeton", "Pennsylvania", "Chicago","California","Harvard","Yale")

louvain <- cbind(grouplabel, order, size, diameter, avpath, density, avdegree, compactness, transitivity, dominance, homophily) 
rownames(louvain) <- c("group1", "group2", "group3", "group4","group5","group6","group7")

louvain
##        grouplabel      order size diameter avpath   density   avdegree
## group1 "Columbia"      35    500  3        1.164706 0.8403361 28.57143
## group2 "NYU-Princeton" 25    59   6        2.456667 0.1966667 4.72    
## group3 "Pennsylvania"  21    173  3        1.180952 0.8238095 16.47619
## group4 "Chicago"       20    113  3        1.442105 0.5947368 11.3    
## group5 "California"    46    152  5        2.54686  0.1468599 6.608696
## group6 "Harvard"       26    165  5        1.738462 0.5076923 12.69231
## group7 "Yale"          10    25   3        1.488889 0.5555556 5       
##        compactness transitivity dominance  homophily   
## group1 0.9142857   0.9918694    0.08877289 -0.03242808 
## group2 0.5080556   0.6517572    0.6889985  -0.1287492  
## group3 0.9031746   0.9877676    0.1020316  -0.05587402 
## group4 0.7912281   0.951624     0.2684831  -0.06522839 
## group5 0.4751047   0.662531     0.7018355  -0.07855196 
## group6 0.7161026   0.9639922    0.3272328  -0.004078462
## group7 0.7703704   0.8571429    0.3448062  -0.1821561
#save results as a csv file

write.csv(louvain, file="louvain.csv") 


##Apply PCA

# prepare dataset
louvainpca <- cbind(order, size, diameter, avpath, density, avdegree, compactness, transitivity, dominance, homophily) 
rownames(louvainpca) <- c("1.Columbia", "2.NYU-Princeton", "3.Pennsylvania", "4.Chicago","5.California","6.Harvard","7.Yale")
write.csv(louvainpca, file="louvainpca.csv") 
louvainpca <- read.csv("~/Places/louvainpca.csv", row.names=1)
# load package 
library(FactoMineR)
library(factoextra)
# apply PCA
par(mfrow = c(2, 1))
res.PCA<-PCA(louvainpca,graph=FALSE)
plot.PCA(res.PCA,choix='var',habillage = 'contrib', title="PCA Graph of variables (Topographical metrics)")
