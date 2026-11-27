# multiplex networks with multiplex 

# load packages

library(tidyverse)
library(igraph)
library(multinet)

# load data 

# kinship network 

# edge list 

kinspouse_edge <- read_csv("Data/kinspouse_edge.csv",
                           col_types = cols(...1 = col_skip()))


# node attributes
node_attributes_all <- read_csv("Data/node_attributes_all.csv",
                                col_types = cols(...1 = col_skip()))


# create network 

g <- graph_from_data_frame(d=kinspouse_edge, directed = TRUE, vertices=(node_attributes_all))

# affiliation network 

imh17_org_zh_network_weighted <- read_csv("Data/imh17_org_zh_network_weighted.csv",
                                          col_types = cols(...1 = col_skip()))


affiliation_edge_all <- imh17_org_zh_network_weighted

# node list

affiliation_node_list <- read_csv("Data/affiliation_node_list.csv",
                                  col_types = cols(...1 = col_skip()))



# # students' attributes
# 
# student_attributes <- read_csv("Data/student_attributes.csv",
# col_types = cols(...1 = col_skip()))
# 
# 
# student_attributes <- student_attributes %>% 
#   rename(name = DISAMB_FullName_zh)

# select names present only in edge list 
edge_list_simple <- affiliation_edge_all %>% 
  select(name, ORG, n) %>% 
  rename (from = name, to = ORG, wght = n)

# create network of affiliations

g2mode <- graph_from_data_frame(d=edge_list_simple, directed = FALSE, vertices=(affiliation_node_list))

V(g2mode)$type <- bipartite_mapping(g2mode)$type       

# project into one mode networks 

# Projections

bn.pr <- bipartite.projection(g2mode)
bn.pr
bn.org <- bn.pr$proj1 # org to org 
bn.pers <- bn.pr$proj2 # pers to pers 

graph.density(bn.pers)
graph.density(bn.org)

# save.image("tsinghua_net.RData")

############   Remove attribute edges
g
g1 <- delete_edge_attr(g,"Relationship")
g1 <- delete_edge_attr(g1,"Directed")


bn.pers
g2 <- delete_edge_attr(bn.pers,"weight")

# Create an empty multinet object

clus <- ml_empty()

# add igraph layers
add_igraph_layer_ml(clus, g1, "kinship") 
add_igraph_layer_ml(clus,g2, "affiliation")

# propertiers of new multinet object 
clus
class(clus)
str(clus)
layers_ml(clus)

# plot 

# plot(clus, vertex.labels = NA) 

# summary 
summary(clus) ## fonctionne mais avec une erreur car affiliation n'est pas orienté donc dir devrait être égal à 0

# save.image("tsinghua.RData")
# load("tsinghua.RData")


### Test sur les réseaux avec attribut

clus2 <- ml_empty()

# faire des multigraphes avec une seule couche

# parenté
add_igraph_layer_ml(clus2, g, "kinship") 

summary(clus2)

# affiliation
clus3 <- ml_empty()
add_igraph_layer_ml(clus3, bn.pers, "affiliation")


summary(clus3)


## les deux fonctionnent mais ça n'a aucun intérêt

clus4 <- ml_empty()
add_igraph_layer_ml(clus4, g, "kinship") 
add_igraph_layer_ml(clus4, bn.pers, "affiliation")

# les fonctions de comparaison marche
layer_comparison_ml(clus4, method = "jeffrey.degree")
layer_comparison_ml(clus4, method="jaccard.actors")
layer_comparison_ml(clus4, method="jaccard.edges")


# mais le summary plante encore !!
# summary(clus4) #### toujours le crash


# essayer d'enregistrer dans le format ml et importer à nouveau...

write_ml(clus4, "tsinghua_multinet", format = "multilayer", aligned = FALSE)


clus5 <- read_ml("tsinghua_multinet", aligned = FALSE)

identical(clus4,clus5)

summary(clus5) ## plante encore....