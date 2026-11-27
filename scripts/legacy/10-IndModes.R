# Script to transform two-mode to one-mode
install.packages("devtools")

# Install ProjectoR
devtools::install_github("mdlincoln/projectoR")

library(projectoR)
# Import data
bipartite_list <- data.frame(read.csv(file.choose(Industrialists_Edges)))
bipartite_list <- data.frame(Industrialists_Edges)

# Convert to one-mode network
onemode <- projectoR::project_table(bipartite_list, joining_col = "Institution")


# Save file 
write_csv(onemode, "onemode.csv")


# Convert to one-mode network

onemode2 <- projectoR::project_table(bipartite_list, joining_col = "Name_Zh")
# Save file 
write_csv(onemode2, "onemode2.csv")

# This script works, despite the "error" signs in the margin


library(dplyr)
library(stringr)
library(readr)
# I want to create two one-mode networks based solely on the FACT data
# Upload Ind_Nodes_lean
Ind_Nodes_Lean <- read_delim("Ind_Nodes_Lean.csv",
delim = ";", escape_double = FALSE, col_types = cols(...6 = col_skip(),
...7 = col_skip()), trim_ws = TRUE)
# Filter to catch only the FACT codes
Ind_Nodes_Fct1 <- Ind_Nodes_Lean %>% filter(str_detect(CodOrg3, "FACT"))
Ind_Nodes_Fct2 <- Ind_Nodes_Lean %>% filter(str_detect(CodOrg2, "FACT"))
Ind_Nodes_Fct <- bind_rows(Ind_Nodes_Fct2, Ind_Nodes_Fct1)
# I obtain a list of all the nodes coded as FACT

# I create an edge list by joining Ind_Nodes_Fct and Ind_Edges_Lean
# I need to do it in two rounds: persons, then institutions
# I create two distinct files with renamed columns
Ind_Edges_Per <- Ind_Edges_Lean %>% rename(ID = Name_Zh)
Ind_Edges_Ins <- Ind_Edges_Lean %>% rename(ID = Institution)
# I join these files with Ind_Nodes_Fct
Ind_Edges_Fct1 <- left_join(Ind_Nodes_Fct, Ind_Edges_Per)
Ind_Edges_Fct2 <- left_join(Ind_Nodes_Fct, Ind_Edges_Ins)
# I filter out in each case the irrelevant nodes
Ind_Edges_Fct1 <- Ind_Edges_Fct1 %>% filter(str_detect(Type, "PER"))
Ind_Edges_Fct2 <- Ind_Edges_Fct2 %>% filter(str_detect(Type, "ORG"))
# I need to re-align the columns to have all persons and all institutions in their respective columns
Ind_Edges_Fct2 <- Ind_Edges_Fct2 %>% rename(Institution = ID)
Ind_Edges_Fct2 <- Ind_Edges_Fct2 %>% rename(ID = Name_Zh)
# I re-order the columns
Ind_Edges_Fct2 <- Ind_Edges_Fct2 %>% select(ID, Type, CodOrg, CodOrg2, CodOrg3, Institution)
# I create the basic edge list
Ind_Edges_Fct <- bind_rows(Ind_Edges_Fct2, Ind_Edges_Fct1)
# I create the edge list for transformation into 1-mode networks
Ind_Fct <- Ind_Edges_Fct %>% select(ID, Institution)
Ind_Fct <- unique(Ind_Fct)
# Save file
write_csv(Ind_Fct, "Ind_Fct.csv")

# Create data import file
bipartite_list <- data.frame(Ind_Fct)
# Convert to one-mode network for persons
onemode3 <- projectoR::project_table(bipartite_list, joining_col = "Institution")
#Save file
write_csv(onemode3, "onePer.csv")
  
  
# Convert to one-mode network for Institutions
  onemode4 <- projectoR::project_table(bipartite_list, joining_col = "ID")
#Save file
write_csv(onemode4, "oneInst.csv")
    
### One-mode on IMH data

# Import data
bipartite_list <- data.frame(read.csv(file.choose(Edge47allbusi)))
bipartite_list <- data.frame(Edge47allbusi)

# Convert to one-mode network
onemode3 <- projectoR::project_table(bipartite_list, joining_col = "Institution")


# Save file 
write_csv(onemode3, "Edgebusi1mode.csv")


### One-mode on SB47 data

# Import data
bipartite_list <- data.frame(read.csv(file.choose(IndustSB_EdgeLean)))
IndustSB_EdgeLean <- IndustSB_EdgeLean %>% select(-len)
# Save file 

bipartite_list <- data.frame(IndustSB_EdgeLean)

# Convert to one-mode network
onemode4 <- projectoR::project_table(bipartite_list, joining_col = "Institution")


# Save file 
write_csv(onemode4, "IndSB471mode.csv")

library(bipartite)
IndSB1mode <- as.one.mode(IndustSB_Edge, fill = 0, project="full", weighted=TRUE)
# Save file 
IndSB1mode2 <- as.data.frame(IndSB1mode)


write_csv(IndSB1mode, "IndSB1mode.csv")

