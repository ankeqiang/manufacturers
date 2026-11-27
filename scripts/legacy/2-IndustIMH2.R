library(enpchina)
library(dplyr)
library(stringr)
library(lubridate)
library(ggplot2)
library(tidygraph)
library(tidyr)
library(tidyverse)
library(tidytext)

# Follow up script to make corrections to instit_dft2a (in the first IndustIMH script)
# In my IMH-Files folder, I renamed instit_dft2a as IMHinstit_dft2a
# IMHinstit_dft2a2 is the same as IMHinstit_dft2a
IMHinstit_dft2a2 <- read_csv("IMHinstit_dft2a2.csv")

# I select the missing industrialists that were removed by selecting the 1938-1948 period
# I prepared  a list of these 20 names in the Missing file
# I select the missing names using the Actor column in Missing
Missingnames <- IMHinstit_dft2a2 %>% filter(Name_Zh %in% Missing$Actor)

# I add the coding to Missing names
Missingnames <- Missingnames %>% rename(ID = Institution)
Missingnames <- left_join(Missingnames, Institution_Coding)
# Save results
write_csv(Missingnames, "Missingnames.csv")

# I add the missing names to the ind47Node and the ind47Edge files
# I select edges in Missingnames
Missing_Edge <- Missingnames %>% select(Name_Zh, ID)
Missing_Edge <- unique(Missing_Edge)
# Upload ind47Edge
ind47Edge <- read_delim("ind47Edge.csv",
delim = ";", escape_double = FALSE, trim_ws = TRUE)
# Rename column
Missing_Edge <- Missing_Edge %>% rename(Institution = ID)
# Bind the two files
ind47Edge <- bind_rows(ind47Edge, Missing_Edge)
write_csv(ind47Edge, "ind47Edge.csv")
# This is the final version of the edge list for industrialists in the IMH collection with 8,392 edges

# I prepare the node list in Missingnames
Missing_Node <- Missingnames %>% select(Name_Zh, ID, CodOrg, CodOrg2)
# I save and export for manual integration in ind47Node
write_csv(Missing_Node, "Missing_Node.csv")



