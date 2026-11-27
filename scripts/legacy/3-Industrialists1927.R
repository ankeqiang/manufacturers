# This is a study based on the extraction of texts based on a list of names of industrialists in the Chinese press.
# The list includes the 384 owners/managers of the largest factories in Shanghai in terms of capital or workforce


# My purpose is to extract all the texts that mention any of these names and to extract all the NEs mentioned in these texts.
# The second stage of this survey is to link these entities to events.

# The main file for extracted data was prpoduced in the IndustSearch script.

# Upload required libraries 

library(readr)
library(enpchina)
library(dplyr)
library(lubridate)
library(ggplot2)
library(tidygraph)
library(igraph)
library(tidyr)
library(stringr)
library(tidyverse)
library(tidytext)

# list all available corpora 
enpchina::list_corpora()


### EXPERIMENT WITH DATA EXTRACTION ON 1927 WITH CONCORDANCE###

# 1. I want to associate the name of each of the 384 industrialists to the relevant Text (full text of article) row through a join based on Id

# I create a variable that contains the whole concordance text
ListConc27A <- ListInd27_concfullU %>% mutate(FullConc = paste0(Before, Matched, After))
# I exclude the Before and After columns
ListConc27A <- ListConc27A %>% select(Id, Matched, FullConc, Title, Date, Year, Text)
# I create an additional FullConc variable to preserve the original data
ListConc27A <- ListConc27A %>% mutate(Concord = FullConc)
# I have 1649 observations (names found in text strings)

# Save results file
write_csv(ListConc27A, "ListConc27A.csv")

# In the NER results file, I filter out the GPE
ListIndust27_ner_res <- ListIndust27_ner_results %>% filter(!Type2 == "GPE")

# I rename the DocID column in ListIndust37_ner_results
ListIndust27_ner_res <- ListIndust27_ner_res %>% rename(Id = DocID)
# I rename the Text column in ListIndust37_ner_results
ListIndust27_ner_res <- ListIndust27_ner_res %>% rename(NamEnt = Text)
# I select only the relevant variables in ListIndust27_ner_results
ListIndust27_ner <- ListIndust27_ner_res %>% select(Id, NamEnt, Type2)

# I join ListConc27A and ListIndust27_ner
Ind27CTN <- inner_join(ListIndust27_ner, ListConc27A, by = "Id")
# I remove the duplicates
Ind27CTN <- unique(Ind27CTN)

# Save results file
write_csv(Ind27CTN, "Ind27CTN.csv")

# Content of Ind27CTN:
colnames(Ind27CTN)
# "Id"       "NamEnt"   "Type2"    "Target"   "FullConc" "Title"    "Date"     "Year"     "Text"     "Concord"
# NameEnt = named entities extracted from the full text
# Target = initial target name (indistrialist)
# FullConc = copy of original concordance text string for future splitting
# Text = full text of article
# Concord = original concordance text string

# Preparation of file for data extraction
# First need to split up the information in the FullConc column (I keep the original Concordance column)
# I use the Ind27ConcText file and I split the Text into sentences using the Chinese period or comma as separator
Ind27CTNspt <- Ind27CTN %>% separate_rows(FullConc, sep="。|○|、|·| |（|） |　　|（一）|（二）|（三）（四）|（五）|（六）|（七）|（八）|（九）|（十）|二十|委員會|會議|等|同志|之「|成立委員爲|推舉|出席者|公推|介紹人|推定|恭迎|一票|二票|三票|四票|五票|六票|七票|八票|九票|十票")
# From the original file (8409), this produces a file with 82,324 lines

# Save results file
write_csv(Ind27CTNspt, "Ind27CTNspt.csv")

# I remove the duplicates
Ind27CTNsptU <- unique(Ind27CTNspt)
# The number of rows decreases to 78052

# I create a sub-file with only the Persons and Organizations
Ind27CTNsptUPO <- Ind27CTNsptU %>% filter(!Type2 == "LOC")
# I obtain 74,551 lines

# Save results file
write_csv(Ind27CTNsptUPO, "Ind27CTNsptUPO.csv")

# I filter out all the NamEnt with only one character
Ind27CTNUPOa <- Ind27CTNsptUPO %>% filter(nchar(NamEnt) > 1) 
# I obtain 69,739 rows

# Save results file
write_csv(Ind27CTNUPOa, "Ind27CTNUPOa.csv")

# I prepare a new file for export with a plain name
# This is the file I shall use to extract the data on persons, organization, and positions
Ind27CFTN <- Ind27CTNUPOa
# Save results file
write_csv(Ind27CFTN, "Ind27CFTN.csv")

# My target is the TxtSplt column to extract data in the following sequence
# Extract all names of persons to a "Person" column (or more)
# Remove the content of the position column in the TxtSplt column and move the content to a new TxtSplt2 column
# Extract all positions from TxtSplt to a "position" column
# Remove the content of the position column in the TxtSplt2 column and move the content to a new TxtSplt3 column
# Extract all the organizations from namEnt based on type2 ORG
# Compile list of organizations for 1927 and 1947 and turn it into a vector
# Extract all the organizations from the TxtSplt3 to a new organization2 column

# Create a PersDat column by extracting all names in the TxtSplt that have less than 3 characters
# Remove the content of the PersDat column in the TxtSplt2 column and move the content to a new Organization column

# I use the Ind27CFTN file produced above
# I rename the FullConc column as TxtSplt
Ind27CFTN <- Ind27CFTN %>% rename (TxtSplt = FullConc)

Tempo27 <- Ind27CFTN %>% select(TxtSplt)
write_csv(Tempo27, "Tempo27.csv")

# Step 1: I want to extract all the names of persons from the NamEnt column
Pers1927 <- Ind27CFTN %>% filter(Type2 == "PER")
Pers1927 <- Pers1927 %>% select(NamEnt)
Pers1927 <- Pers1927[!duplicated(Pers1927$NamEnt), ]
# I rename the NamEnt column
Pers1927 <- Pers1927 %>% rename(Person = NamEnt)
# Pers1927 is the list of names extracted from the NamEnt column

# Step 2: I want to extract all the names of persons in TxtSplt
#I calculate the number of characters in TxtSplt
Ind27CFTN <- Ind27CFTN %>% mutate(Npers = nchar(TxtSplt))
# I filter TxtSplt that have less than 3 characters to keep only the name of persons
Ind27CFTNpers <- Ind27CFTN %>% filter(nchar(TxtSplt) < 4)
# I create a file with only the filtered names
ListName27 <- Ind27CFTNpers %>% select(TxtSplt)
# I remove the duplicated names
ListName27 <- ListName27[!duplicated(ListName27$TxtSplt), ]
# I rename TxtSplt
ListName27 <- ListName27 %>% rename(Person = TxtSplt)
# I filter Person1 that have less than 2 characters to keep only the name of persons
ListName27 <- ListName27 %>% filter(nchar(Person) > 1)
# Save results file for manual content editing
write_csv(ListName27, "ListName27.csv")
# Pers1927 is the list of names extracted from the TxtSplt column column

# I compile the two name lists
Pers1927all <- bind_rows(Pers1927, ListName27)
# I remove the duplicates
Pers1927all <- Pers1927all[!duplicated(Pers1927all$Person), ]
#I calculate the number of characters in TxtSplt
Pers1927all <- Pers1927all %>% mutate(Nper = nchar(Person))
# I filter Person1 that have less than 2 characters to keep only the name of persons
Pers1927all <- Pers1927all %>% filter(Nper > 1)

# Save results file for manual content editing
write_csv(Pers1927all, "Pers1927all.csv")


# Upload manually edited file (deletion of non-names)
Pers1927allE <- read_delim("Pers1927allE.csv",
                           ";", escape_double = FALSE, col_types = cols(Nper = col_skip()),
                           trim_ws = TRUE)
# The edited lists contains 3,271 names


# I extract all the names of persons in TxtSplt
# Create vector of Persons with Pers1927allE
ListName27a <- unlist(Pers1927allE)
ListName27a_vec <- paste0("(", paste(ListName27a, sep = "", collapse = "|"), ")$")

# Extraction of persons from TxtSplt
Ind27CFTN <- Ind27CFTN %>% mutate(Persons = str_extract(TxtSplt, ListName27a_vec)) 

# Save results file for manual content editing
write_csv(Ind27CFTN, "Ind27CFTN.csv")


# Step 3: extraction of positions from TxtSplt2
# Remove  the content of the Persons column in the TxtSplt column and create a TxtSplt2 column
Ind27CFTN <- Ind27CFTN %>% mutate(TxtSplt2 = str_remove_all(TxtSplt, Persons))

# Upload positions
PosList <- read_csv("Index_Positions-Zh.csv")

# Create vector of positions
PosList <- unlist(PosList)
PosList_vec <- paste0("(", paste(PosList, sep = "", collapse = "|"), ")$")
# Extraction of positions from TxtSplt2
Ind27CFTN <- Ind27CFTN %>% mutate(Position1 = str_extract(TxtSplt2, PosList_vec))
# Problem： it catches only one term, usually at end of sentence, but skips when more than one position in sentence

# Remove the content of the position column in the TxtSplt2 column and move the remaining content to a new TxtSplt3 column
Ind27CFTN <- Ind27CFTN %>% mutate(TxtSplt3 = str_remove_all(TxtSplt2, Position1))

# Second round of extraction of positions from TxtSplt3
Ind27CFTN <- Ind27CFTN %>% mutate(Position2 = str_extract(TxtSplt3, PosList_vec))
# I obtain only 9 rows of results

# Step 4: I want ot extract organizations
# I create a variable with the organizations listed in NameEnt
Org1927 <- Ind27CFTN %>% filter(Type2 == "ORG")
Org1927 <- Org1927 %>% select(NamEnt)
Org1927 <- Org1927[!duplicated(Org1927$NamEnt), ]

# Save results file
write_csv(Org1927, "Org1927.csv")

# I want to combine the 1947 list of organizations and the 1927 list of organizations
# I upload the 1947 list of organizations
Instit1947 <- read_csv("Data/Base_Data/Instit1947.csv",
                       col_types = cols(Lentgh = col_skip()))
# I homogenize the name of the variable in both files
Org1927 <- Org1927 %>% rename(Organ = NamEnt)
Instit1947 <- Instit1947 %>% rename(Organ = OrgEvent)

# I compile the two name lists
Org2747 <- bind_rows(Org1927, Instit1947)
# I remove the duplicates
Org2747 <- Org2747[!duplicated(Org2747$Organ), ]
# I have a list of 1,862 organizations

# Save results file
write_csv(Org2747, "Org2747.csv")

# Create vector of 1927-47 organizations
Org2747 <- unlist(Org2747)
Org2747_vec <- paste0("(", paste(Org2747, sep = "", collapse = "|"), ")$")

# Extraction of organizations from TxtSplt2 (TxtSplt3 has lost part of the name due to the removal of positions)
Ind27CFTN <- Ind27CFTN %>% mutate(OrgEvent1 = str_extract(TxtSplt2, Org2747_vec))

# I want to see what remains from TxtSplt2 if I remove all the organizations
Ind27CFTN <- Ind27CFTN %>% mutate(TxtSplt4 = str_remove_all(TxtSplt2, OrgEvent1))

# Save results file
write_csv(Ind27CFTN, "Ind27CFTNfinal.csv")


# Remove the content of the Persdat column in the TxtSplt2 column and move the content to a new OrgTemp column
Ind27Ext2 <- Ind27Ext2 %>% mutate(OrgTemp = str_remove_all(TxtSplt2, PersdatList))






### Network visualization: preparation of the edge and node lists

# I create the edge lists
# I create the Person-Person edge list
# I select only the PER category in Type2
Ind27PPedge <- Ind27CTN %>% filter(Type2 == "PER")
# I select the relevant columns
Ind27PPedge <- Ind27PPedge %>% select(Id, Date, Target, NamEnt)
# I remove the duplicates
Ind27PPedgeU <- Ind27PPedge[!duplicated(Ind27PPedge$Id), ]

# I create the Person-Organization edge list
# I select only the ORG category in Type2
Ind27POedge <- Ind27CTN %>% filter(Type2 == "ORG")
# I select the relevant columns
Ind27POedge <- Ind27POedge %>% select(Id, Date, Target, NamEnt)
# I remove the duplicates
Ind27POedgeU <- Ind27POedge[!duplicated(Ind27POedge$Id), ]

# I create the Person-Location edge list [not sure it is relevant]
# I select only the LOC category in Type2
Ind27PLedge <- Ind27CTN %>% filter(Type2 == "LOC")
# I select the relevant columns
Ind27PLedge <- Ind27PLedge %>% select(Id, Date, Target, NamEnt)
# I remove the duplicates
Ind27PLedgeU <- Ind27PLedge[!duplicated(Ind27PLedge$Id), ]

# Save results files
write_csv(Ind27POedgeU, "Ind27POedgeU.csv")
write_csv(Ind27PPedgeU, "Ind27PPedgeU.csv")
write_csv(Ind27PLedgeU, "Ind27PLedgeU.csv")

# I create my node list for each category
Ind27Node <- Ind27ConcText %>% select(Id, NamEnt, Type2)

# Save results file
write_csv(Ind27Node, "Ind27Node.csv")


### Padagraph exploration of the Ind27CFTN data
# I want to explore the data in Padagraph to get a sense of the relative importance of documents
# We prepare an edge list linking Person(s) with documents
# I filter out the names with only one character
# I create a sub-file with only the Persons and Organizations
ListIndust27_ner_res2 <- ListIndust27_ner_res %>% filter(nchar(NamEnt) > 1)
ListIndust27_ner_res2 <- ListIndust27_ner_res2 %>% filter(!Type2 == "LOC")

# Two-mode network Persons - Documents
# I create the node list
persondata <- ListIndust27_ner_res2 %>% 
  filter(Type2 == "PER") %>%
  select(Id, NamEnt)

# I create the edge list
edges <- persondata %>% transmute(from=Id, to=NamEnt) 
ig <- graph_from_data_frame(d=edges, vertices=NULL, directed = FALSE)
tg <- tidygraph::as_tbl_graph(ig)

tg %N>% mutate(label=name) %>%
  enpchina::in_padagraph("Ind27-PerDoc")

# the graph is accessible here : https://pdg.enpchina.eu/rstudio?gid=Ind27-PerDoc

# I count the number of persons mentioned in each article
# I filter out ORG
Ind27_ner_cnt <- ListIndust27_ner_res %>% filter(!Type2 == "ORG")
Ind27_ner_cnt2 <- ListIndust27_ner_res %>% select(Id, NamEnt) %>% group_by(Id) %>% count()
# I can apply this method to Ind27CFTN, but it does not make much sense to sue for selecting articles
Ind27CFTNper <- Ind27CFTN %>% filter(!Type2 == "ORG")
Ind27CFTNper2 <- Ind27CFTNper %>% select(Id, NamEnt) %>% group_by(Id) %>% count()
Ind27CFTNper3 <- Ind27CFTNper %>% select(Id, NamEnt) %>% group_by(NamEnt) %>% count()
