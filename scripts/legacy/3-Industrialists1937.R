# This is a study based on the extraction of texts based on a list of names of industrialists in the Chinese press.
# The list includes the 384 owners/managers of the largest factories in Shanghai in terms of capital or workforce


# My purpose is to extract all the texts that mention any of these names and to extract all the NEs mentioned in these texts.
# The second stage of this survey is to link these entities to events.

# The extracted data was produced in the main IndustSearch script.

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

### EXPERIMENT WITH DATA EXTRACTION ON 1937 WITH FULL TEXT###

# 1. I want to associate the name of each of the 384 industrialists to the relevant Text row through a join based on Id
# I rename the Date column as Date2 in ListIndust37_full_text
ListIndust37_full_text <- ListIndust37_full_text %>% rename(Date2 = Date)
# I join the two files
IndustText <- inner_join(ListIndust37, ListIndust37_full_text, by = "Id")

# 2. There should be duplicates since more than one industrialist may be mentioned in the same article
# 3. I need to group by Id and check those that appear more than once

# Remove duplicates based on ID column
IndustTextU <- IndustText[!duplicated(IndustText$Id), ]

# I obtain 1146 unique documents, but if I keep this selection the matching with the NER results will miss the discarded names.
# I proceed with the full IndustText file with 7390 entries

# In the NER results file, I filter out the GPE
ListIndust37_ner_results <- ListIndust37_ner_results %>% filter(!Type2 == "GPE")

# I join ListIndust37_ner_results and ListIndust37U
# I rename the DocID column in ListIndust37_ner_results
ListIndust37_ner_results <- ListIndust37_ner_results %>% rename(Id = DocID)
Ind37NERText <- inner_join(ListIndust37_ner_results, IndustText, by = "Id")

# I remove the duplicated or unnecessary columns
# I list the columns in Ind37NERText
colnames(Ind37NERText)
# I select the relevant columns
Ind37NERText <- Ind37NERText%>% select(Id, Date, name, Text.x, Type2, Title.x, Text.y, Source.x)
# I rename the columns
Ind37NERText <- Ind37NERText %>% rename(Name = name)
Ind37NERText <- Ind37NERText %>% rename(NamEnt = Text.x)
Ind37NERText <- Ind37NERText %>% rename(Title = Title.x)
Ind37NERText <- Ind37NERText %>% rename(Text = Text.y)
Ind37NERText <- Ind37NERText %>% rename(Source = Source.x)

# I create the edge lists
# I create the Person-Person edge list
# I select only the PER category in Type2
Ind37PPedge <- Ind37NERText %>% filter(Type2 == "PER")
# I select the relevant columns
Ind37PPedge <- Ind37PPedge %>% select(Id, Date, Name, NamEnt)
# I remove the duplicates
Ind37PPedgeU <- Ind37PPedge[!duplicated(Ind37PPedge$Id), ]

# I create the Person-Organization edge list
# I select only the ORG category in Type2
Ind37POedge <- Ind37NERText %>% filter(Type2 == "ORG")
# I select the relevant columns
Ind37POedge <- Ind37POedge %>% select(Id, Date, Name, NamEnt)
# I remove the duplicates
Ind37POedgeU <- Ind37POedge[!duplicated(Ind37POedge$Id), ]

# I create the Person-Location edge list [not sure it is relevant]
# I select only the LOC category in Type2
Ind37PLedge <- Ind37NERText %>% filter(Type2 == "LOC")
# I select the relevant columns
Ind37PLedge <- Ind37PLedge %>% select(Id, Date, Name, NamEnt)
# I remove the duplicates
Ind37PLedgeU <- Ind37PLedge[!duplicated(Ind37PLedge$Id), ]

# Save results files
write_csv(Ind37POedgeU, "Ind37POedgeU.csv")
write_csv(Ind37PPedgeU, "Ind37PPedgeU.csv")
write_csv(Ind37PLedgeU, "Ind37PLedgeU.csv")

# I use the Ind37NERText file and I split the Text into sentences using the Chinese period as separator
Ind37TxtSplt <- Ind37NERText %>% separate_rows(Text, sep="。")
# This produces a file with 3,935,683 lines
# Since I lose the original full text, I do a join to restore it
colnames(IndustTextU)
# I select only the Id and Text column
IndustTextS <- IndustTextU %>% select(Id, Text)
# I rename the split text column in Ind37TxtSplt
Ind37TxtSplt <- Ind37TxtSplt %>% rename(TxtSplt = Text)
# I join the two files to reinsert the full text
Ind37TxtSplt2 <- inner_join(Ind37TxtSplt, IndustTextS, by = "Id")

# Save results file
write_csv(Ind37TxtSplt2, "Ind37TxtSplt2.csv")

# The splitting results is insufficient because the Chinese period is often not used, but also due to issues of segmentation of articles
# I do another round of splitting with the Chinese comma and other weird separators
Ind37TxtSplt3 <- Ind37TxtSplt2 %>% separate_rows(TxtSplt, sep="、|□")
# The operation above is impossible. R cannot handle the number of segments generated.