# This is a study based on the common terms that designated "industrialists" in the Chinese press:
# 工業家
# 實業家
# 工業實業家

# My purpose is to extract all the texts that refer to any of these terms and to extract all the NEs mentioned in these texts.
# The second stage of this survey is to link these entities to events.

# Upload of required packages 

library(histtext)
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

# save objects in .RData file
save.image('indTerm.RData')
# export file

# Re-upload saved RData file
load(file = "indTerm.RData")


# Search the terms in the corpus, using the function search_documents() : 
Ind_searchall <- search_documents('"工業家"|"實業家"', "shunpao-revised")

# Search by individual entries to get a view of results for each
Ind_search1 <- search_documents('"工業家"', "shunpao-revised")
Ind_search2 <- search_documents('"實業家"', "shunpao-revised")
Ind_search3 <- search_documents('"工業實業家"', "shunpao-revised")


# Only the first two terms produced results. 

# Bind all search files by binding rows
Ind_bind <- bind_rows(Ind_search1, Ind_search2)


# I obtain a list of 3371 results, ranging from 1892 to 1949
# this is a list of all (unique) documents that mention 工業家 or 實業家

# I am interested in displaying all the occurrences of 工業家 or 實業家 in the corpus, for this purpose we use the function search_concordances()  
Ind_conc1 <- search_concordance('"工業家"', corpus = "shunpao-revised", context_size = 120)
Ind_conc2 <- search_concordance('"實業家"', corpus = "shunpao-revised", context_size = 120)

# Save results file
write_csv(Ind_conc1, "Ind_conc1.csv")
write_csv(Ind_conc2, "Ind_conc2.csv")

# Bind all concordance files by binding rows
Ind_conc <- bind_rows(Ind_conc1, Ind_conc2)
# Save results file
write_csv(Ind_conc, "Ind_conc.csv")

# I obtain a list of 4053 occurrences, which means that there were more than one mention of the searched terms in the documents

# Let's explore the results 

# I count the number of articles on each terms per year and plot the results as a histogram

enpchina::count_documents('"工業家"', "shunpao-revised") %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date)) %>%  
  group_by(Year) %>% summarise(N=sum(N)) %>% 
  filter (Year>=1892 & Year<=1949) %>% 
  ggplot(aes(Year,N)) + geom_col() + 
  labs(title = "工業家 in the Shenbao",
       subtitle = "Number of articles mentioning 工業家",
       x = "Year",
       y = "Number of articles")

enpchina::count_documents('"實業家"', "shunpao-revised") %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date)) %>%  
  group_by(Year) %>% summarise(N=sum(N)) %>% 
  filter (Year>=1892 & Year<=1949) %>% 
  ggplot(aes(Year,N)) + geom_col() + 
  labs(title = "實業家 in the Shenbao",
       subtitle = "Number of articles mentioning 實業家",
       x = "Year",
       y = "Number of articles")


# We retrieve the full text for each term using the function get_documents()
gyj_full_text <- enpchina::get_documents(Ind_search1, "shunpao-revised")
syj_full_text <- enpchina::get_documents(Ind_search2, "shunpao-revised")

# Rename DocID column to Id in the full text files to enable join by Id
gyj_full_text <- gyj_full_text %>% rename(Id = DocID)
syj_full_text <- syj_full_text %>% rename(Id = DocID)

# Join of the concordance file and the full text file
gyj_concfull <- inner_join(gyj_full_text, Ind_conc1, by = "Id")
syj_concfull <- inner_join(syj_full_text, Ind_conc2, by = "Id")


# Save results files
write_csv(gyj_full_text, "gyj_full_text.csv")
write_csv(syj_full_text, "syj_full_text.csv")
write_csv(Ind_conc1, "Ind_conc1.csv")
write_csv(Ind_conc2, "Ind_conc2.csv")
write_csv(gyj_concfull, "gyj_concfull.csv")
write_csv(syj_concfull, "syj_concfull.csv")

# We perform NER (Name Entity Recognition) to extract the name of persons, organizations, and places related to the two searched terms
gyj_ner_results <- enpchina::ner_on_corpus(gyj_full_text, "shunpao-revised") 
syj_ner_results <- enpchina::ner_on_corpus(syj_full_text, "shunpao-revised") 

# the algorithm extracts 2531 entities and 16204 entities for 工業家 and 實業家, distributed in 4 categories 
# problem with the Shenbao, the types of entities come with an index of confidence that makes grouping by type impossible
# creation of a new Type2 column through an extraction of the type name
gyj_ner_results <- gyj_ner_results %>% mutate(Type2 = str_extract(Type, "GPE|PER|ORG|LOC"))
syj_ner_results <- syj_ner_results %>% mutate(Type2 = str_extract(Type, "GPE|PER|ORG|LOC"))

# Save results files
write_csv(gyj_ner_results, "gyj_ner_results.csv")
write_csv(syj_ner_results, "syj_ner_results.csv")

# We count the results by type of entity
gyj_ner_count <- gyj_ner_results %>% 
  group_by(Type2) %>% 
  count() %>% View
syj_ner_count <- syj_ner_results %>% 
  group_by(Type2) %>% 
  count() %>% View

# let's count the number of unique entities, without duplicates
gyj_ner_count_uniq <- gyj_ner_results %>% 
  distinct(Type2, Text) %>% 
  group_by(Type2) %>% 
  count() %>% rename(nuq = "n")
syj_ner_count_uniq <- syj_ner_results %>% 
  distinct(Type2, Text) %>% 
  group_by(Type2) %>% 
  count() %>% rename(nuq = "n")


# We want to build a two-mode network linking persons and documents using Padagraph 
# Graph 1a -  we select persons only in the list of named entities for 工業家
gyj_pers <- gyj_ner_results %>% filter(Type2== "PER")
gyj_pers_uniq <- gyj_pers %>% distinct(Type2, Text)
# we retain only the person who appeared at least twice (but you can also retain all)  
gyj_pers_top2 <- gyj_pers %>% group_by(Type2, Text) %>% 
  count() %>% 
  filter(n>1)

# now we prepare the edge and nodes of the network 
library(tidygraph)
library(igraph)

# We prepare an edge list linking Person(s) with documents
persondata <- gyj_ner_results %>% 
  filter(Type2 == "PER") %>%
  select(DocID, Text)

#Two-mode network Persons - Documents
edges <- persondata %>% transmute(from=DocID, to=Text) 
ig <- graph_from_data_frame(d=edges, vertices=NULL, directed = FALSE)
tg <- tidygraph::as_tbl_graph(ig)

tg %N>% mutate(label=name) %>%
  enpchina::in_padagraph("gyj-PerDoc")

# the graph is accessible here : https://pdg.enpchina.eu/rstudio?gid=gyj-PerDoc

# Graph 1b - we select persons only in the list of named entities for 實業家
syj_pers <- syj_ner_results %>% filter(Type2== "PER")
syj_pers_uniq <- syj_pers %>% distinct(Type2, Text)
# we retain only the person who appeared at least twice (but you can also retain all)  
syj_pers_top2 <- syj_pers %>% group_by(Type2, Text) %>% 
  count() %>% 
  filter(n>1)

# We prepare an edge list linking Person(s) with documents
persondata2 <- syj_ner_results %>% 
  filter(Type2 == "PER") %>%
  select(DocID, Text)

#Two-mode network Persons - Documents
edges <- persondata2 %>% transmute(from=DocID, to=Text) 
ig <- graph_from_data_frame(d=edges, vertices=NULL, directed = FALSE)
tg <- tidygraph::as_tbl_graph(ig)

tg %N>% mutate(label=name) %>%
  enpchina::in_padagraph("syj-PerDoc")

# the graph is accessible here : https://pdg.enpchina.eu/rstudio?gid=syj-PerDoc


# We want to build a one-mode network linking persons to persons using Padagraph for 工業家
# Graph 2a - Create the list of documents in which persons appear based on the count criteria above
# The operation below actually matches --  a form of join --  the selected list in the Text column from the table of persons
small_pers_data <- persondata %>% 
  filter(Text %in% gyj_pers_top2$Text) 

#Create an edge list in the form of a table with "to" and "from" designating persons 工業家
#Here the inner_join joins the table with itself through DocID
#It creates a link for each couple of relation
#Filter is used to eliminate duplicates by document
edges_Pers <- small_pers_data %>%
  inner_join(small_pers_data, by = "DocID") %>%
  filter(Text.x < Text.y) %>%
  transmute(from=Text.x, to=Text.y) %>%
  distinct()

#One-mode network - Person to person 工業家
edgesTest <- edges_Pers %>% transmute(from=from, to=to) 
ig2 <- graph_from_data_frame(d=edgesTest, vertices=NULL, directed = FALSE)
tg2 <- tidygraph::as_tbl_graph(ig2)

tg2 %N>% mutate(label=name) %>%
  enpchina::in_padagraph("gyj-PerPer")

# the graph is accessible here : https://pdg.enpchina.eu/rstudio?gid=gyj-PerPer

# Graph 2b - We want to build a one-mode network linking persons and persons using Padagraph for 實業家
#Create the list of documents in which persons appear based on the count criteria above
#The operation below actually matches --  a form of join --  the selected list in the Text column from the table of persons
small_pers_data2 <- persondata2 %>% 
  filter(Text %in% syj_pers_top2$Text) 

#Create an edge list in the form of a table with "to" and "from" designating persons 實業家
#Here the inner_join joins the table with itself through DocID
#It creates a link for each couple of relation
#Filter is used to eliminate duplicates by document
edges_Pers2 <- small_pers_data2 %>%
  inner_join(small_pers_data2, by = "DocID") %>%
  filter(Text.x < Text.y) %>%
  transmute(from=Text.x, to=Text.y) %>%
  distinct()

#One-mode network - Person to person 實業家
edgesTest2 <- edges_Pers2 %>% transmute(from=from, to=to) 
ig2 <- graph_from_data_frame(d=edgesTest2, vertices=NULL, directed = FALSE)
tg2 <- tidygraph::as_tbl_graph(ig2)

tg2 %N>% mutate(label=name) %>%
  enpchina::in_padagraph("syj-PerPer")

# the graph is accessible here : https://pdg.enpchina.eu/rstudio?gid=syj-PerPer



# Graph 3 We want to build a two-mode network linking persons and organizations using Padagraph 

# Graph 3a first we select persons only in the list of named entities for 工業家
gyj_pers <- gyj_ner_results %>% filter(Type2== "PER")
gyj_pers_uniq <- gyj_pers %>% distinct(Type2, Text)
# we retain only the person who appeared at least twice
gyj_pers_top2 <- gyj_pers %>% group_by(Type2, Text) %>% 
  count() %>% 
  filter(n>1)

# second we select Organizations only in the list of named entities for 工業家
gyj_org <- gyj_ner_results %>% filter(Type2== "ORG")
gyj_org_uniq <- gyj_org %>% distinct(Type2, Text)
# we retain only the person who appeared at least twice
gyj_org_top2 <- gyj_org %>% group_by(Type2, Text) %>% 
  count() %>% 
  filter(n>1)

# third we create a file that binds the results for Persons and Organizations
# Bind all concordance files by binding rows
gyj_data <- bind_rows(gyj_pers, gyj_org)

#Create an edge list in the form of a table with "to" and "from" designating persons and organizations 工業家
#Here the inner_join joins the table with itself through DocID
#It creates a link for each couple of relation
#Filter is used to eliminate duplicates by document
edges_OrgPer <- gyj_data %>%
  inner_join(gyj_data, by = "DocID") %>%
  filter(Text.x < Text.y) %>%
  transmute(from=Text.x, to=Text.y) %>%
  distinct()

# Two-mode network - Person to Organization 工業家
edgesTest3 <- edges_OrgPer %>% transmute(from=from, to=to) 
ig2 <- graph_from_data_frame(d=edgesTest3, vertices=NULL, directed = FALSE)
tg2 <- tidygraph::as_tbl_graph(ig2)

tg2 %N>% mutate(label=name) %>%
  enpchina::in_padagraph("gyj-PerOrg")

# the graph is accessible here : https://pdg.enpchina.eu/rstudio?gid=gyj-PerOrg

# Graph 3b first we select persons only in the list of named entities for 工業家
syj_pers <- syj_ner_results %>% filter(Type2== "PER")
syj_pers_uniq <- syj_pers %>% distinct(Type2, Text)
# we retain only the person who appeared at least twice
syj_pers_top2 <- syj_pers %>% group_by(Type2, Text) %>% 
  count() %>% 
  filter(n>1)

# second we select Organizations only in the list of named entities for 工業家
syj_org <- syj_ner_results %>% filter(Type2== "ORG")
syj_org_uniq <- syj_org %>% distinct(Type2, Text)
# we retain only the person who appeared at least twice
syj_org_top2 <- syj_org %>% group_by(Type2, Text) %>% 
  count() %>% 
  filter(n>1)

# third we create a file that binds the results for Persons and Organizations
# Bind all concordance files by binding rows
syj_data <- bind_rows(syj_pers, syj_org)

#Create an edge list in the form of a table with "to" and "from" designating persons and organizations 工業家
#Here the inner_join joins the table with itself through DocID
#It creates a link for each couple of relation
#Filter is used to eliminate duplicates by document
edges_OrgPer2 <- syj_data %>%
  inner_join(syj_data, by = "DocID") %>%
  filter(Text.x < Text.y) %>%
  transmute(from=Text.x, to=Text.y) %>%
  distinct()

# Two-mode network - Person to Organization 工業家
edgesTest4 <- edges_OrgPer2 %>% transmute(from=from, to=to) 
ig2 <- graph_from_data_frame(d=edgesTest4, vertices=NULL, directed = FALSE)
tg2 <- tidygraph::as_tbl_graph(ig2)

tg2 %N>% mutate(label=name) %>%
  enpchina::in_padagraph("syj-PerOrg")

# the graph is accessible here : https://pdg.enpchina.eu/rstudio?gid=syj-PerOrg

#### NEW EXPLORATION OF NEW TERMS ###

# Upload list of terms 
library(readr)
IndTrmList <- read_csv("Data/IndTerms/IndTrmList.csv")


# Create a vector list

ListTrms <- unlist(IndTrmList)
ListTrms_vec <- paste0("(", paste(IndTrmList, sep = "", collapse = "|"), ")$")

# Search the terms in the SB, using the function search_documents() : 

# 1 - Create empty dataframe as a container for the DFs that each individual search will create
complete_df <- data.frame()


# 2 - Launch search
for (name in ListTrms) {
  print(name)
  term <-paste0('"', name, '"') 
  
  # 3 - Save all results to individual data frames for each name
  df <- enpchina::search_documents(term, "shunpao-revised")
  df <- df %>% mutate(name = term) # add term to keep track
  
  # 4 - collect each individual dataframe in one giant dataframe
  complete_df <- rbind(complete_df, df)
  
}

# Extraction of the year from the original date column
ListTrmsSrch <- complete_df %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date)) 

# Save results file
write.csv(ListTrmsSrch, "ListTrmsSrch.csv")

# Search the terms in the corpus, using the function search_documents() : 
Ind_searchall <- search_documents('"工業家"|"實業家"', "shunpao-revised")

# Search by individual entries for terms designating persons to get a view of results for each
Ind_search4 <- search_documents('"生產廠家"', "shunpao-revised") # 8 obs in 1926-1947
Ind_search5 <- search_documents('"製造業者"', "shunpao-revised") # 65 obs in 1907-1948
Ind_search6 <- search_documents('"製造商"', "shunpao-revised") # 610 obs in 1875-1949
Ind_search7 <- search_documents('"廠主"', "shunpao-revised") # 6381 obs in 1873-1949
Ind_search8 <- search_documents('"廠商"', "shunpao-revised") # 12693 obs in 1876-1948
Ind_search9 <- search_documents('"廠長"', "shunpao-revised") # 4620 obs in 1875-1949
Ind_search10 <- search_documents('"工廠老闆"', "shunpao-revised") # 4 obs in 1942-1946
Ind_search11 <- search_documents('"工廠經理"', "shunpao-revised") # 118 obs in 1915-1949

# Search by individual entries for terms designating facility to get a view of results for each
Ind_search13 <- search_documents('"廠房"', "shunpao-revised") # 3730 obs in 1872-1949
Ind_search14 <- search_documents('"工廠"', "shunpao-revised") # 46990 obs in 1875-1949
Ind_search15 <- search_documents('"製造業"', "shunpao-revised") # 1088 obs in 1882-1949
Ind_search16 <- search_documents('"窯廠"', "shunpao-revised") # 223 obs in 1875-1949

write_csv(Ind_search4, "Ind_search4.csv")
write_csv(Ind_search5, "Ind_search5.csv")
write_csv(Ind_search6, "Ind_search6.csv")
write_csv(Ind_search7, "Ind_search7.csv")
write_csv(Ind_search8, "Ind_search8.csv")
write_csv(Ind_search9, "Ind_search9.csv")
write_csv(Ind_search10, "Ind_search10.csv")
write_csv(Ind_search11, "Ind_search11.csv")
write_csv(Ind_search13, "Ind_search13.csv")
write_csv(Ind_search14, "Ind_search14.csv")
write_csv(Ind_search15, "Ind_search15.csv")
write_csv(Ind_search16, "Ind_search16.csv")


# I count the number of articles on each term per year and plot the results as a histogram
# 生產廠
histtext::count_documents('"生產廠家"', "shunpao-revised") %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date)) %>%  
  group_by(Year) %>% summarise(N=sum(N)) %>% 
  filter (Year>=1872 & Year<=1949) %>% 
  ggplot(aes(Year,N)) + geom_col() + 
  labs(title = "生產廠家 in the Shenbao",
       subtitle = "Number of articles mentioning 生產廠家",
       x = "Year",
       y = "Number of articles")

# 製造業者
enpchina::count_documents('"製造業者"', "shunpao-revised") %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date)) %>%  
  group_by(Year) %>% summarise(N=sum(N)) %>% 
  filter (Year>=1872 & Year<=1949) %>% 
  ggplot(aes(Year,N)) + geom_col() + 
  labs(title = "製造業者 in the Shenbao",
       subtitle = "Number of articles mentioning 製造業者",
       x = "Year",
       y = "Number of articles")

# 製造商
enpchina::count_documents('"製造商"', "shunpao-revised") %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date)) %>%  
  group_by(Year) %>% summarise(N=sum(N)) %>% 
  filter (Year>=1872 & Year<=1949) %>% 
  ggplot(aes(Year,N)) + geom_col() + 
  labs(title = "製造商 in the Shenbao",
       subtitle = "Number of articles mentioning 製造商",
       x = "Year",
       y = "Number of articles")

# 廠主
enpchina::count_documents('"廠主"', "shunpao-revised") %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date)) %>%  
  group_by(Year) %>% summarise(N=sum(N)) %>% 
  filter (Year>=1872 & Year<=1949) %>% 
  ggplot(aes(Year,N)) + geom_col() + 
  labs(title = "廠主 in the Shenbao",
       subtitle = "Number of articles mentioning 廠主",
       x = "Year",
       y = "Number of articles")

# 廠商
enpchina::count_documents('"廠商"', "shunpao-revised") %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date)) %>%  
  group_by(Year) %>% summarise(N=sum(N)) %>% 
  filter (Year>=1872 & Year<=1949) %>% 
  ggplot(aes(Year,N)) + geom_col() + 
  labs(title = "廠商 in the Shenbao",
       subtitle = "Number of articles mentioning 廠商",
       x = "Year",
       y = "Number of articles")

# 廠長
enpchina::count_documents('"廠長"', "shunpao-revised") %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date)) %>%  
  group_by(Year) %>% summarise(N=sum(N)) %>% 
  filter (Year>=1872 & Year<=1949) %>% 
  ggplot(aes(Year,N)) + geom_col() + 
  labs(title = "廠長 in the Shenbao",
       subtitle = "Number of articles mentioning 廠長",
       x = "Year",
       y = "Number of articles")

# 工廠經理
enpchina::count_documents('"工廠經理"', "shunpao-revised") %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date)) %>%  
  group_by(Year) %>% summarise(N=sum(N)) %>% 
  filter (Year>=1872 & Year<=1949) %>% 
  ggplot(aes(Year,N)) + geom_col() + 
  labs(title = "工廠經理 in the Shenbao",
       subtitle = "Number of articles mentioning 工廠經理",
       x = "Year",
       y = "Number of articles")

# save objects in .RData file
save.image('indTerm.RData')

##CONCORDANCE
# Search cobncordance y individual entries for terms designating persons to get a view of results for each
Ind_conc4 <- search_concordance('"生產廠家"', "shunpao-revised", context_size = "350") # 8 obs in 1926-1947
Ind_conc5 <- search_concordance('"製造業者"', "shunpao-revised", context_size = "350") # 65 obs in 1907-1948
Ind_conc6 <- search_concordance('"製造商"', "shunpao-revised", context_size = "350") # 610 obs in 1875-1949
Ind_conc7 <- search_concordance('"廠主"', "shunpao-revised", context_size = "350") # 6381 obs in 1873-1949
Ind_conc8 <- search_concordance('"廠商"', "shunpao-revised", context_size = "350") # 12693 obs in 1876-1948
Ind_conc9 <- search_concordance('"廠長"', "shunpao-revised", context_size = "350") # 4620 obs in 1875-1949
Ind_conc10 <- search_concordance('"工廠老闆"', "shunpao-revised", context_size = "350") # 4 obs in 1942-1946
Ind_conc11 <- search_concordance('"工廠經理"', "shunpao-revised", context_size = "350") # 118 obs in 1915-1949


write_csv(Ind_conc4, "Ind_conc4.csv")
write_csv(Ind_conc5, "Ind_conc5.csv")
write_csv(Ind_conc6, "Ind_conc6.csv")
write_csv(Ind_conc7, "Ind_conc7.csv")
write_csv(Ind_conc8, "Ind_conc8.csv")
write_csv(Ind_conc9, "Ind_conc9.csv")
write_csv(Ind_conc10, "Ind_conc10.csv")
write_csv(Ind_conc11, "Ind_conc11.csv")

# Create single cordance file
Ind_Terms <- bind_rows(Ind_conc4, Ind_conc5, Ind_conc6, Ind_conc7, Ind_conc8, Ind_conc9, Ind_conc10, Ind_conc11)
# 37355 rows
Ind_Terms <- unique(Ind_Terms)
# 37094 rows
write.csv(Ind_Terms, "Ind_Terms.csv")

# Recreate Text column from the Before/Match/After columns
# I recreate a Text column from the Before/Matched/After columns
Ind_conc4T <- Ind_conc4 %>% mutate(Text = paste(Before, Matched, After))
Ind_conc5T <- Ind_conc5 %>% mutate(Text = paste(Before, Matched, After))
Ind_conc6T <- Ind_conc6 %>% mutate(Text = paste(Before, Matched, After))
Ind_conc7T <- Ind_conc7 %>% mutate(Text = paste(Before, Matched, After))
Ind_conc8T <- Ind_conc8 %>% mutate(Text = paste(Before, Matched, After))
Ind_conc9T <- Ind_conc9 %>% mutate(Text = paste(Before, Matched, After))
Ind_conc10T <- Ind_conc10 %>% mutate(Text = paste(Before, Matched, After))
Ind_conc11T <- Ind_conc11 %>% mutate(Text = paste(Before, Matched, After))

Ind_TermsT <- Ind_Terms %>% mutate(Text = paste(Before, Matched, After))

# Remove the concordance columns
Ind_conc4T <- Ind_conc4T %>% select(-Before, -Matched, -After)
Ind_conc5T <- Ind_conc5T %>% select(-Before, -Matched, -After)
Ind_conc6T <- Ind_conc6T %>% select(-Before, -Matched, -After)
Ind_conc7T <- Ind_conc7T %>% select(-Before, -Matched, -After)
Ind_conc8T <- Ind_conc8T %>% select(-Before, -Matched, -After)
Ind_conc9T <- Ind_conc9T %>% select(-Before, -Matched, -After)
Ind_conc10T <- Ind_conc10T %>% select(-Before, -Matched, -After)
Ind_conc11T <- Ind_conc11T %>% select(-Before, -Matched, -After)

Ind_TermsT <- Ind_TermsT %>% select(-Before, -Matched, -After)
write_csv(Ind_TermsT, "Ind_TermsT.csv")

# save objects in .RData file
save.image('indTerm.RData')
# export file


# From here apply TM
# Ind_TermsT is to big to handle for tokenization
# Step by tsep approach
# First bind the small files
Ind_concT1 <- bind_rows(Ind_conc4T, Ind_conc5T, Ind_conc6T, Ind_conc10T, Ind_conc11T)
# Second process the lage files individually: Ind_conc7T, Ind_conc8T Ind_conc9T



# Load packages
library(histtext)
library(tidyverse)
library(stm)
library(stminsights)


# we start from the corpus we previously built

# load corpus

# The workflow follows steps 
# 1 tokenize the articles
# 2 pre-process the text data
# 3 build the model(s)
# 4 explore topics
# 5 co-variate influence (time, publisher)

# 1- Tokenize the articles
# Standard tokenizers, such as jiebaR, do not work well with pre-1949 Chinese
# In this script, we shall apply a tokenizer developed specifically to handle "multiform" Chinese
# This tokenizer is still under development
# This tokenizer comes in different versions, depending on the nature of the text to be processed

# List available language models for Chinese [To be supplemented]
histtext::list_cws_models()


# Tokenize the texts: I used the same lines of script with the different file names
# Ind_conc8TTok is the last instance of processed file for tokenization

# first remove non sinograms (punctuation, symbols)
Ind_conc8TTok <- Ind_conc8T %>% mutate(text_clean = str_replace_all(Text, "[^[\\p{Han}]]", " "))

# Remove blank spaces that remain
Ind_conc8TTok$text_clean <- str_squish(Ind_conc8TTok$text_clean) 

# Split the file into two files based on year
Ind_conc8TTok  <- Ind_conc8TTok %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date))

Ind_conc8TTokA  <- Ind_conc8TTok %>% filter(Year <= 1935)
Ind_conc8TTokB  <- Ind_conc8TTok %>% filter(Year > 1935)

# next tokenize : 

Ind_conc8TB_Tokens <- cws_on_df(Ind_conc8TTokB, 
                      text_column = "text_clean",
                      id_column = "DocId",
                      model = "trftc_shunpao:zh:cws",
                      detailed_output = FALSE,
                      token_separator = " ",
                      verbose = TRUE
)

# remove noisy outputs 
Ind_conc8TB_Tokens_filt <- Ind_conc8TB_Tokens %>% filter(stringr::str_detect(Ind_conc8TB_Tokens$Text, "[\\p{Han}]"))


# Remove blank spaces that remain
Ind_conc8TB_Tokens_filt$Text <- str_squish(Ind_conc8TB_Tokens_filt$Text) 

Ind_concT1_Tokens <- unique(Ind_concT1_Tokens)
Ind_conc8TA_Tokens_filt <- unique(Ind_conc8TA_Tokens_filt)
Ind_conc8TB_Tokens_filt <- unique(Ind_conc8TB_Tokens_filt)
Ind_concT1_Tokens_filt <- unique(Ind_concT1_Tokens_filt)
Ind_conc9T_Tokens_filt <- unique(Ind_conc9T_Tokens_filt)
Ind_conc7T_Tokens_filt <- unique(Ind_conc7T_Tokens_filt)

# Save file
write_csv(Ind_concT1_Tokens, "Ind_concT1_Tokens.csv")
write_csv(Ind_concT1_Tokens_filt, "Ind_concT1_Tokens_filt.csv")
write_csv(Ind_conc9T_Tokens, "Ind_conc9T_Tokens.csv")
write_csv(Ind_conc9T_Tokens_filt, "Ind_conc9T_Tokens_filt.csv")
write_csv(Ind_conc7T_Tokens_filt, "Ind_conc7T_Tokens_filt.csv")
write_csv(Ind_conc8TA_Tokens_filt, "Ind_conc8TA_Tokens_filt.csv")
write_csv(Ind_conc8TB_Tokens_filt, "Ind_conc8TB_Tokens_filt.csv")


# Reconstitute the Ind_conc8TTok file
Ind_conc8T_Tokens_filt <- bind_rows(Ind_conc8TA_Tokens_filt, Ind_conc8TB_Tokens_filt)
Ind_conc8T_Tokens_filt <- unique(Ind_conc8T_Tokens_filt)


# save objects in .RData file
save.image('indTerm.RData')

# preprocess
# I process the four files successively
# I do ,ot change the standard names in the script
# I save each results with the standard names as suffix for reuse if necessary
# Example "out" becomes "Ind_conc8TB_Tokens_filt_out"

# create list of stopwords 

library(stopwords)
# https://stopwords.quanteda.io/

# list all sources 
stopwords::stopwords_getsources()
# list languages for a specific source: 3 sources for Chinese
stopwords::stopwords_getlanguages("marimo") # two Chinese: zh_tw (taiwan) and zh_cn
stopwords::stopwords_getlanguages("stopwords-iso")
stopwords::stopwords_getlanguages("misc")

# extract stop words from different dictionaries 

zh_iso_stopwords <- stopwords(language = "zh", source = "stopwords-iso")
zh_marimo_tw <- stopwords(language = "zh_tw", source = "marimo")
zh_misc <- stopwords(language = "zh", source = "misc")

stop_iso <- as.data.frame(zh_iso_stopwords) 
stop_iso <- stop_iso %>% mutate(word = zh_iso_stopwords)
stop_iso$zh_iso_stopwords <- NULL

stop_marimo <- as.data.frame(zh_marimo_tw) 
stop_marimo <- stop_marimo %>% mutate(word = zh_marimo_tw)
stop_marimo$zh_marimo_tw <- NULL

stop_misc <- as.data.frame(zh_misc) 
stop_misc <- stop_misc %>% mutate(word = zh_misc)
stop_misc$zh_misc <- NULL

# Combine all stop words

stop_all <- bind_rows(stop_iso, stop_marimo, stop_misc) %>% unique()

# join tokenized text with metatada 

zwh_doc <- zwh_ft_shrt %>% select(DocId, Date, LengTx) %>% 
  mutate(year = stringr::str_sub(Date,0,4)) 
zwh_tok_clean <- inner_join(zwh_doc, zwh_tok2_filtered)

meta <- zwh_tok_clean %>% transmute(DocId, Date, year, LengTx)

corpus <- stm::textProcessor(zwh_tok_clean$Text,
                             metadata = meta, 
                             stem = FALSE, 
                             wordLengths = c(2, Inf), 
                             verbose = FALSE, 
                             customstopwords = stop_all$word)

words <- as_tibble(corpus$vocab) 

stm::plotRemoved(corpus$documents, lower.thresh = c(0,10, by=5))


out <- stm::prepDocuments(corpus$documents, 
                          corpus$vocab, 
                          corpus$meta, 
                          lower.thresh = 2)

# inspect words and docs removed
wordsremoved <- as_tibble(out$words.removed) 
docremoved <- as_tibble(out$docs.removed) 

set.seed(1111)
K<-seq(5,15, by=5) 
kresult <- searchK(out$documents, out$vocab, K,  data=out$meta, prevalence =~ year, verbose=FALSE)
plot(kresult)


# 5-topic model
mod.5 <- stm::stm(out$documents, 
                  out$vocab, K=5, 
                  data=out$meta, 
                  prevalence =~ year, 
                  verbose = FALSE)

# 10-topic model
mod.10 <- stm::stm(out$documents, 
                   out$vocab, K=10, 
                   data=out$meta, 
                   prevalence =~ year, 
                   verbose = FALSE)

# 15-topic model
mod.15 <- stm::stm(out$documents, 
                   out$vocab, K=15, 
                   data=out$meta, 
                   prevalence =~ year,  
                   verbose = FALSE)

# estimate time effect (year)

year5 <- stm::estimateEffect(1:5 ~ year, mod.5, meta=out$meta)
year10 <- stm::estimateEffect(1:10 ~ year, mod.10, meta=out$meta)
year15 <- stm::estimateEffect(1:15 ~ year, mod.15, meta=out$meta)


# save models 

save.image('zwhstm.RData')


# explore topics 

# use stm insights 

library(stminsights)
run_stminsights()


# General CONCORDANCE search [Original Old ]
# 1 - Create empty dataframe as a container for the DFs that each individual search will create
complete_dft <- data.frame()

# 2 - Launch search
for (name in ListTrms) {
  print(name)
  
  term <-paste0('"', name, '"')
  
  # 3 - Save all results to individual dataframes for each name
  dft <- enpchina::search_concordance(term, corpus = "shunpao-revised", context_size = 120)
  
  # 4 - collect each individual dataframe in one giant dataframe
  complete_dft <- rbind(complete_dft, dft)
  dft <- dft %>% mutate(name = term) # add term to keep track
  
}


# Extraction of the year from the original date column
ListTrmsConc <- complete_dft %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date)) 

# Save results file
write.csv(ListTrmsConc, "ListTrmsConc.csv")


fiori <- search_documents("fiori", "proquest")
fioritxt <- get_documents(fiori, "proquest")
fiorizh <- search_documents("", "proquest")






