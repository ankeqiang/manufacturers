library(enpchina)
library(dplyr)
library(lubridate)
library(ggplot2)
library(tidygraph)
library(stringr)
library(tidyr)
library(tidyverse)
library(tidytext)


### List of  individuals whose name was retrieved in English only (all from the same bilingual source 環球中國名人傳略)
# Create vector
  

ListSupt2 <- unlist(name_eng)
ListSupt2_vec <- paste0("(", paste(ListSupt2, sep = "", collapse = "|"), ")$")

# Search the terms in IMH-zh, using the function search_documents() : 

# 1 - Create empty dataframe as a container for the DFs that each individual search will create
ListSupt2_df <- data.frame()

# 2 - Launch search
for (name in ListSupt2) {
  print(name)
  term <-paste0('"', name, '"') 
  
  # 3 - Save all results to individual data frames for each name
  df5 <- enpchina::search_documents(term, "imh-zh")
  df5 <- df5 %>% mutate(name = term) # add term to keep track
  
  # 4 - collect each individual dataframe in one giant dataframe
  ListSupt2_df <- rbind(ListSupt2_df, df5)
  
}
  

list_search_fields("imh-zh")
  