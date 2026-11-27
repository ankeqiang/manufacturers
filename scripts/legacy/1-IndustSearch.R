# This is a study based on the extraction of texts based on a list of names of industrialists in the Chinese press.
# The list includes the 384 owners/managers of the largest factories in Shanghai in terms of capital or workforce


# My purpose is to extract all the texts that mention any of these names and to extract all the NEs mentioned in these texts.
# The second stage of this survey is to link these entities to events.

# Upload required libraries 
library(histtext)
library(lubridate)
library(tidygraph)
library(tidyverse)
library(tidytext)


# list all available corpora 
histtext::list_corpora()

# save objects in .RData file
save.image('sb47.RData')
# export file

# Re-upload saved RData file
load(file = "sb47.RData")

## Beginning of sample preparation script
# This is a reconstitution of a process that I implemented manually under Excel
# This reconstitution is meant to provide a basic script on how to proceed from a source file
# It cannot work without goign through a phase of manual editing
# One of the reasons is that we have issues with some Chinese character encoding

# Upload reference file on Shanghai industrialists
Manufacturing_1947_Paper <- read_delim("Manufacturing_1947_Paper.csv",
delim = ";", escape_double = FALSE, trim_ws = TRUE)

# Select the relevant columns to create the sample based on workforce or capital
Manu47 <- Manufacturing_1947_Paper %>% select(ID, Name_ZhT, Company_Zh, Workforce, Capital)
# Pre-process the file to compile the values for capital for each industrialist
# Select first sample based on capiral
# First drop all cells with no value
Manu47samp1 <- Manu47 %>% drop_na(Capital)
# Compute capital per person 
Manu47samp1 <- Manu47samp1 %>% group_by(Name_ZhT) %>% mutate(CapTot = sum(Capital))
# Select companies with capital above $300000000
Manu47samp1 <- Manu47samp1 %>% filter(CapTot >=300000000)
Manu47samp1 <- Manu47samp1 %>% select(-CapTot)
# Select second sample based on workforce
Manu47samp1 <- Manu47 %>% filter(Workforce >=300)
# Create single sample reference file
Manu47samp <- bind_rows(Manu47samp1, Manu47samp2)
# Remove duplicates
Manu47samp <- unique(Manu47samp)
# The sample contains 486 unique companies with capital above 300000000 or workforce above 300

# Select the industrialist column only to create the search list
Manu47Ind <- Manu47samp %>% select (Name_ZhT)
# Select unique names
Manu47Ind <- unique(Manu47Ind)
# Remove non sinograms (alphabet, punctuation, symbols)
Manu47Ind <- Manu47Ind %>% filter(!str_detect(Name_ZhT, "[^[\\p{Han}]]"))
# Correct one Chinese name
Manu47Ind <- Manu47Ind %>% mutate(Name_ZhT = str_replace(Name_ZhT, " 劉珍", ""))
# I obtain a list of 351 names
# The list curated manually has 384 names
# This is a discrepancy that I cannot resolve in the script itself
# The original file contain cells where several names are listed together
## End of sample preparation script

# Save file
write_csv(Manu47Ind, "Manu47Ind.csv")

##### ChatGPT
library(dplyr)
library(readr)
library(histtext)

# Load data
Manu47 <- read_delim("Manufacturing_1947_Paper.csv", ";") %>%
  select(ID, Name_ZhT, Company_Zh, Workforce, Capital)

# Handle missing data
Manu47 <- Manu47[!is.na(Manu47$Capital),]

# Compute total capital for each industrialist
Manu47 <- Manu47 %>%
  group_by(Name_ZhT) %>%
  mutate(CapTot = sum(Capital, na.rm=TRUE)) %>%
  ungroup()

# Filter companies with capital above 300000000 and workforce above 300
Manu47samp <- Manu47 %>%
  filter(CapTot >= 3e8 | Workforce >= 300)

# Select industrialist names
Manu47Ind <- Manu47samp %>%
  select(Name_ZhT) %>%
  distinct() %>%
  filter(!grepl("[^\\p{Han}]", Name_ZhT)) %>%
  mutate(Name_ZhT = gsub(" 劉珍", "", Name_ZhT))

# Save file
write_csv(Manu47Ind, "Manu47Ind.csv")

# Continue with the rest of the script...

#####
### General search in the SB with the 384 names of industrialists 

# Upload the list of 384 industrialists 
Industrialists_384 <- read_csv("Industrialists_384.csv")
View(Industrialists_384)


# First I turn my list of names into a vector
# Create vector
ListIndust <- unlist(Industrialists_384)
ListIndust_vec <- paste0("(", paste(ListIndust, sep = "", collapse = "|"), ")$")

# Search the terms in the SB, using the function search_documents() : 

# 1 - Create an empty dataframe as a container for the DFs that each individual search will create
complete_df <- data.frame()

# 2 - Launch search
for (name in ListIndust) {
  print(name)
  term <-paste0('"', name, '"') 
  
# 3 - Save all results to individual data frames for each name (industrialist)
  df <- histtext::search_documents_ex(term, "shunpao-revised", dates= "1947")
  df <- df %>% mutate(name = term) # add term to keep track
  
# 4 - collect each individual dataframe in one giant dataframe
  complete_df <- rbind(complete_df, df)
  
}


# Extraction of the year from the original date column
Ind47sb <- complete_df 
Ind47sb <- ListIndAll %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date)) 

# Save results file
write.csv(Ind47sb, "Ind47sb.csv")

# Retrieve the full text for each term using the function get_documents()
Ind47sb_ft <- histtext::get_documents(Ind47sb, "shunpao-revised")
# Remove duplicates
Ind47sb_ft <- unique(Ind47sb_ft)

# Create a column with the number of characters in text
Ind47sb_ft <- Ind47sb_ft %>% mutate(Count = (nchar(Text)))

# Remove the Source column
Ind47sb_ft <- Ind47sb_ft %>% select(-Source)

# Remove empty rows (Text)
Ind47sb_ft <- Ind47sb_ft %>% filter(!is.na(Text))

# Save results file
write.csv(Ind47sb_ft, "Ind47sb_ft.csv")

# Perform NER (Name Entity Recognition) to extract the name of persons, organizations, and places related to the two searched terms
Ind47sb_ner <- histtext::ner_on_corpus(Ind47sb_ft, "shunpao-revised") 

# Select the PER only
Ind47sb_nerPER <- Ind47sb_ner %>% filter(Type == "PERSON")

# Select the PERSON and DocId columns for matching with the full text file
Ind47sbPER <- Ind47sb_nerPER %>% select(DocId, Text)
# Rename the Text column
Ind47sbPER <- Ind47sbPER %>% rename(Name_ZhT = Text)
# Save results file
write.csv(Ind47sbPER, "Ind47sbPER.csv")


# Add the name of the matched person (industrialist) to the full text file
Ind47sb_ftj <- inner_join(Ind47sb_ft, Ind47sbPER)
Ind47sb_ftj <- unique(Ind47sb_ftj)
Ind47sb_ftj <- Ind47sb_ftj %>% select(-Title, -Date, -Count)
# The join creates a huge 1.4 Go file. No need to save it
# This adds each name to the article in which the name appears
# It duplicates the number of articles
# I need the information to segment the long articles

# Since it creates a useless long file, I keep only the DocId and the Name_Zht columns
Ind47sb_ftjn <- Ind47sb_ftj %>% select(DocId, Name_ZhT)
# Save results file
write.csv(Ind47sb_ftjn, "Ind47sb_ftjn.csv")

# Search the same 384 industrialists through concordance
# The aim is to locate industrialists more precisely in the long articles
# The hypothesis is to use the string match to TM

 
# Search the terms in the SB, using the function search_documents() : 
# 1 - Create empty dataframe as a container for the DFs that each individual search will create
complete_df2 <- data.frame()

# 2 - Launch search
for (name in ListIndust) {
  print(name)
  term <-paste0('"', name, '"') 
  
  # 3 - Save all results to individual data frames for each name
  df2 <- histtext::search_concordance_ex(term, corpus="shunpao-revised", context_size = 500, dates="1947")
  df2 <- df2 %>% mutate(name = term) # add term to keep track
  
  # 4 - collect each individual dataframe in one giant dataframe
  complete_df2 <- rbind(complete_df2, df2)
  
}

Ind47sb_conc <- complete_df2

# Count number of characters in text
Ind47sb_conc <- Ind47sb_conc %>% mutate(Cbef = (nchar(Before)))
Ind47sb_conc <- Ind47sb_conc %>% mutate(Cafr = (nchar(After)))

#I remove the quotation marks from the name column
Ind47sb_conc <- Ind47sb_conc %>% mutate(name = str_remove_all(name, "\""))

# Save results under two names based on context size
write.csv(Ind47sb_conc, "Ind47sb_conc350.csv")
write.csv(Ind47sb_conc, "Ind47sb_conc500.csv")

# Upload Concordance files
Ind47sb_conc350 <- read.csv("~/Industrialists/Ind47sb_conc350.csv")
Ind47sb_conc500 <- read.csv("~/Industrialists/Ind47sb_conc500.csv")


# Remove unamed columns
Ind47sb_conc350 <- Ind47sb_conc350 %>% select(-Source, -Title)
Ind47sb_conc500 <- Ind47sb_conc500 %>% select(-Source, -Title)

# Paste together the matched string
Ind47sb_conc350 <- Ind47sb_conc350 %>% mutate(Ind47sb_conc350, String = paste(Before, Matched, After))
Ind47sb_conc500 <- Ind47sb_conc500 %>% mutate(Ind47sb_conc500, String = paste(Before, Matched, After))

# Count number of characters in String
Ind47sb_conc350 <- Ind47sb_conc350 %>% mutate(Count2 = (nchar(String)))
Ind47sb_conc500 <- Ind47sb_conc500 %>% mutate(Count2 = (nchar(String)))

# Retrieve the Count data from Ind47sb_ft to add to concordance files
Ind47sb_ft_count <- Ind47sb_ft %>% select(DocId, Count)
# Add Count data to concordance files
Ind47sb_conc350 <- left_join(Ind47sb_conc350, Ind47sb_ft_count)
Ind47sb_conc500 <- left_join(Ind47sb_conc500, Ind47sb_ft_count)

# Selection of the articles based on length for each file
Ind47sb_conc350f <- Ind47sb_conc350 %>% filter(Count >350)
# This is the concordance file for articles longer than 350 characters
# Count is the length column for full text, not String (Count2)
Ind47sb_conc500f <- Ind47sb_conc500 %>% filter(Count >500)
Ind47sb_conc350f2 <- Ind47sb_conc350 %>% filter(Count <350)
Ind47sb_conc500f2 <- Ind47sb_conc500 %>% filter(Count <500)

# Simplification of the concordance files
Ind47sb_conc350fa <- Ind47sb_conc350f %>% select(DocId, name, String, Count)
Ind47sb_conc500fa <- Ind47sb_conc500f %>% select(DocId, name, String, Count)
Ind47sb_conc350f2a <- Ind47sb_conc350f2 %>% select(DocId, name, String, Count)
Ind47sb_conc500f2a <- Ind47sb_conc500f2 %>% select(DocId, name, String, Count)

# Tentative protocol to find the String data in the original full text files
# Add marker at beginning end of String (e.g. XXXXX)
# Replace text in full text with String
# Use the marker to segment the long articles (manuel processing)
# Remove the marker from final edited file

# Create column with marker  (e.g. XXXXX)
Ind47sb_conc350fa <- Ind47sb_conc350fa %>% mutate(Marker = "XXXXX")
# Concatenate Marker and String columns
Ind47sb_conc350fa <- Ind47sb_conc350fa %>% mutate(Ind47sb_conc350fa, StrM = paste(Marker, String))

# Create new file (string350fa) with only the two string columns
string350fa <- Ind47sb_conc350fa %>% select(String, StrM)
# Subset the first 15 characters in the string columns
string350fa <- string350fa %>% mutate(String2 = str_sub(String, 1, 15))
string350fa <- string350fa %>% mutate(StringM = str_sub(StrM, 1, 15))
# Remove the original string columns
string350fa <- string350fa %>% select(String2, StringM)
# Concatenate with " = " as separator
string350fa <- string350fa %>% mutate(stringcorr = paste(String2, StringM, sep = " = "))
# Select only the stringcoor colum
corr350fa <- string350fa %>% select(stringcorr)
# Save results
write_csv(corr350fa, "corr350fa.csv")
# Save results as text file
write.table(corr350fa, file = "corr350fa.txt",
            row.names = FALSE)

# Manual correction: remove quotation marks and column title in text file

# Replace the content of corr350fa in new column Text2 for full text

Zest <- Ind47sb_ft
stringcorr  <- file("corr350fa.txt", open = "r")

while (length(oneLine <- readLines(stringcorr, n = 1, warn = FALSE)) > 0) {
  sp <- strsplit(oneLine, split=" = ")
  Zest$Text <- Zest$Text %>% str_replace_all(sp[[1]][1], sp[[1]][2])
}

# Rename Text column
Zest <- Zest %>% rename(Text2 = Text)
# Select Text2 column only
Zest2 <- Zest %>% select(DocId, Text2)
# Add Text2 to Ind47sb_ft
Ind47sb_ft <- left_join(Ind47sb_ft, Zest2)
# Save file
write_csv(Ind47sb_ft, "Ind47sb_ft.csv")


# XXX

# save objects in .RData file
save.image('sb47.RData')

###NOT USED FOR 1947
# Selection of specific years through filtering by year
ListIndust47 <- ListIndAll %>% filter(Year==1947)
ListIndust37 <- ListIndAll %>% filter(Year==1937)
ListIndust27 <- ListIndAll %>% filter(Year==1927)
ListIndust17 <- ListIndAll %>% filter(Year==1917)
ListIndust07 <- ListIndAll %>% filter(Year==1907)
ListIndust97 <- ListIndAll %>% filter(Year==1897)

ListIndust12 <- ListIndAll %>% filter(Year==1912)
ListIndust22 <- ListIndAll %>% filter(Year==1922)

# Save results files
write.csv(ListIndust47, "ListIndust47.csv")
write.csv(ListIndust27, "ListIndust27.csv")
write.csv(ListIndust17, "ListIndust17_.csv")
write.csv(ListIndust07, "ListIndust07.csv")
write.csv(ListIndust97, "ListIndust97.csv")

write.csv(ListIndust12, "ListIndust12.csv")
write.csv(ListIndust22, "ListIndust22.csv")


# 1 - I retrieve the full text for each term using the function get_documents()
ListIndust47_full_text <- histtext::get_documents(ListIndust47, "shunpao-revised")
ListIndust37_full_text <- histtext::get_documents(ListIndust37, "shunpao-revised")
ListIndust27_full_text <- histtext::get_documents(ListIndust27, "shunpao-revised")
ListIndust17_full_text <- histtext::get_documents(ListIndust17, "shunpao-revised")
ListIndust07_full_text <- histtext::get_documents(ListIndust07, "shunpao-revised")
ListIndust97_full_text <- histtext::get_documents(ListIndust97, "shunpao-revised")

ListIndust12_full_text <- histtext::get_documents(ListIndust12, "shunpao-revised")
ListIndust22_full_text <- histtext::get_documents(ListIndust22, "shunpao-revised")

# Save results file
write.csv(ListIndust47_full_text, "ListIndust47_full_text.csv", row.names = FALSE)
write.csv(ListIndust37_full_text, "ListIndust37_full_text.csv", row.names = FALSE)
write.csv(ListIndust27_full_text, "ListIndust27_full_text.csv", row.names = FALSE)
write.csv(ListIndust17_full_text, "ListIndust17_full_text.csv", row.names = FALSE)
write.csv(ListIndust07_full_text, "ListIndust07_full_text.csv", row.names = FALSE)
write.csv(ListIndust97_full_text, "ListIndust97_full_text.csv", row.names = FALSE)

write.csv(ListIndust12_full_text, "ListIndust12_full_text.csv", row.names = FALSE)
write.csv(ListIndust22_full_text, "ListIndust22_full_text.csv", row.names = FALSE)

# Create single file for all 6 years
ListIndustSmple <- bind_rows(ListIndust47_full_text, ListIndust37_full_text, ListIndust27_full_text, ListIndust17_full_text, ListIndust07_full_text, ListIndust97_full_text)
# Create single file for additional 2 years
ListIndustSmple2 <- bind_rows(ListIndust12_full_text, ListIndust22_full_text)


# Save results file
write.csv(ListIndustSmple, "ListIndustSmple.csv", row.names = FALSE)
write.csv(ListIndustSmple2, "ListIndustSmple2.csv", row.names = FALSE)

# 2 - I Rename DocID column to Id in the full text files to enable join by Id
ListIndust47_full_text <- ListIndust47_full_text %>% rename(Id = DocID)
ListIndust37_full_text <- ListIndust37_full_text %>% rename(Id = DocID)
ListIndust27_full_text <- ListIndust27_full_text %>% rename(Id = DocID)
ListIndust17_full_text <- ListIndust17_full_text %>% rename(Id = DocID)
ListIndust07_full_text <- ListIndust07_full_text %>% rename(Id = DocID)
ListIndust97_full_text <- ListIndust97_full_text %>% rename(Id = DocID)

ListIndust12_full_text <- ListIndust12_full_text %>% rename(Id = DocID)
ListIndust22_full_text <- ListIndust22_full_text %>% rename(Id = DocID)

# Create single file for all 6 years
ListIndustSmpl2 <- bind_rows(ListIndust47_full_text, ListIndust37_full_text, ListIndust27_full_text, ListIndust17_full_text, ListIndust07_full_text, ListIndust97_full_text)

# Create single file for additional 2 years
ListIndustSmple2a <- bind_rows(ListIndust12_full_text, ListIndust22_full_text)

# Extraction of the year from the original date column
ListIndustSmple2a$Year <- substr(ListIndustSmple2a$Date, 1, 4) 

# Count number of characters in text
ListIndustSmple2a <- ListIndustSmple2a %>% mutate(Count = (nchar(Text)))


# Save results file
write.csv(ListIndustSmpl2, "ListIndustSmpl2.csv", row.names = FALSE)
write.csv(ListIndustSmple2a, "ListIndustSmple2a.csv", row.names = FALSE)

# The extraction retrieves 1822 entries for 1947, 2239 for 1937, 1341 for 1927, 198 for 1917, 43 for 1907, 23 for 1897,52 for 1912, 1046 for 1922

# I perform NER (Name Entity Recognition) to extract the name of persons, organizations, and places related to the two searched terms
ListIndust47_ner_results <- histtext::ner_on_corpus(ListIndust47_full_text, "shunpao-revised") 
ListIndust37_ner_results <- histtext::ner_on_corpus(ListIndust37_full_text, "shunpao-revised") 
ListIndust27_ner_results <- histtext::ner_on_corpus(ListIndust27_full_text, "shunpao-revised") 
ListIndust17_ner_results <- histtext::ner_on_corpus(ListIndust17_full_text, "shunpao-revised") 
ListIndust07_ner_results <- histtext::ner_on_corpus(ListIndust07_full_text, "shunpao-revised") 
ListIndust97_ner_results <- histtext::ner_on_corpus(ListIndust97_full_text, "shunpao-revised") 



ListIndust12_ner_results <- histtext::ner_on_corpus(ListIndust12_full_text, "shunpao-revised") 
ListIndust22_ner_results <- histtext::ner_on_corpus(ListIndust22_full_text, "shunpao-revised") 

# Save results file
write.csv(ListIndust12_ner_results, "ListIndust12_ner_results.csv")
write.csv(ListIndust22_ner_results, "ListIndust22_ner_results.csv")

write.csv(ListIndust37_ner_results, "ListIndust37_ner_results.csv")
write.csv(ListIndust27_ner_results, "ListIndust27_ner_results.csv")

# NER extracts 14378 entities for 1947,  16521 for 1937,  10062 for 1927, 1117 for 1917, 442 for 1907,  217 for 1897

# creation of a new Type2 column through an extraction of the type name
ListIndust47_ner_results <- ListIndust47_ner_results %>% mutate(Type2 = str_extract(Type, "GPE|PER|ORG|LOC"))
ListIndust37_ner_results <- ListIndust37_ner_results %>% mutate(Type2 = str_extract(Type, "GPE|PER|ORG|LOC"))
ListIndust27_ner_results <- ListIndust27_ner_results %>% mutate(Type2 = str_extract(Type, "GPE|PER|ORG|LOC"))
ListIndust17_ner_results <- ListIndust17_ner_results %>% mutate(Type2 = str_extract(Type, "GPE|PER|ORG|LOC"))
ListIndust07_ner_results <- ListIndust07_ner_results %>% mutate(Type2 = str_extract(Type, "GPE|PER|ORG|LOC"))
ListIndust97_ner_results <- ListIndust97_ner_results %>% mutate(Type2 = str_extract(Type, "GPE|PER|ORG|LOC"))

write_csv(ListIndust47_ner_results, "ListIndust47_ner_results.csv")
write_csv(ListIndust37_ner_results, "ListIndust37_ner_results.csv")
write_csv(ListIndust27_ner_results, "ListIndust27_ner_results.csv")
write_csv(ListIndust17_ner_results, "ListIndust17_ner_results.csv")
write_csv(ListIndust07_ner_results, "ListIndust07_ner_results.csv")
write_csv(ListIndust97_ner_results, "ListIndust97_ner_results.csv")

### End of section for the general search from names to NER

### Preliminary statistical exploration of NER results
# I count the results by type of entity
ListIndust47_ner_count <- ListIndust47_ner_results %>% 
  group_by(Type2) %>% 
  count() %>% View
ListIndust37_ner_count <- ListIndust37_ner_results %>% 
  group_by(Type2) %>% 
  count() %>% View
ListIndust27_ner_count <- ListIndust27_ner_results %>% 
  group_by(Type2) %>% 
  count() %>% View
ListIndust17_ner_count <- ListIndust17_ner_results %>% 
  group_by(Type2) %>% 
  count() %>% View
ListIndust07_ner_count <- ListIndust07_ner_results %>% 
  group_by(Type2) %>% 
  count() %>% View
ListIndust97_ner_count <- ListIndust97_ner_results %>% 
  group_by(Type2) %>% 
  count() %>% View

# I count the number of unique entities, without duplicates
ListIndust47_ner_count_uniq <- ListIndust47_ner_results %>% 
  distinct(Type2, Text) %>% 
  group_by(Type2) %>% 
  count() %>% rename(nuq = "n")
ListIndust37_ner_count_uniq <- ListIndust37_ner_results %>% 
  distinct(Type2, Text) %>% 
  group_by(Type2) %>% 
  count() %>% rename(nuq = "n")
ListIndust27_ner_count_uniq <- ListIndust27_ner_results %>% 
  distinct(Type2, Text) %>% 
  group_by(Type2) %>% 
  count() %>% rename(nuq = "n")
ListIndust17_ner_count_uniq <- ListIndust17_ner_results %>% 
  distinct(Type2, Text) %>% 
  group_by(Type2) %>% 
  count() %>% rename(nuq = "n")
ListIndust07_ner_count_uniq <- ListIndust07_ner_results %>% 
  distinct(Type2, Text) %>% 
  group_by(Type2) %>% 
  count() %>% rename(nuq = "n")
ListIndust97_ner_count_uniq <- ListIndust97_ner_results %>% 
  distinct(Type2, Text) %>% 
  group_by(Type2) %>% 
  count() %>% rename(nuq = "n")


# I draw a histogram of yearly results for the complete file
ggplot(data = ListIndAll) + 
  geom_bar(mapping = aes(x = Year))+ 
  labs(title = "Industrialists in the Shenbao (1872-1949)", 
       subtitle = "Mentions per year", 
       caption = "based on data extracted from the Shenbao",
       x = "Year",
       y = "number of mentions")

# I draw a histogram of yearly results for the period 1895-1949
# I filter the results
ListIndust2 <- ListIndAll %>% filter(Year>=1895 & Year<=1949)
ggplot(data = ListIndust2) + 
  geom_bar(mapping = aes(x = Year))+ 
  labs(title = "Industrialists in the Shenbao (1895-1949)", 
       subtitle = "Mentions per year", 
       caption = "based on data extracted from the Shenbao",
       x = "Year",
       y = "number of mentions")

# I draw a histogram of yearly results for the period 1915-1949
# I filter the results
ListIndust3 <- ListIndAll %>% filter(Year>=1915 & Year<=1949)
ggplot(data = ListIndust3) + 
  geom_bar(mapping = aes(x = Year))+ 
  labs(title = "Industrialists in the Shenbao (1895-1949)", 
       subtitle = "Mentions per year", 
       caption = "based on data extracted from the Shenbao",
       x = "Year",
       y = "number of mentions")



# I do a general CONCORDANCE search with the same 384 names of industrialists
# 1 - Create empty dataframe as a container for the DFs that each individual search will create
complete_df3 <- data.frame()

# 2 - Launch search
for (name in ListIndust) {
  print(name)
  
  term <-paste0('"', name, '"')
  
  # 3 - Save all results to individual dataframes for each name
  df3 <- histtext::search_concordance(term, corpus = "shunpao-revised", context_size = 120)
  
  # 4 - collect each individual dataframe in one giant dataframe
  complete_df3 <- rbind(complete_df3, df3)
  df3 <- df3 %>% mutate(name = term) # add term to keep track
  
}


# Save results file
write.csv(complete_df3, "ListIndustConc.csv", row.names = FALSE)

# Extraction of the year from the original date column
ListConcAll <- complete_df3 %>% 
  mutate(Date=lubridate::as_date(Date,"%y%m%d")) %>% 
  mutate(Year= year(Date)) 

# Save results file
write.csv(ListConcAll, "ListConcAll.csv")

# Selection of specific years through filtering by year
ListConc47 <- ListConcAll %>% filter(Year==1947)
ListConc37 <- ListConcAll %>% filter(Year==1937)
ListConc27 <- ListConcAll %>% filter(Year==1927)
ListConc17 <- ListConcAll %>% filter(Year==1917)
ListConc07 <- ListConcAll %>% filter(Year==1907)
ListConc97 <- ListConcAll %>% filter(Year==1897)

ListConc27U <- unique(ListConc27)

# Save results files
write_csv(ListConc47, "ListConc47.csv")
write_csv(ListConc37, "ListConc37.csv")
write_csv(ListConc27, "ListConc27.csv")
write_csv(ListConc17, "ListConc17.csv")
write_csv(ListConc07, "ListConc07.csv")
write_csv(ListConc97, "ListConc97.csv")

# I create a simplified version of the full_text files to join with the concordance files
ListIndust47_full_texts <- ListIndust47_full_text %>% select(Id, Text)
ListIndust37_full_texts <- ListIndust37_full_text %>% select(Id, Text)
ListIndust27_full_texts <- ListIndust27_full_text %>% select(Id, Text)
ListIndust17_full_texts <- ListIndust17_full_text %>% select(Id, Text)
ListIndust07_full_texts <- ListIndust07_full_text %>% select(Id, Text)
ListIndust97_full_texts <- ListIndust97_full_text %>% select(Id, Text)

# Join of the concordance files and the full text files
ListInd47_concfull <- inner_join(ListIndust47_full_texts, ListConc47, by = "Id")
ListInd37_concfull <- inner_join(ListIndust37_full_texts, ListConc37, by = "Id")
ListInd27_concfull <- inner_join(ListIndust27_full_texts, ListConc27, by = "Id")
ListInd17_concfull <- inner_join(ListIndust17_full_texts, ListConc17, by = "Id")
ListInd07_concfull <- inner_join(ListIndust07_full_texts, ListConc07, by = "Id")
ListInd97_concfull <- inner_join(ListIndust97_full_texts, ListConc97, by = "Id")

# I remove the duplicates
ListInd47_concfullU <- unique(ListInd47_concfull)
ListInd37_concfullU <- unique(ListInd37_concfull)
ListInd27_concfullU <- unique(ListInd27_concfull)
ListInd17_concfullU <- unique(ListInd17_concfull)
ListInd07_concfullU <- unique(ListInd07_concfull)
ListInd97_concfullU <- unique(ListInd97_concfull)


# Save results files
write_csv(ListInd47_concfullU, "ListInd47_concfull.csv")
write_csv(ListInd37_concfullU, "ListInd37_concfull.csv")
write_csv(ListInd27_concfullU, "ListInd27_concfull.csv")
write_csv(ListInd17_concfullU, "ListInd17_concfull.csv")
write_csv(ListInd07_concfullU, "ListInd07_concfull.csv")
write_csv(ListInd97_concfullU, "ListInd97_concfull.csv")


## Adding coding to the 1947 SB node file
ActOrg_NodeList2 <- left_join(ActOrg_NodeList, Institution_Coding) 
write_csv(ActOrg_NodeList2, "ActOrg_NodeList2.csv")

## Adding coding to the 1947 SB main file
Ind47SB <- Industrialists_1947_SB_Wrk2_1 
Ind47SB <- Ind47SB %>% rename(Institution = OrgEvent)
Institution_Coding2 <- Institution_Coding %>% rename(Institution = ID)
Ind47SB <- left_join(Ind47SB, Institution_Coding2) 
write_csv(Ind47SB, "Ind47SB.csv")

## Adding the FACT coding to individuals in the 1947 SB node file
Industrialists_384_code <- Industrialists_384_code %>% rename(ID = Name_ZhT)
ActOrg_NodeList2 <- left_join(ActOrg_NodeList, Industrialists_384_code) 
write_csv(ActOrg_NodeList2, "ActOrg_NodeList2.csv")






 









