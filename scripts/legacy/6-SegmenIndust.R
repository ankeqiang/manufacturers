# My purpose is to compile files with articles extracted from the initial search based on the 384 industrialists
# The method is to constitute a sample of files with the count of the number of characters and to create files by threshold.
# The objective is to check whether the lengthy articles are genuine articles or the result of bad segmentation
# The second objective if to identify ways to improve the segmentation of the articles based on identifiable separators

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



##### TECHNICAL SEARCH IN SB #####
#Technical operation to count the number of characters by article

# Creation of the 1927 work file from the original search files
ArtLen27 <- ListIndust27_full_text %>% select(DocID, Title, Text)

# Count the number of characters in each article
ArtLen27 <- ArtLen27 %>% mutate(Count = str_length(Text))

# Group by length of articles
ArtLen27Count <- ArtLen27 %>% group_by(Count) %>% count()
# Create files by filtering by length of articles
# Articles with more than 2000 characters
Len27a <- ArtLen27 %>% filter(Count > 2000)
# Articles with 1000-1999 characters
Len27b <- ArtLen27 %>% filter(Count > 1000, Count < 2000)
# Articles with 500-999 characters
Len27c <- ArtLen27 %>% filter(Count > 500, Count < 999)
# Articles with 200-499 characters
Len27d <- ArtLen27 %>% filter(Count > 200, Count < 499)
# Articles with 100-199 characters
Len27e <- ArtLen27 %>% filter(Count > 100, Count < 199)
# Articles with 50-99 characters
Len27f <- ArtLen27 %>% filter(Count > 50, Count < 99)
# Articles with 50-49 characters
Len27g <- ArtLen27 %>% filter(Count > 20, Count < 49)
# Articles with less than 20 characters
Len27h <- ArtLen27 %>% filter(Count < 20)

Len27aS <- unique(Len27a)
Len27bS <- unique(Len27b)
Len27cS <- unique(Len27c)
Len27dS <- unique(Len27d)
Len27eS <- unique(Len27e)
Len27fS <- unique(Len27f)
Len27gS <- unique(Len27g)
Len27hS <- unique(Len27h)

# Save results files
write_csv(Len27aS, "Len27aS.csv")
write_csv(Len27bS, "Len27bS.csv")
write_csv(Len27cS, "Len27cS.csv")
write_csv(Len27dS, "Len27dS.csv")
write_csv(Len27eS, "Len27eS.csv")
write_csv(Len27fS, "Len27fS.csv")
write_csv(Len27gS, "Len27gS.csv")



# Creation of the 1937 work file from the original search files
ArtLen37 <- ListIndust37_full_text %>% select(DocID, Title, Text)

# Count the number of characters in each article
ArtLen37 <- ArtLen37 %>% mutate(Count = str_length(Text))

# Group by length of articles
ArtLen37Count <- ArtLen37 %>% group_by(Count) %>% count()
# Create files by filtering by length of articles
# Articles with more than 2000 characters
Len37a <- ArtLen37 %>% filter(Count > 2000)
# Articles with 1000-1999 characters
Len37b <- ArtLen37 %>% filter(Count > 1000, Count < 2000)
# Articles with 500-999 characters
Len37c <- ArtLen37 %>% filter(Count > 500, Count < 999)
# Articles with 200-499 characters
Len37d <- ArtLen37 %>% filter(Count > 200, Count < 499)
# Articles with 100-199 characters
Len37e <- ArtLen37 %>% filter(Count > 100, Count < 199)
# Articles with 50-99 characters
Len37f <- ArtLen37 %>% filter(Count > 50, Count < 99)
# Articles with 50-49 characters
Len37g <- ArtLen37 %>% filter(Count > 20, Count < 49)
# Articles with less than 20 characters
Len37h <- ArtLen37 %>% filter(Count < 20)

Len37aS <- unique(Len37a)
Len37bS <- unique(Len37b)
Len37cS <- unique(Len37c)
Len37dS <- unique(Len37d)
Len37eS <- unique(Len37e)
Len37fS <- unique(Len37f)
Len37gS <- unique(Len37g)
Len37hS <- unique(Len37h)

# Save results files
write_csv(Len37aS, "Len37aS.csv")
write_csv(Len37bS, "Len37bS.csv")
write_csv(Len37cS, "Len37cS.csv")
write_csv(Len37dS, "Len37dS.csv")
write_csv(Len37eS, "Len37eS.csv")
write_csv(Len37fS, "Len37fS.csv")
write_csv(Len37gS, "Len37gS.csv")



# Creation of the 1947 work file from the original search files
ArtLen47 <- ListIndust47_full_text %>% select(DocID, Title, Text)

# Count the number of characters in each article
ArtLen47 <- ArtLen47 %>% mutate(Count = str_length(Text))

# Group by length of articles
ArtLen47Count <- ArtLen47 %>% group_by(Count) %>% count()
# Create files by filtering by length of articles
# Articles with more than 2000 characters
Len47a <- ArtLen47 %>% filter(Count > 2000)
# Articles with 1000-1999 characters
Len47b <- ArtLen47 %>% filter(Count > 1000, Count < 2000)
# Articles with 500-999 characters
Len47c <- ArtLen47 %>% filter(Count > 500, Count < 999)
# Articles with 200-499 characters
Len47d <- ArtLen47 %>% filter(Count > 200, Count < 499)
# Articles with 100-199 characters
Len47e <- ArtLen47 %>% filter(Count > 100, Count < 199)
# Articles with 50-99 characters
Len47f <- ArtLen47 %>% filter(Count > 50, Count < 99)
# Articles with 50-49 characters
Len47g <- ArtLen47 %>% filter(Count > 20, Count < 49)
# Articles with less than 20 characters
Len47h <- ArtLen47 %>% filter(Count < 20)

Len47aS <- unique(Len47a)
Len47bS <- unique(Len47b)
Len47cS <- unique(Len47c)
Len47dS <- unique(Len47d)
Len47eS <- unique(Len47e)
Len47fS <- unique(Len47f)
Len47gS <- unique(Len47g)
Len47hS <- unique(Len47h)

# Save results files
write_csv(Len47aS, "Len47aS.csv")
write_csv(Len47bS, "Len47bS.csv")
write_csv(Len47cS, "Len47cS.csv")
write_csv(Len47dS, "Len47dS.csv")
write_csv(Len47eS, "Len47eS.csv")
write_csv(Len47fS, "Len47fS.csv")
write_csv(Len47gS, "Len47gS.csv")



# Creation of the 1917 work file from the original search files
ArtLen17 <- ListIndust17_full_text %>% select(DocID, Title, Text)

# Count the number of characters in each article
ArtLen17 <- ArtLen17 %>% mutate(Count = str_length(Text))

# Group by length of articles
ArtLen17Count <- ArtLen17 %>% group_by(Count) %>% count()
# Create files by filtering by length of articles
# Articles with more than 2000 characters
Len17a <- ArtLen17 %>% filter(Count > 2000)
# Articles with 1000-1999 characters
Len17b <- ArtLen17 %>% filter(Count > 1000, Count < 2000)
# Articles with 500-999 characters
Len17c <- ArtLen17 %>% filter(Count > 500, Count < 999)
# Articles with 200-499 characters
Len17d <- ArtLen17 %>% filter(Count > 200, Count < 499)
# Articles with 100-199 characters
Len17e <- ArtLen17 %>% filter(Count > 100, Count < 199)
# Articles with 50-99 characters
Len17f <- ArtLen17 %>% filter(Count > 50, Count < 99)
# Articles with 50-49 characters
Len17g <- ArtLen17 %>% filter(Count > 20, Count < 49)
# Articles with less than 20 characters
Len17h <- ArtLen17 %>% filter(Count < 20)

Len17aS <- unique(Len17a)
Len17bS <- unique(Len17b)
Len17cS <- unique(Len17c)
Len17dS <- unique(Len17d)
Len17eS <- unique(Len17e)
Len17fS <- unique(Len17f)
Len17gS <- unique(Len17g)
Len17hS <- unique(Len17h)

# Save results files
write_csv(Len17aS, "Len17aS.csv")
write_csv(Len17bS, "Len17bS.csv")
write_csv(Len17cS, "Len17cS.csv")
write_csv(Len17dS, "Len17dS.csv")
write_csv(Len17eS, "Len17eS.csv")
write_csv(Len17fS, "Len17fS.csv")
write_csv(Len17gS, "Len17gS.csv")


# Creation of the 1907 work file from the original search files
ArtLen07 <- ListIndust07_full_text %>% select(DocID, Title, Text)

# Count the number of characters in each article
ArtLen07 <- ArtLen07 %>% mutate(Count = str_length(Text))

# Group by length of articles
ArtLen07Count <- ArtLen07 %>% group_by(Count) %>% count()
# Create files by filtering by length of articles
# Articles with more than 2000 characters
Len07a <- ArtLen07 %>% filter(Count > 2000)
# Articles with 1000-1999 characters
Len07b <- ArtLen07 %>% filter(Count > 1000, Count < 2000)
# Articles with 500-999 characters
Len07c <- ArtLen07 %>% filter(Count > 500, Count < 999)
# Articles with 200-499 characters
Len07d <- ArtLen07 %>% filter(Count > 200, Count < 499)
# Articles with 100-199 characters
Len07e <- ArtLen07 %>% filter(Count > 100, Count < 199)
# Articles with 50-99 characters
Len07f <- ArtLen07 %>% filter(Count > 50, Count < 99)
# Articles with 50-49 characters
Len07g <- ArtLen07 %>% filter(Count > 20, Count < 49)
# Articles with less than 20 characters
Len07h <- ArtLen07 %>% filter(Count < 20)

Len07aS <- unique(Len07a)
Len07bS <- unique(Len07b)
Len07cS <- unique(Len07c)
Len07dS <- unique(Len07d)
Len07eS <- unique(Len07e)
Len07fS <- unique(Len07f)
Len07gS <- unique(Len07g)
Len07hS <- unique(Len07h)

# Save results files
write_csv(Len07aS, "Len07aS.csv")
write_csv(Len07bS, "Len07bS.csv")
write_csv(Len07cS, "Len07cS.csv")
write_csv(Len07dS, "Len07dS.csv")
write_csv(Len07eS, "Len07eS.csv")
write_csv(Len07fS, "Len07fS.csv")
write_csv(Len07gS, "Len07gS.csv")



# Creation of the 1897 work file from the original search files
ArtLen97 <- ListIndust97_full_text %>% select(DocID, Title, Text)

# Count the number of characters in each article
ArtLen97 <- ArtLen97 %>% mutate(Count = str_length(Text))

# Group by length of articles
ArtLen97Count <- ArtLen07 %>% group_by(Count) %>% count()
# Create files by filtering by length of articles
# Articles with more than 2000 characters
Len97a <- ArtLen97 %>% filter(Count > 2000)
# Articles with 1000-1999 characters
Len97b <- ArtLen97 %>% filter(Count > 1000, Count < 2000)
# Articles with 500-999 characters
Len97c <- ArtLen97 %>% filter(Count > 500, Count < 999)
# Articles with 200-499 characters
Len97d <- ArtLen97 %>% filter(Count > 200, Count < 499)
# Articles with 100-199 characters
Len97e <- ArtLen97 %>% filter(Count > 100, Count < 199)
# Articles with 50-99 characters
Len97f <- ArtLen97 %>% filter(Count > 50, Count < 99)
# Articles with 50-49 characters
Len97g <- ArtLen97 %>% filter(Count > 20, Count < 49)
# Articles with less than 20 characters
Len97h <- ArtLen97 %>% filter(Count < 20)

Len97aS <- unique(Len97a)
Len97bS <- unique(Len97b)
Len97cS <- unique(Len97c)
Len97dS <- unique(Len97d)
Len97eS <- unique(Len97e)
Len97fS <- unique(Len97f)
Len97gS <- unique(Len97g)
Len97hS <- unique(Len97h)

# Save results files
write_csv(Len97aS, "Len97aS.csv")
write_csv(Len97bS, "Len97bS.csv")
write_csv(Len97cS, "Len97cS.csv")
write_csv(Len97dS, "Len97dS.csv")
write_csv(Len97eS, "Len97eS.csv")
write_csv(Len97fS, "Len97fS.csv")
write_csv(Len97gS, "Len97gS.csv")



# Some articles contain signs that may provide a clue for further segmentation