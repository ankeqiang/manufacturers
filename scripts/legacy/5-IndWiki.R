# Industrialists in wikipedia


# Upload libraries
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



#Upload file
ner_工业家_实业家 <- read_delim("ner_工业家_实业家.csv",
";", escape_double = FALSE, trim_ws = TRUE)

# Rename file
IndWikZ <- ner_工业家_实业家

# Select Persons only
IndWikZp <- IndWikZ %>% filter(str_detect(type, "PER"))

# Select unique names in Title
IndWikZbio <- IndWikZ %>% distinct(title)

# I removed parenthesis
IndWikZbio <- IndWikZbio %>% mutate(title2 = str_extract(title, "([^(]+)"))

# I filter out names with dots in name
IndWikZbio <- IndWikZbio %>% filter((!str_detect(title2,"·")))

# I filter out names with more than 3 characters
IndWikZbio <- IndWikZbio %>% filter(nchar(title2) <= 3) 

# Rename title in IndWikZbio
IndWikZbio <-IndWikZbio %>% rename(Name_ZhS = title2)

# Join the Wiki list and the 384 list
IndW384 <- inner_join(IndWikZbio, Industrialists_384, by = "Name_ZhS")
# I obtain 8 matches


### Wikpedia English
IndWikE <- ner_industrialist_manufacturer

# Select Manufacturer only
IndWikEpM <- IndWikE %>% filter(str_detect(trigger_word, "manufacturer"))
# Select Persons only
IndWikEpM <- IndWikEpM %>% filter(str_detect(type, "PER"))
# Select unique names in Title
IndWikEpMU <- IndWikEpM %>% distinct(title)

# Select Industrialist only
IndWikEpIn <- IndWikE %>% filter(str_detect(trigger_word, "industrialist"))
# Select Persons only
IndWikEpIn <- IndWikEpIn %>% filter(str_detect(type, "PER"))
# Select unique names in Title
IndWikEpInU <- IndWikEpIn %>% distinct(title)


# Select Persons only in whole dataset
IndWikEp <- IndWikE %>% filter(str_detect(type, "PER"))

# Select unique names in Title
IndWikEbio <- IndWikE %>% distinct(title)

