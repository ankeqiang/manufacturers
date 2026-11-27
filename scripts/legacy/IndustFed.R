# Upload of required packages 

library(histtext)
library(lubridate)
library(ggplot2)
library(tidygraph)
library(igraph)
library(tidyverse)


# list all available corpora 
enpchina::list_corpora()

# save objects in .RData file
save.image('indTerm.RData')
# export file

# Re-upload saved RData file
load(file = "indTerm.RData")


# Search the terms in the corpus, using the function search_documents() : 
Ind_Fed <- search_documents_ex('"中華工業協會"', corpus="shunpao-revised", search_fields = "text", dates=c("[1872 TO 1920]"))
Ind_Fed_Conc <- search_concordance_ex('"中國工業"', corpus="shunpao-revised", search_fields = "text", context_size = 120, dates=c("[1872 TO 1920]"))

                               