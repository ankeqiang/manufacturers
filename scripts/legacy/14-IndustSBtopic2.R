# Load packages
library(histtext)
library(lubridate)
library(tidygraph)
library(tidyverse)
library(tidytext)
library(stm)
library(stminsights)

# This script uses the same data as IndustSBtopic, but I want to experiment with something
# I want to use the randomly split up Ind47sb_tok_filt (4,304) file to match with names of industrialists
# Look the presence of the names in the tokens (FALSE/TRUE)
# Remove the chunks that contain no name
# Since splitting was done randomly, it may affect the resulst as a genuine article may split up in the middle
# Yet it will target the major chunks that can be removed with little damage
# In any case, it is obvious that the issue lies with the extra long articles


# save objects in .RData file
save.image('indSB47tm2.RData')
# export file

# Re-upload saved RData file
load(file = "indSB47tm2.RData")

# Preparing file for TM in SB47
# Upload Concordance file to retrieve the target names
library(readr)
ListConc47 <- read_csv("Data/Concordance/ListConc47.csv")
# Select relevant columns
ListNames47 <- ListConc47 %>% select(Id, Matched)

# Rename columln in ListIndust47_ft
ListNames47 <- ListNames47 %>% rename(Name_ZhT = Matched)
ListNames47 <- ListNames47 %>% rename(DocId = Id)
# Left join to add names
Ind47sb_tok2 <- left_join(Ind47sb_tok_filt, ListNames47, by = "DocId")
Ind47sb_tok2 <- unique(Ind47sb_tok2)

Ind47sb_tok2 <- Ind47sb_tok2 %>% select(-Name_ZhT.y)
Ind47sb_tok2 <- Ind47sb_tok2 %>% rename(Name_ZhT = Name_ZhT.x)

write_csv(Ind47sb_tok2, "Ind47sb_tok2.csv")



# join tokenized text with metatada 
Ind47sb_ft_meta <- Ind47sb_ft %>% select(DocId, Date, Count)
Ind47sb_tok_filt <- left_join(Ind47sb_tok_filt, Ind47sb_ft_meta)
#Save file
write_csv(Ind47sb_tok_filt, "Ind47sb_tok_filt.csv")

###Section not used here
Ind47sb_year <- Ind47sb_tok_filt %>% select(DocId, Date, Count) %>% 
  mutate(year = stringr::str_sub(Date,0,4)) 
Ind47sb_year <- Ind47sb_year %>% select(DocId, year)
###End of section not used

# Add year column with fixed value
Ind47sb_tok_filt <- Ind47sb_tok_filt %>% mutate(year = "1947")

meta <- Ind47sb_tok_filt %>% transmute(DocId, Date, year, Count)

corpus <- stm::textProcessor(Ind47sb_tok_filt$Text,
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


#Removing 115651 of 144493 terms (132824 of 631621 tokens) due to frequency 
#Removing 2 Documents with No Words 
#Your corpus now has 4301 documents, 28842 terms and 498797 tokens.

# inspect words and docs removed
wordsremoved <- as_tibble(out$words.removed) 
docremoved <- as_tibble(out$docs.removed) 

library(stm)

set.seed(1111)
K<-seq(5,15, by=5) 
Ksearch <- stm::searchK(out$documents, out$vocab, K,  data=out$meta, verbose=FALSE)

plot(Ksearch)
# I had an error message
# Erreur dans plot.new() : figure margins too large

# 10-topic model
mod.10 <- stm::stm(out$documents, 
                   out$vocab, K=10, 
                   data=out$meta,
                   verbose = FALSE)


## estimate time effect (year) [NOT RELEVANT FOR THIS DATASET]
year10 <- stm::estimateEffect(1:10 ~ year, mod.10, meta=out$meta)

## End of estimate time effect

# save models 
save.image('indSB47tm2.RData')


# explore topics 

# use stm insights 

library(stminsights)
run_stminsights()

# use stm 

# extract topic proportions 
topicprop10<-make.dt(mod.10, meta)


# Save  topic proportions
write_csv(topicprop10, "topicprop10.csv")

# From topicprop10 it can be seen that there is a high correlation between length and Fund raising, Fund raising and Announcements
# Probably possible to remove all the articles from these categories with a proportion above 50% and above a threshold of length
# And redo the TM based on the leaned file

# plot topic proportions per document
plot.STM(mod.10, "hist")


# Word per topic (summary)
plot.STM(mod.10,"summary", n=5)


# label topics (word frequencies for each topic)

labelTopics(mod.10, n=10)


# word clouds

cloud(mod.10, topic = 7, scale = c(5, 0.5))
cloud(mod.10, topic = 1, scale = c(3, 0.2))
cloud(mod.10, topic = 4, scale = c(4, 0.4))
cloud(mod.10, topic = 3, scale = c(4, 0.4))
cloud(mod.10, topic = 8, scale = c(4, 0.4))
cloud(mod.10, topic = 5, scale = c(4, 0.4))
cloud(mod.10, topic = 2, scale = c(4, 0.4))
cloud(mod.10, topic = 6, scale = c(4, 0.4))
cloud(mod.10, topic = 10, scale = c(4, 0.4))
cloud(mod.10, topic = 9, scale = c(4, 0.4))

# quotations

T10_thoughts4 <- findThoughts(mod.10,texts=Ind47sb_tok_filt$Text, topics=4, n=5)$docs[[1]]
T10_thoughts8 <- findThoughts(mod.10,texts=Ind47sb_tok_filt$Text, topics=8, n=5)$docs[[1]]
T10_thoughts9 <- findThoughts(mod.10,texts=Ind47sb_tok_filt$Text, topics=9, n=5)$docs[[1]]
T10_thoughts7 <- findThoughts(mod.10,texts=Ind47sb_tok_filt$Text, topics=7, n=5)$docs[[1]]
T10_thoughts5 <- findThoughts(mod.10,texts=Ind47sb_tok_filt$Text, topics=5, n=5)$docs[[1]]
T10_thoughts1 <- findThoughts(mod.10,texts=Ind47sb_tok_filt$Text, topics=1, n=5)$docs[[1]]
T10_thoughts2 <- findThoughts(mod.10,texts=Ind47sb_tok_filt$Text, topics=2, n=5)$docs[[1]]
T10_thoughts6 <- findThoughts(mod.10,texts=Ind47sb_tok_filt$Text, topics=6, n=5)$docs[[1]]
T10_thoughts3 <- findThoughts(mod.10,texts=zInd47sb_tok_filt$Text, topics=3, n=5)$docs[[1]]
T10_thoughts10 <- findThoughts(mod.10,texts=Ind47sb_tok_filt$Text, topics=10, n=5)$docs[[1]]

par(mfrow=c(1,3), mar=c(1,1,2,2))
plotQuote(T10_thoughts4, width=50, maxwidth=400, text.cex=0.8, main="Topic 4")
plotQuote(T10_thoughts8, width=50, maxwidth=400, text.cex=0.8, main="Topic 5")
plotQuote(T10_thoughts9, width=50, maxwidth=400, text.cex=0.8, main="Topic 9")

# interactive visualization (LDA Viz)

set.seed(1111)

stm::toLDAvis(mod.10, doc=out$documents)


### TOPIC PROPORTIONS OVER TIME 

# select topic proportions

topic10prop <- topicprop10 %>% select(c(2:11))


# Compute topic proportions per year


topic_proportion_per_year10 <- aggregate(topic10prop, by = list(Year = meta$year), mean)


# Reshape data frame

library(reshape)

vizDataFrame10y <- melt(topic_proportion_per_year10, id.vars = "Year")


# Plot topic proportions per year as bar plots:

library(pals)

# 10-topic model:
ggplot(vizDataFrame10y, aes(x=Year, y=value, fill=variable)) + 
  geom_bar(stat = "identity") + ylab("proportion") + 
  scale_fill_manual(values = paste0(alphabet(20), "FF"), name = "Topic") + 
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(title="Industrialists in the Shenbao", 
       subtitle = "Topic proportion over time (10-topic model)")



