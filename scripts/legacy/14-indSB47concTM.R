# Load packages
library(histtext)
library(lubridate)
library(tidygraph)
library(tidyverse)
library(tidytext)
library(stm)
library(stminsights)


# save objects in .RData file
save.image('indSB47concTM.RData')
# export file

# Re-upload saved RData file
load(file = "indSB47concTM.RData")


# This is a script to process the Ind47sb_conc500 file (concordance with 500 characters)
Ind47sb_conc500 <- Ind47sb_conc500 %>% select(-X)

# Concatenate columns
Ind47sb_conc500 <- Ind47sb_conc500 %>% mutate(Text = paste(Before, Matched, After))
# Remove columns
Ind47sb_500 <- Ind47sb_conc500 %>% select(-Before, -Matched, -After, -Source)
# Create file for TM
Ind47sb_500TM <- Ind47sb_500 %>% select(DocId, Text, Date)
Ind47sb_500TM <- unique(Ind47sb_500TM)

write_csv(Ind47sb_500TM, "Ind47sb_500TM.csv")

# The file stil contains duplicate text chunks 
# I edited the file manually to eliminate duplicates and rows with fund raising
# Count the number of same text_clean
Ind47sb_500TMa <- Ind47sb_500TMed%>% select(DocId, Date, text_clean)

write_csv(Ind47sb_500TMa, "Ind47sb_500TMa.csv")


# Tokenize the texts for the shortened texts (concordance)


# next tokenize : 
Ind47sb500tok <- cws_on_df(Ind47sb_500TMa, 
                      text_column = "text_clean",
                      id_column = "DocId",
                      model = "trftc_shunpao:zh:cws",
                      detailed_output = FALSE,
                      token_separator = " ",
                      verbose = TRUE
)

# remove noisy outputs 
Ind47sb500tok <- Ind47sb500tok %>% filter(stringr::str_detect(zwh_tok2$Text, "[\\p{Han}]"))


# Remove blank spaces that remain
zwh_tok$Text <- str_squish(zwh_tok$Text) 

# Save file
write_csv(Ind47sb500tok, "Ind47sb500tok.csv")


# preprocess (all tokenized files)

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

Ind47sb500tok <- Ind47sb500tok %>% 
  mutate(year = "1947") 


meta <- Ind47sb500tok %>% transmute(DocId, Date, year)

corpus <- stm::textProcessor(Ind47sb500tok$Tokens,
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

# Removing 116586 of 144493 terms (133203 of 554138 tokens) due to frequency 
# Your corpus now has 1283 documents, 27907 terms and 420935 tokens.

# inspect words and docs removed
wordsremoved <- as_tibble(out$words.removed) 
docremoved <- as_tibble(out$docs.removed) 

library(stm)

set.seed(1111)
K<-seq(5,15, by=5) 
Ksearch <- stm::searchK(out$documents, out$vocab, K,  data=out$meta, verbose=FALSE)

# I had an error message
# Erreur dans plot.new() : figure margins too large


plot(Ksearch)



# 10-topic model
mod.10 <- stm::stm(out$documents, 
                   out$vocab, K=10, 
                   data=out$meta,
                   verbose = FALSE)


## estimate time effect (year) [NOT RELEVANT FOR THIS DATASET]
year10 <- stm::estimateEffect(1:10 ~ year, mod.10, meta=out$meta)

## End of estimate time effect

# save models 
save.image('indSB47tm.RData')


# explore topics 

# use stm insights 

library(stminsights)
run_stminsights()

# use stm 

# extract topic proportions 
topicprop5<-make.dt(mod.5, meta)
topicprop10<-make.dt(mod.10, meta)
topicprop15<-make.dt(mod.15, meta)

# Save  topic proportions
write_csv(topicprop10, "topicprop10.csv")

# From topicprop10 it can be seen that there is a high correlation between length and Fund raising, Fund raising and Announcements
# Probably possible to remove all the articles from these categories with a proportion above 50% and above a threshold of length
# And redo the TM based on the leaned file

# plot topic proportions per document

plot.STM(mod.5, "hist")
plot.STM(mod.10, "hist")
plot.STM(mod.15, "hist")

# Word per topic (summary)

plot.STM(mod.5,"summary", n=5)
plot.STM(mod.10,"summary", n=5)
plot.STM(mod.15,"summary", n=5)

# We could remove "will" and "said"

# label topics (word frequencies for each topic)

labelTopics(mod.5, n=10)
labelTopics(mod.10, n=10)
labelTopics(mod.15, n=10)

# word clouds

cloud(mod.10, topic = 7, scale = c(2, 0.1))
cloud(mod.10, topic = 1, scale = c(1, 0.1))
cloud(mod.10, topic = 4, scale = c(2, 0.1))
cloud(mod.10, topic = 3, scale = c(2, 0.1))
cloud(mod.10, topic = 8, scale = c(1, 0.3))
cloud(mod.10, topic = 5, scale = c(2, 0.3))
cloud(mod.10, topic = 2, scale = c(2, 0.3))
cloud(mod.10, topic = 6, scale = c(3, 0.3))
cloud(mod.10, topic = 10, scale = c(2, 0.4))
cloud(mod.10, topic = 9, scale = c(1, 0.4))

# quotations

T10_thoughts4 <- findThoughts(mod.10,texts=Ind47sbtok$TextNew, topics=4, n=5)$docs[[1]]
T10_thoughts8 <- findThoughts(mod.10,texts=Ind47sbtok$TextNew, topics=8, n=5)$docs[[1]]
T10_thoughts9 <- findThoughts(mod.10,texts=Ind47sbtok$TextNew, topics=9, n=5)$docs[[1]]
T10_thoughts7 <- findThoughts(mod.10,texts=Ind47sbtok$TextNew, topics=7, n=5)$docs[[1]]
T10_thoughts5 <- findThoughts(mod.10,texts=Ind47sbtok$TextNew, topics=5, n=5)$docs[[1]]
T10_thoughts1 <- findThoughts(mod.10,texts=Ind47sbtok$TextNew, topics=1, n=5)$docs[[1]]
T10_thoughts2 <- findThoughts(mod.10,texts=Ind47sbtok$TextNew, topics=2, n=5)$docs[[1]]
T10_thoughts6 <- findThoughts(mod.10,texts=Ind47sbtok$TextNew, topics=6, n=5)$docs[[1]]
T10_thoughts3 <- findThoughts(mod.10,texts=zInd47sbtok$TextNew, topics=3, n=5)$docs[[1]]
T10_thoughts10 <- findThoughts(mod.10,texts=Ind47sbtok$TextNew, topics=10, n=5)$docs[[1]]

par(mfrow=c(1,3), mar=c(1,1,2,2))
plotQuote(T10_thoughts4, width=50, maxwidth=400, text.cex=0.8, main="Topic 4")
plotQuote(T10_thoughts8, width=50, maxwidth=400, text.cex=0.8, main="Topic 5")
plotQuote(T10_thoughts9, width=50, maxwidth=400, text.cex=0.8, main="Topic 9")

# interactive visualization (LDA Viz)

set.seed(1111)
stm::toLDAvis(mod.5, doc=out$documents)
stm::toLDAvis(mod.10, doc=out$documents)
stm::toLDAvis(mod.20, doc=out$documents)

### TOPIC PROPORTIONS OVER TIME 

# select topic proportions
topic5prop <- topicprop5 %>% select(c(2:6))
topic10prop <- topicprop10 %>% select(c(2:11))
topic15prop <- topicprop15 %>% select(c(2:16))

# Compute topic proportions per year

topic_proportion_per_year5 <- aggregate(topic5prop, by = list(Year = meta$year), mean)
topic_proportion_per_year10 <- aggregate(topic10prop, by = list(Year = meta$year), mean)
topic_proportion_per_year15 <- aggregate(topic15prop, by = list(Year = meta$year), mean)

# Reshape data frame

library(reshape)
vizDataFrame5y <- melt(topic_proportion_per_year5, id.vars = "Year")
vizDataFrame10y <- melt(topic_proportion_per_year10, id.vars = "Year")
vizDataFrame15y <- melt(topic_proportion_per_year15, id.vars = "Year")

# Plot topic proportions per year as bar plots:

library(pals)
# 5-topic model: 
ggplot(vizDataFrame5y, aes(x=Year, y=value, fill=variable)) + 
  geom_bar(stat = "identity") + ylab("proportion") + 
  scale_fill_manual(values = paste0(alphabet(20), "FF"), name = "Topic") + 
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(title="The NRC in the Shenbao", 
       subtitle = "Topic proportion over time (5-topic model)")

# 10-topic model:
ggplot(vizDataFrame10y, aes(x=Year, y=value, fill=variable)) + 
  geom_bar(stat = "identity") + ylab("proportion") + 
  scale_fill_manual(values = paste0(alphabet(20), "FF"), name = "Topic") + 
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(title="Industrialists in the Shenbao", 
       subtitle = "Topic proportion over time (10-topic model)")

# 15-topic model:
ggplot(vizDataFrame15y, aes(x=Year, y=value, fill=variable)) + 
  geom_bar(stat = "identity") + ylab("proportion") + 
  scale_fill_manual(values = paste0(alphabet(20), "FF"), name = "Topic") + 
  theme(axis.text.x = element_text(angle = 90, hjust = 1))+
  labs(title="The NRC in the Shenbao", 
       subtitle = "Topic proportion over time (15-topic)")

# save objects in .RData file
save.image('indSB47tm.RData')
