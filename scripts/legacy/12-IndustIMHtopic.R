library(histtext)
library(dplyr)
library(lubridate)
library(ggplot2)
library(tidyverse)
library(tidytext)

# save objects in .RData file
save.image('indIMHtm.RData')
# export file

# Re-upload saved RData file
load(file = "indIMHtm.RData")

# TM applied to biographies classify them

# Tokenize the texts

# first remove non sinograms (punctuation, symbols)

imhnew_TM <- imhnew_full_text %>% mutate(text_clean = str_replace_all(Text, "[^[\\p{Han}]]", " "))

# Remove blank spaces that remain
imhnew_TM$text_clean <- str_squish(imhnew_TM$text_clean) 

# next tokenize : 

imhnew_tok <- cws_on_df(imhnew_TM, 
                        text_column = "text_clean",
                        id_column = "DocId",
                        model = "trftc_shunpao:zh:cws",
                        detailed_output = FALSE,
                        token_separator = " ",
                        verbose = TRUE
)

write_csv(imhnew_tok, "imhnew_tok.csv")

# remove noisy outputs 
imhnew_filtered <- imhnew_tok %>% filter(stringr::str_detect(imhnew_tok$Text, "[\\p{Han}]"))

# Calculate number of characters per biography
imhnew_filtered <- imhnew_filtered %>% mutate(Length = nchar(Text))
# The file contains 11,555 rows

# The length of the Text column varies greatly from 2 to 1,773
# Remove all rows with Text < 7
# Text < 7 usually includes just name of individual and a location or name duplicate
imhnew_filt2 <- imhnew_filtered %>% filter(Length>7)
# Rename Text as Tokens
imhnew_filt2 <- imhnew_filt2 %>% rename(Tokens = Text)


# The imhnew_filt2 no longer has the names of the individuals
# I add the names through a join by DocId with imhnew_full_text_corr
imhnew_filt2 <- inner_join(imhnew_filt2, imhnew_full_text_corr, by = "DocId")
# Remove Text2 column and reorder columns
imhnew_filt2 <- imhnew_filt2 %>% select(-Text2)

# Save file
write_csv(imhnew_filt2, "imhnew_filt2.csv")

# For model building, I remove the Text column
# The other columns will serve as metadata
imhnew_TM2 <- imhnew_filt2 %>% select(-Text)

# The tokenized file need to be cleaned further to remove stopwords
imhnew_TM2 <- imhnew_TM2 %>% mutate(Tokens = str_remove_all(Tokens, "先生|電話|現任|曾任|歷任|中華民國|一覽|十二|姓名"))


# Save file
write_csv(imhnew_TM2, "imhnew_TM2.csv")


# The imhnew_TM2 file contains individuals that most likely appear only once
# I need to trim the invididuals so as to retain those with at least two links with the industrialists
# I build a network in Cytoscape with Node47all and Edge47all
# I filter out the unique connections and export the trimmed node list for individuals
# I join the trimmed node list with Industrialists_384 to remove the Induistrialists (antijoin)
# I join the new trimmed list and imhnew_TM2 to retain only the biographies of the trimmed list
# I re-run the TM script

# Upload trimmed file (Edge46Filt_Names)
Edge47Filt_Names <- read_csv("Edge47Filt_Names.csv")
# Antijoin with Industrialists_384
Edge47Filt_Names2 <- anti_join(Edge47Filt_Names, Industrialists_384, by = "Name_ZhT")
# Antijoin with imhnew_TM2
imhnew_TM2a <- anti_join(imhnew_TM2, Edge47Filt_Names2, by = "Name_ZhT")
# imhnew_TM2 lost more than 2,000 rows (9,195 rows)


library(tidyverse)
library(stm)
library(stminsights)

# Pre-processing 

meta <- imhnew_TM2a %>% transmute(DocId, Date, Length, Source, Name_ZhT)

corpus <- stm::textProcessor(imhnew_TM2a$Tokens,
                             metadata = meta, 
                             stem = FALSE, 
                             wordLengths = c(2, Inf), 
                             verbose = FALSE)


stm::plotRemoved(corpus$documents, lower.thresh = c(0,10, by=5))

out <- stm::prepDocuments(corpus$documents, 
                          corpus$vocab, 
                          corpus$meta, 
                          lower.thresh = 5) 
# Removing 49229 of 52949 terms (71625 of 166507 tokens) due to frequency 
# Removing 59 Documents with No Words 
# Your corpus now has 9136 documents, 3720 terms and 94882 tokens.

# Build the model 

# select model 

Ksearch1 <- stm::searchK(out$documents, out$vocab, c(5,10,15), cores = 1)
plot(Ksearch1)

# Build model (10 topics)
mod.10 <- stm::stm(out$documents, 
                   out$vocab, K=10, 
                   prevalence =~ Date, 
                   data=out$meta, verbose = FALSE)

# estimate time effect 
year10 <- stm::estimateEffect(1:10 ~ Date, mod.10, meta=out$meta)

# run stmsights and upload file
run_stminsights()

# extract topic proportions 
topicprop10<-make.dt(mod.10, meta)
# export topic proportions
write.csv(topicprop10, "topicprop10.csv")

# plot topic proportions over years
# load packages
library(reshape)
library(pals)

# select topic proportions  
topic10prop <- topicprop10 %>% select(c(2:11))
# Save
write.csv(topic10prop, "topic10prop.csv")

# topic proportion per year 
topic_proportion_per_year10 <- aggregate(topic10prop, by = list(Date = imhnew_TM2a$Date), mean)
# Save
write.csv(topic_proportion_per_year10, "topic_proportion_per_year10.csv")

# reshape data frame
vizDataFrame10y <- melt(topic_proportion_per_year10, id.vars = "Date")

# plot topic proportions per year as bar plot

require(pals)
ggplot(vizDataFrame10y, aes(x=Date, y=value, fill=variable)) + 
  geom_bar(stat = "identity") + ylab("proportion") + 
  scale_fill_manual(values = paste0(alphabet(20), "FF"), name = "Topic") + 
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(title="Eminent Chinese in the IMH", 
       subtitle = "Individuals connected to industrialists", 
       caption = "10-topic stm model")

# Use STM packages functions (not the Shiny App)
# This visualization is very useful for exploring the content of each topic
# in relation with their distance from each other

# Evaluate model/explore topic
plot.STM(mod.10, "hist")

# Interactive visualizations
stm::toLDAvis(mod.10, doc=out$documents)


library(tidytext)

# extract β proportions for the 10-topic model 
td_beta10 <- tidytext::tidy(mod.10) 

# plot the the distribution of words (10 first words) for each topic 
options(repr.plot.width=7, repr.plot.height=8, repr.plot.res=100) 

td_beta10 %>%
  group_by(topic) %>%
  top_n(10, beta) %>%
  ungroup() %>%
  mutate(topic = paste0("Topic ", topic),
         term = reorder_within(term, beta, topic)) %>%
  ggplot(aes(term, beta, fill = as.factor(topic))) +
  geom_col(alpha = 0.8, show.legend = FALSE) +
  facet_wrap(~ topic, scales = "free_y") +
  coord_flip() +
  scale_x_reordered() +
  labs(x = NULL, y = expression(beta),
       title = "Highest word probabilities by topic",
       subtitle = "List of the words associated with each topic",
       caption = "Based on IMH 1938-1949")

# general distribution of topics (which topics are overall more common in the corpus) 
# along with the most common words for each topic
plot.STM(mod.10,"summary", n=5)
plot.STM(mod.10,"summary", n=8)