# Initial file upload
library(readr)
Industrialists_1947_SB_CXY_20191121 <- read_csv("Industrialists_1947_SB_CXY_20191121.csv")
View(Industrialists_1947_SB_CXY_20191121)
library(readr)
indus47_Dates <- read_delim("indus47_Dates.csv",
";", escape_double = FALSE, trim_ws = TRUE)
View(indus47_Dates)

library(dplyr)
library(ggplot2)

# Rename Industrialists_1947_SB_CXY_20191121
Industrialists <- Industrialists_1947_SB_Wrk2_solo
## Objective: to merge original file from PM "Indus1947_Dates" and "Industrialists_1947_SB_CXY_20191121"
## Reason: to add "month" (original figures screwed up by Excel), Name for name_target, Sentence.
# Upload the two files
Test2 <- inner_join(Industrialists, indus47_Dates, by = "Title")

# I have a discrepancy. Full_join produces too many lines. Inner_join loases 1235 lines. I want to identify the missing lines
# I delete the extra columns in Test 3
Test4$Name <- NULL
Test4$Sentence <- NULL
Test4$Year <- NULL
Test4$Month <- NULL
Test4$Day <- NULL
Test4$Date <- NULL
setdiff(Test4, Test3) %>% View
# For the time being, I give up finding out how to add the missing lines (missin date data)

# I produced a group of files meant to allow several inner_joins to add columns to the Industrialists
# The objective is to add columns with either English or pinyin 
# This applies to: Actors, Event, EventPos, Org_Strd, Event_Strd
# I simplify the Actors file down to two columns: Actor & Name
Actors$chinese_surname <- NULL
Actors$ActorSpace  <- NULL
Actors$chinese_given_name  <- NULL
Actors$FullSimp  <- NULL

# Because I found inconsistencies I prepared a corrected Actors2 file with only two columns.
# I also corrected the Actors file (six duplicates removed)
TestActors <- inner_join(Industrialists, Actors2)
TestOrgStrd <- inner_join(TestActors, Org_Strd)
TestEventStrd <- inner_join(TestOrgStrd, Event_Strd)
TestEvent <- inner_join(TestEventStrd, Event)
TestEventPos <- inner_join(TestEvent, EventPos)
# I rename the final file as IndustAll
IndustAll <- TestEventPos

TestEventStrdTest <- TestEventStrd %>% select(-Event_Strd_Eng)
setdiff(TestOrgStrd, TestEventStrdTest) %>% View

#Re-ordering of the columns
IndustAll <-TestEventPos[,c(3,17,5:16,19,21:26,2,4,18,20)]

# I produce a lean version of IndustAll to be used for SNA.
# I keep only the relevant columns: Actor, OrgEvent, EventPos, Event, Event_Strd, Org_Strd
IndustAllSNA <- IndustAll %>% select(Actor, OrgEvent, EventPos, Event, Event_Strd, Org_Strd)
# I save as csv
write.csv(IndustAllSNA, "IndustAllSNA.csv")

# After processing the IndustAllSNA through Cytoscape, this unveiled various mistakes. I re-do the join with the  corrected file
TestActors <- full_join(Industrialists, Actor)
TestEventStrd <- full_join(TestActors, Event_Strd)
TestEvent <- full_join(TestEventStrd, Event)
TestEventPos <- inner_join(TestEvent, EventPos)
TestOrgStrd <- full_join(TestEventPos, Org_Strd)
# I rename the final file as IndustAll
IndustAllEng <- TestOrgStrd
# I remove extra empty rows
IndustAllEng <- IndustAllEng[-c(9559:9629),] 

write.csv(IndustAllEng, "IndustAllEng.csv")

# Initial plotting of events based on IndustAll
# I recrate the IndustAll file from IndustAllEng
IndustAll <- IndustAllEng %>% select(Actor, OrgEvent, EventPos, Event, Event_Strd, Org_Strd, Date)

# I count the number of mentions of events by type of organization
# It produces a total count, but it creates a bias since it does not take into account unique events
IndustAllOrgStrd <- IndustAll %>% select(Org_Strd, Actor) %>% group_by(Org_Strd) %>% count()
# I compute a table with the total number of events by type of organization
IndustAllOrgStrdU <- IndustAll %>% distinct(Event, Org_Strd) %>% group_by(Org_Strd) %>% count()
# I plot the results
ggplot(IndustAllOrgStrdU, aes(x = reorder(Org_Strd, n), y = n)) + geom_bar(stat = "identity")+ 
  coord_flip() +
  labs(title = "Number of events by type of organization", 
       caption = "based on data extracted from the Shenbao in 1947",
       x = "Organization",
       y = "Number of event")

# I compute a table with the total number of events by type of events
IndustAllEventU <- IndustAll %>% distinct(Event, Event_Strd) %>% group_by(Event_Strd) %>% count()
# I plot the results
ggplot(IndustAllEventU, aes(x = reorder(Event_Strd, n), y = n)) + geom_bar(stat = "identity")+ 
  coord_flip() +
  labs(title = "Number of events by type of events", 
       caption = "based on data extracted from the Shenbao in 1947",
       x = "Type of event",
       y = "Number of event")

library(tidyr)
library(stringr)
# Processing of data from 近代上海商业精英_Wrk
# Split up the "previous" positions into multiple bionode rows
OldPositions2 = separate_rows(OldPositions,曾任,sep = "，")
OldPositions3 = separate_rows(OldPositions2,曾任職位,sep = "，")
OldPositions4 = separate_rows(OldPositions,曾任職位,sep = "、")

write_csv(OldPositions2, "Oldpositions2.csv")
write_csv(OldPositions3, "Oldpositions3.csv")
write_csv(OldPositions4, "Oldpositions4.csv")

# Processing of data from 近代上海商业精英_Wrk [new crop]
# Split up the "previous" positions into multiple bionode rows
OldPos5 <- Industialists_20200419_Wrk_OldPos
OldPositions6 = separate_rows(OldPos5,曾任,sep = "，")
OldPositions7 = separate_rows(OldPositions6,曾任,sep = ";")
OldPositions8 = separate_rows(OldPositions7,曾任,sep = "、")
OldPositions9 = separate_rows(OldPositions8,曾任,sep = "、")
OldPositions10 = separate_rows(OldPositions9,曾任職位,sep = "、")
OldPositions11 = separate_rows(OldPositions10,曾任職位,sep = "，")

write_csv(OldPositions11, "Oldpositions11.csv")


# Same operation as above for the new entered data
# Split up the "previous" positions into multiple bionode rows
Addition <- Addition_3_5_short
Addition1 = separate_rows(Addition,曾任,sep = "，")
Addition2 = separate_rows(Addition1,曾任,sep = ";")
Addition3 = separate_rows(Addition2,曾任,sep = "、")
Addition4 = separate_rows(Addition3,曾任,sep = "、")
Addition5 = separate_rows(Addition4,曾任職位,sep = "、")
Addition6 = separate_rows(Addition5,曾任職位,sep = "，")
Addition7 = separate_rows(Addition1,曾任,sep = "，")

write_csv(Addition6, "Addition6.csv")



# Coming soon...
library(enpchina)

#Search of industrialists in IMH
郭樂 <- enpchina::search_enp_corpus("郭樂", corpus = "imh")

imh_get_entry(7)



## Transforming my bimodal network into a unimodal network
library(devtools)
devtools::install_github("mdlincoln/projectoR")
library(projectoR)

library(stringr)
bipartite_list <- (Indust_Edge22_bi)

onemodeOrg <- project_table(bipartite_list, joining_col = "Actor") #It works but it is not what I want
onemodeAct <- project_table(bipartite_list, joining_col = "OrgEvent") #It does not work due to similar names + NA in bipartite_list

# Script line to verify where values are duplicated (intersect) in the selected columns of DF
dplyr::intersect(bipartite_list22$Actor, bipartite_list22$OrgEvent)

# Verify if there is a tie between two nodes of the same affiliation : does not seem to be the case, but it did not detect the duplicated values
bipartite_list22[which(bipartite_list22[,1] %in% bipartite_list22[,2]),1]

bisimple <- bipartite_list %>% select(Actor, OrgEvent)
bisimple <- bisimple %>% mutate(Actor=stringr::str_c("A-",Actor), OrgEvent=stringr::str_c("O-",OrgEvent))
onemodeAct <- project_table(bisimple, joining_col = "OrgEvent")

write.csv(onemodeAct, "onemodeAct.csv")




## Work on Positions and Events
# The variety of raw position labels is too large --> join to homogenize position labels

Indust_Edge222 <-inner_join(Indust_Edge22, PosJoin)
IndEdgePos <- Indust_Edge222  %>% select(Event, EventPos2)
write.csv(IndEdgePos, "IndEdgePos.csv")


# Reassembling the various files from which I worked
# First reassemble the original file data (Indust_1947_Paper.csv) and the same sample (Sample_Links) to add and reconstitute the original sample the web links
# Rename file
IndustPaper <- Manufacturing_1947_Paper
IndustPaper$X1 <- NULL
SampleMix <- inner_join(IndustPaper, Sample_Links, by="Name_ZhT") #Match for 487 rows, including repeated names
write.csv(SampleMix, "Indust_FullSample.csv")

# I want to add the data from Indust_FullSample to 近代上海商业精英_Wrk7
# I rename 近代上海商业精英_Wrk7
Wrk7 <- 近代上海商业精英_Wrk7
Wrk7Full <- inner_join(Wrk7, Sample_Links, by="Name_ZhT")

# I want to create a file with the top mentioned institutions and their corresponding industrialists
InstituTop <- inner_join(Wrk7, InstitWhoTop, by="現任_Strd")
write.csv(InstituTop, "InstituTop.csv")

#I join the bionode list for industrialists and the positions in the AllActors file
SBIndPos <- inner_join(ActorAllPos, Actor_NodeList, by="Actor")
write.csv(SBIndPos, "SBIndPos.csv")

## Preparation of file for MCBD
# I want to join two files to add the "Sentence" (-> Observation) variable based on the "Title variable"
# Upload files: Inust47_Sent (source file) and Industrialists_1947_MCBD (target file)
library(readr)
Indust47_Sent <- read_delim("Indust47_Sent.csv",
";", escape_double = FALSE, trim_ws = TRUE)
View(Indust47_Sent)
library(readr)
Industrialists_1947_MCBD <- read_delim("Industrialists_1947_MCBD.csv",
";", escape_double = FALSE, trim_ws = TRUE)
View(Industrialists_1947_MCBD)
# Indust47_Sent has extra empty columns: selection of the relevant columns
Indust47_Sent <- Indust47_Sent %>% select(Name, Month, Title, Sentence)
# Rename "Event_Month to "Month"
Industrialists_1947_MCBD <- Industrialists_1947_MCBD %>% rename(
  Month = Event_Month)
# I join the two files by the "Title" variable
Ind47_join <- inner_join(Indust47_Sent, Industrialists_1947_MCBD, by = "Title", "Month") # matches only when there is content in "Title"
Ind47_joinF <- full_join(Indust47_Sent, Industrialists_1947_MCBD, by = "Title", "Month") # matches all
# I want to eliminate the duplicated rows (if any) by selecting the distinct rows
Ind47_joinFU <- dplyr::distinct(Ind47_joinF)
# Save results file
write_csv(Ind47_joinFU, "Ind47_joinFU.csv")

# I want to take another run at the Industrialists data that we processed by hand initially
# First I want to join the two original files, with and without date
# Upload files
indus47_Dates <- read_delim("indus47_Dates.csv",
";", escape_double = FALSE, trim_ws = TRUE)
View(indus47_Dates)
library(readr)
Ind47Org <- read_csv("Ind47Org.csv", col_types = cols(Comment = col_skip()))
View(Ind47Org)


# Join files
Indust47JF <- full_join(Ind47Org, indus47_Dates, by = c("Name", "Sentence"))
Indust47JR <- right_join(Ind47Org, indus47_Dates, by = c("Name", "Sentence"))
Indust47JL2 <- left_join(indus47_Dates, Ind47Org, by = c("Name", "Sentence"))

# Save results files
write_csv(Indust47JF, "Indust47JF.csv")
write_csv(Indust47JL2, "Indust47JL2.csv")

# I upload the manually trimmed file
Indust47JF2 <- read_csv("Indust47JF2.csv")
View(Indust47JF2)


# Second I want to split the information in Sentence to extract all the persons
Indust47JF3 <- separate_rows(Indust47JF2, Sentence, sep = "，")
Indust47JF4 <- separate_rows(Indust47JF3, Sentence, sep = "；")
Indust47JF3 <- separate_rows(Indust47JF2, Sentence, sep = "，")
Indust47JF5 <- separate_rows(Indust47JF4, Sentence, sep = "等")
Indust47JF6 <- separate_rows(Indust47JF5, Sentence, sep = "）")
Indust47JF7 <- separate_rows(Indust47JF6, Sentence, sep = "及")
Indust47JF8 <- separate_rows(Indust47JF7, Sentence, sep = "·")

# After 8 rounds of splitting rows, I have reached a point where nothing more can be gained
# I want to apply an extraction of names based on the name list I can produce from the current file
# I want to extract all the positions based on the list of terms we already have
# I download the file to do manual cleaning: deleting all that is not a person name in Sentence

# Save results file
write_csv(Indust47JF8, "IIndust47JF8.csv")

# I upload the trimmed version of Indust47JF8 = Indust47JF8T
IIndust47JF8T <- read_delim("IIndust47JF8T.csv",
";", escape_double = FALSE, trim_ws = TRUE)
View(IIndust47JF8T)

library(dplyr)
library(stringr)
library(tidyr)
# I extract all the persons names from Sentence_Org based on a list of names
IIndust47JF8T1 <- IIndust47JF8T %>% mutate(Actors2 = str_remove_all(Sentence_org, IndActors))


## I extract all the persons names from Sentence_Org based on a list of positions
positions_reference <- unlist(PosList)
positions_reference_vec <- paste0("(", paste(positions_reference, sep = "", collapse = "|"), ")$")
#Extract positions
IIndust47JF8T1 <- IIndust47JF8T %>% mutate(Position = str_extract(Sentence_org, positions_reference_vec))

# I extract all the persons names from Sentence_Org based on a list of names

#Extract positions based on list of positions
positions_reference2 <- unlist(IndActors)
positions_reference_vec2 <- paste0("(", paste(positions_reference2, sep = "", collapse = "|"), ")$")
#Extract positions
IIndust47JF8T2 <- IIndust47JF8T1 %>% mutate(Actors2 = str_extract(Sentence_org, positions_reference_vec2))

# Save results file
write_csv(IIndust47JF8T2, "IIndust47JF8T2.csv")
# Problem: it only catches one name per sentence

# I apply the same method to the untrimmed split-up file
IIndust47JF8T3 <- Indust47JF8 %>% mutate(Actors2 = str_extract(Sentence, positions_reference_vec2))
# The result seems better: it caught 8,658 names (but I get 9,553 names in my hand-processed file)
write_csv(IIndust47JF8T3, "IIndust47JF8T3.csv")


# Addendum to SB using the verified edge list and original Industrialists_1947_SB_Wrk2-1 data
# I simplified Industrialists_1947_SB_Wrk2-1 to SB_Wrk2-1J
# I join IndustSB_Edge and SB_Wrk2-1J
IndustSB_Edge <- IndustSB_Edge %>% rename(Name_ZhT = Name_Zh)
SB47Edge_All <- left_join(IndustSB_Edge, SB_Wrk2_1J)
write_csv(SB47Edge_All, "SB47Edge_All.csv")

# I want to merge the data on positions from the SB to the data in IMH
# I use IMH_Per_CodOrg3 as my basis
# I join with SB_Wrk2-Positions
IMH_Per_CodOrg3 <- IMH_Per_CodOrg3 %>% rename(Name_ZhT = ID)
SB_Wrk2Positions <- SB_Wrk2Positions %>% filter(!is.na(EventPos))
IMHSBfactPos <- left_join(IMH_Per_CodOrg3, SB_Wrk2Positions)
IMHSBfactPos2 <- IMHSBfactPos %>% filter(!is.na(EventPos))
write_csv(IMHSBfactPos2, "IMHSBfactPos2.csv")
# IMHSBfactPos2 is the list of industrialists from IMH matched to the positions they held in SB 1947


