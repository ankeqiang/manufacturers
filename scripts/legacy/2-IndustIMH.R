library(histtext)
library(dplyr)
library(lubridate)
library(ggplot2)
library(tidygraph)
library(stringr)
library(tidyr)
library(tidyverse)
library(tidytext)


# save objects in .RData file
save.image('industIMH.RData')
# export file

# Re-upload saved RData file
load(file = "industIMH.RData")

# New search on the same basis in the IMH collection

# Test search of individual terms
Test_search <- histtext::search_documents('"Yannoulatos"', "proquest")
Test_search_text <- histtext::get_documents(Test_search, "proquest")
Test_sbsearch <- histtext::search_documents('"楊勞拉托斯"', "shunpao")
Test_sbsearch_text <- histtext::get_documents(Test_sbsearch, "shunpao")

#list all available corpora 
histtext::list_corpora()
histtext::list_search_fields("imh-zh")

### Test for a search based on the list of 384 Industrialists
## My initial search was done manually on the IMH site
## It was curated by SK


#### Search for INDUSTRIALISTS
# Upload the list of 384 industrialists 
library(readr)
Industrialists_384 <- read_delim("Industrialists_384.csv", 
                                 ";", escape_double = FALSE, col_types = cols(Name_ZhS = col_skip()), 
                                 trim_ws = TRUE)
View(Industrialists_384)

## Search in the Chinese language works
# First I turn my list of names into a vector
# Create vector
ListIndust <- unlist(Industrialists_384)
ListIndust_vec <- paste0("(", paste(ListIndust, sep = "", collapse = "|"), ")$")

# Search the terms in IMH-zh, using the function search_documents() : 

# 1 - Create empty dataframe as a container for the DFs that each individual search will create
indimh_df <- data.frame()

# 2 - Launch search
for (name in ListIndust) {
  print(name)
  term <-paste0('"', name, '"') 
  
  
  # 3 - Save all results to individual data frames for each name
  df <- histtext::search_documents(term, "imh-zh")
  df <- df %>% mutate(name = term) # add term to keep track
  
  # 4 - collect each individual dataframe in one giant dataframe
  indimh_df <- rbind(indimh_df, df)
  # I obtain a file with 820 rows
  
}

# I remove all the quotations marks from the dataset
indimh_df <- indimh_df %>% mutate(name = str_remove_all(name, "\""))
indimh_df <- indimh_df %>% rename(Name_ZhT = name)

# Save results file
write_csv(indimh_df, "indimhzh.csv")

indimhzU <- indimh_df %>% group_by(Name_ZhT) %>% count()
indimhzUcode <- left_join(indimhzU, Industrialists_384_code)
write_csv(indimhzUcode, "indimhzUcode.csv")
# For an unknown reason, the "unique" function does not detect the presence of two instances of 郝銘三
# I still have 271 unique individuals that all match with the original 384 name list for coding

## Search in the English language works
# First I turn my list of names into a vector
# Create vector
ListIndust <- unlist(Industrialists_384)
ListIndust_vec <- paste0("(", paste(ListIndust, sep = "", collapse = "|"), ")$")


# 1 - Create empty dataframe as a container for the DFs that each individual search will create
indimhe_df <- data.frame()

# 2 - Launch search
for (name in ListIndust) {
  print(name)
  term <-paste0('"', name, '"') 
  
  # 3 - Save all results to individual data frames for each name
  df <- histtext::search_documents(term, "imh-en")
  df <- df %>% mutate(name = term) # add term to keep track
  
  # 4 - collect each individual dataframe in one giant dataframe
  indimhe_df <- rbind(indimhe_df, df)
  
}


# I remove all the quotations marks from the dataset
indimhe_df <- indimhe_df %>% mutate(name = str_remove_all(name, "\""))



## OLd Script
imhnew_full_text <- imhnew_full_text %>% mutate(Person = str_remove_all(Title, "\""))
# Further cleaning of the Title column
imhnew_full_text <- imhnew_full_text %>% mutate(Title = str_remove_all(Title, "【|】|<img>|先生</|</im|</im|</|</im|, <f>|, <|先生小傳|先生，|Dr."))
# Put all Western names in title format
imhnew_full_text <- imhnew_full_text %>% mutate(Title = str_to_title(Title))
indimhe_df <- indimhe_df %>% rename(Name_ZhT = name)
## End OLd Script



# Save results file
write_csv(indimhe_df, "indimhe_df.csv")
# I obtain results in 29 different sources

# This represents data on 16 individuals
#俞佐廷, 吳蘊初, 呂岳泉, 周詒春, 夏鵬, 崔唯吾, 左舜生, 張靜江, 李道南, 王爾藩, 許曉初, 邵洵美, 郭樂, 顏惠慶, 鮑國昌, 黃首民

# I merge the two files
indimhall <- bind_rows(indimh_df, indimhe_df)
# I obtain 849 entries from the original 384 names

indimhU <- indimhall %>% group_by(Name_ZhT) %>% count()
# It represents 271 unique names
# The data extracted from sources in English did not reveal any new individual


write_csv(indimhall, "indimhall.csv")
write_csv(indimhU, "indimhU.csv")

# This does not add much to the initial manual extraction
# It produced new findings, only 13 of which were accurate (the other were false positives)
# See section further below for the processing of these 13 individuals
# This provides only the list of all individuals present in the IMH collection
# It does not provide the data on institutions that only NER would produce
# There is no pot in doing this since I already have the data in Industrialists_Sk7_Data
# I extracted manually the data only on the extra 13 individuals
# The initial node list for IMH is based on Industrialists_Sk7_Data
# In the next step, I will merge the node list from Industrialists_Sk7_Data and the data extracted below through institutions


#### Search through INSTITUTIONS
### Search based on the list of institutions extracted from the 1947 list of industrialists 
### The idea is to find the persons connected to these institutions and then to connect them to the 1947 industrialists
### This is mostly for companies rather than any institution (e.g. Guomindang, Shanghai Chamber of Commerce)
### The initial search used the list of institutions extracted from the SB
### The second round of search uses the combined list of SB institutions and SK-IMH institutions

# Upload the list of institutions
InstitSBSK1947 <- read_delim("InstitSBSK1947.csv",
delim = ";", escape_double = FALSE, col_types = cols(len = col_skip()),
trim_ws = TRUE)

# Rename file
Instit1947 <- InstitSBSK1947
# Instit1947 contains the name of 2,147 institutions from the 1947 SB and the  IMH search (Individuals)

# First I turn my list of names into a vector
# Create vector
ListInstit <- unlist(Instit1947)
ListInstit_vec <- paste0("(", paste(ListInstit, sep = "", collapse = "|"), ")$")


# 1 - Create empty dataframe as a container for the DFs that each individual search will create
instit_df <- data.frame()

# 2 - Launch search
for (name in ListInstit) {
  print(name)
  term <-paste0('"', name, '"') 
  
  # 3 - Save all results to individual data frames for each name
  df3 <- histtext::search_documents(term, "imh-zh")
  df3 <- df3 %>% mutate(name = term) # add term to keep track
  
  # 4 - collect each individual dataframe in one giant dataframe
  instit_df <- rbind(instit_df, df3)
  
}


# My results instit_df file contain 36,976 entries, which include any person named in relation to any institution in my list
# I will have duplicates because this list necessarily includes all the industrialists mentioned in the SB list
# Eventually I will have to find a way to weed out the names of industrialists from the list of persons linked to institutions

# Cleaning the results file

# Renaming of the Date column to year 
instit_df <- instit_df %>% rename(Year = Date)

# Deletion of "" in the "Title"name" column
instit_df <- instit_df %>% mutate(Institution = str_remove_all(name, "\""))

# I check the unique mentions of institutions
instit_dfU <- instit_df %>% distinct(Institution)
# There are only 1,655 institutions (from 2,147)

# Cleaning of the Title column
instit_df <- instit_df %>% mutate(Title = str_remove_all(Title, "【|】|<img>|先生</|</im|</im|</|</im|, <f>|, <|先生小傳|先生，|Dr."))
# Put all Western names in title format
instit_df <- instit_df %>% mutate(Title = str_to_title(Title))

# Save results file for cleaning quotation marks
write_csv(instit_df, "instit_df.csv")

# Filter to eliminate results from a given source
instit_dft <- instit_df %>% filter(!str_detect(Source, "國民政府職官表"))
instit_dft <- instit_dft %>% filter(!str_detect(Source, "自由中國工商人物誌附錄"))
instit_dft <- instit_dft %>% filter(!str_detect(Title, "臺灣省被服工業同業公會"))
instit_dftf <- instit_dft %>% filter(!str_detect(Source, "外交檔案人物"))
# The filtering retained 29,852 entries
# I retained only one source (附錄二) that produced 102 entries for which unfortunately the name of the entry is not listed
# I can identify the entries in both my results file and the original file through the ID number


# The Title column includes both Chinese and English names
# Creation of a Name column by extracting the first 3 characters of personal names
instit_dftf$Name_Zh <- substr(instit_dftf$Title,1,3)
# I clean the Name_Zh column
instit_dftf <- instit_dftf %>% mutate(Name_Zh = str_remove_all(Name_Zh, "、|（|　"))
# Move the full Western names in the Name column
instit_dftf <- instit_dftf %>% mutate(Name_En = str_extract(Title,"[A-Za-z \\.-]+"))
# I clean the Name_En column
instit_dftf <- instit_dftf %>% mutate(Name_En = str_remove_all(Name_En, "-"))
# Move the full Western names in the Name column
# I remove all the latin characters from the Name_Zh column
instit_dftf <- instit_dftf %>% mutate(Name_Zh = str_remove_all(Name_Zh, "[A-Za-z	* \\.-]+"))
# I rename the Name_Zh column
instit_dftf <- instit_dftf %>% rename(Name_Zht =Name_Zh)

# Save results file
write.csv(instit_dftf, "instit_dftf.csv")

# In this file I have all the names of individuals linked to the institutions I qearched
# These individuals include all 384 that I searched previously
# Logically I need to filter out the names from the 384 list since they are duplicates
# I want to proceed through an antijoin


instit_dftf_filt <- anti_join(instit_dftf_filt, Industrialists_384, by = "Name_ZhT")
# The filtering dropped about 2,000 rows from 29,852 to 27,469

# I need to filter the names with only one character
instit_dftf_filt1 <- instit_dftf_filt %>% filter(nchar(Name_ZhT)<2)
instit_dftf_filt2 <- instit_dftf_filt %>% filter(!nchar(Name_ZhT)<2)
# This leaves 26,555 rows, but some entries in instit_dftf_filt1 can be retrieved through manual editing

# In instit_dftf_filt1, there is one lost name I need to correct "榮"
instit_dftf_filt1 <- instit_dftf_filt1 %>% mutate(Name_ZhT2 = str_replace(Name_ZhT, "榮", "榮鴻志"))
# I do not correct the other names because I will drop all the Who's whos before 1940 anyway

# I create a temporary file for instit_dftf_filt1 to merge with instit_dftf_filt2
instit_dftf_filttemp <- instit_dftf_filt1 %>% filter(str_detect(Name_ZhT2, "榮鴻志"))
instit_dftf_filttemp <- instit_dftf_filttemp %>% select(Id, Year, Title, Source, name, Institution, Name_ZhT, Name_En)
# I bind instit_dftf_filt2 and instit_dftf_filttemp
instit_dftf_filt2 <- bind_rows(instit_dftf_filt2, instit_dftf_filttemp)


# I count the number of unique individuals in the results file
instit_dftUzh <- instit_dftf_filt2 %>% group_by(Name_ZhT) %>% count() %>% View
instit_dftUen <- instit_dftf %>% group_by(Name_En) %>% count() %>% View
# I have 10,920 Chinese names, but I have 267 rows with no name (附錄二) which I processed below
# I have 235 names in English (actually names of Chinese in transliteration)


------------
## FROM HERE SPECIFIC SCRIPTS THAT SERVED TO ADDRES ISSUES IN THE SOURCES
# There were two cases: 
# zhmgmr1936 附錄二 (names replaced by 附錄二)
# 環球中國名人傳略 (names in English transliteration)
  
##   hmgmr1936 附錄二 Case
# I want to get the names from the zhmgmr1936 附錄二 source
library(XML)
library(methods)

# Upload xml file
# There is no need to import the file in the environment
# xmlToDataFrame reads it from the Files list directly

# Convert the input xml file to a data frame.
zhmg36 <- xmlToDataFrame("zhmgmr1936.xml")
print(zhmg36)

# I create a Name_Zh column to extract the first three characters in the Person column
zhmg36$Name_Zh <- substr(zhmg36$Person,1,3)

# Filter to retain only the rows  from a given source
zhmg36_st <- zhmg36 %>% filter(str_detect(story, "附錄二"))

# I select only the relevant columns
zhmg36_st <- zhmg36_st %>% select(Name_Zh, Person, story, page, datalist, namelist)

# Deletion of remaining < in Name_Zh
zhmg36_st <- zhmg36_st %>% mutate(Name_Zh = str_remove_all(Name_Zh,"<")) 

# To join the names in zhmg36_st and in the Instit_dft file, I need to extract the ID number in the id field of Instit_dft
# This will match to the id in the datalist field of zhmg36_st

# I create a new file based on Instit_dft with only the rows that do not contain a name
instit_miss <- instit_dftf_filt2 %>% filter(str_detect(Title, "附錄二"))

# I select the Id field and remove all "imh-16-" to create a new datalist in Instit_dft
instit_miss <- instit_miss %>% mutate(datalist = str_remove_all(Id,"imh-16-"))

# Inner_join between instit_miss and zhmg36_st with datalist as join
instit_dfc <- left_join (instit_miss, zhmg36_st, by = "datalist")

# I select the relevant columns in instit_dfc to create a matching file with Instit_dft
instit_dfcm <- instit_dfc %>% select(Id, Name_Zh.y, name, Title, Year, Source)

# Rename the Name_Zh.y column
instit_dfcm <- instit_dfcm %>% rename(Name_Zh = Name_Zh.y)

# Deletion of "" in the "Title"name" column
instit_dfcm <- instit_dfcm %>% mutate(Institution = str_remove_all(name, "\""))
# I reorder the columns
instit_dfcm <- instit_dfcm %>% select(Id, Name_Zh, Institution, Title, Year, Source)
# I rename the Title column
instit_dfcm <- instit_dfcm %>% rename(Name_En = Title)
# I empty the Name_en column
instit_dfcm <- instit_dfcm %>% mutate(Name_En = str_remove_all(Name_En, "附錄二　中華民國名人一覽"))
# I filter the last rows that have no name
instit_dfcm <- instit_dfcm %>% filter(!Name_Zh=="NA")

# Save results file
write.csv(instit_dfcm, "instit_dfcm.csv")


# Creation of a new instit_dfts file without the 102 rows for which there is no person's name
instit_dfts <- instit_dftf_filt2 %>% filter(!str_detect(Name_ZhT, "附錄二"))
# I obtain 26,314 entries

# I select and reorder the proper columns in both files
instit_dfts2 <- instit_dfts %>% select(Id, Name_ZhT, Institution, Year, Source)
instit_dfcm <- instit_dfcm %>% rename(Name_ZhT = Name_Zh)
instit_dfcm <- instit_dfcm %>% select(Id, Name_ZhT, Institution, Year, Source)
# Reassambling the full instit_dft file by binding rows with instit_dfcm
instit_dfts2 <- bind_rows(instit_dfts2, instit_dfcm)
# I obtain 26,401 entries

# Save results file
write.csv(instit_dfts2, "instit_dfts2.csv")


# instit_dfts2 still presents an issue with names from one source extracted in English only
# I processed the huanqiu file in the xml project to create a list of all the names in Chinese and the transliteration found in the Title column
# I processed the 環球中國名人傳略 cases separately (see script below)
# But for the current instance, I will only filter the clean data from instit_dft2a and add it to instit_dfts2

instit_dft2aFilt <- instit_dft2a %>% filter(str_detect(Source, "環球中國名人傳略"))
# I keep only the five colunms to be matched with instit_dft2simp
instit_dft2aFilt <- instit_dft2aFilt %>% select(Id, Name_Zh, Institution, Year, Source)
instit_dft2aFilt <- instit_dft2aFilt %>% rename(Name_ZhT = Name_Zht)

#I bind the two files
instit_dft2simp <- bind_rows(instit_dfts2, instit_dft2aFilt)
# I rename the file
institIMH <- instit_dft2simp
# I remove the empty rows when name is missing
institIMH <- institIMH %>% filter(!is.na(Name_ZhT))

write_csv(institIMH, "institIMH.csv")

---------------------
## 環球中國名人傳略 Case
# List of  individuals whose name was retrieved in English only (all from the same bilingual source 環球中國名人傳略)
# Create vector
  
ListSupt2 <- unlist(name_en)
ListSupt2_vec <- paste0("(", paste(ListSupt2, sep = "", collapse = "|"), ")$")

# Search the terms in IMH-zh, using the function search_documents() : 

# 1 - Create empty dataframe as a container for the DFs that each individual search will create
ListSupt2_df <- data.frame()

# 2 - Launch search
for (name in ListSupt2) {
  print(name)
  term <-paste0('"', name, '"') 
  
  # 3 - Save all results to individual data frames for each name
  df5 <- histtext::search_documents(term, "imh-zh")
  df5 <- df5 %>% mutate(name = term) # add term to keep track
  
  # 4 - collect each individual dataframe in one giant dataframe
  ListSupt2_df <- rbind(ListSup2_df, df5)
  
}

# I processed the source (huanqiu1944) that had produced results in English in the "xml" R project
# The direct extraction of the names in the supplementary list (ListSupt2) had produced only 9 results
# I do a join between instit_dft2 and huanqiujoin (only two columns from the huanqiu file)
# Upload huanqiujoin
library(readr)
huanqiujoin <- read_csv("huanqiujoin.csv")
# Rename Title column
huanqiujoin <- huanqiujoin %>% rename(Name_En = Title)
huanqiujoin <- huanqiujoin %>% rename(Name_Zh = pname2)
# Join files
instit_dft2a <- left_join(instit_dft2, huanqiujoin, by = "Name_En")
# The join does not match all because some names in huanqiu have lost their "-"
# I remove all the "-" in the TitleJ column in the huanqiujoin
huanqiujoinaA <- huanqiujoin %>% mutate(Name_En = str_remove_all(TitleJ,"-"))
# I select the relevant columns
huanqiujoin <- huanqiujoin %>% select(Name_En, Name_Zh)


# I do a second round of join between  instit_dft2a and huanqiujoin
instit_dft2a <- left_join(instit_dft2, huanqiujoin, by = "Name_En")
#Save results file
write_csv(instit_dft2a, "instit_dft2a.csv")


# The join do not catch all the names due to varying spelling or else
# Manual edition of the instit_dft2a file (deletion of columns, final completion of Chinese names)
# Upload curated instit_dft2a file
library(readr)
instit_dft2a <- read_delim("instit_dft2a.csv",
delim = ",", escape_double = FALSE, trim_ws = TRUE)

### End of script that processed 環球中國名人傳略


# Frequency of mentions
institIMHpers <- institIMH %>% group_by(Name_ZhT) %>% count()
institIMHpersCount <- institIMHpers %>% group_by(n) %>% count()


# I add the codes that categorize the institutions
# Upload Institution_Coding
Institution_Coding <- read_delim("Institution_Coding.csv",
                                 delim = ";", escape_double = FALSE, trim_ws = TRUE)


# I join institIMH and Institution_Coding
Institution_Coding <- Institution_Coding %>% rename(Institution = ID)
institIMH_code <- left_join(institIMH, Institution_Coding, by = "Institution")
# I join instit_wrk and Industrialists_384_Code
institIMH_code <- institIMH_code %>% select(-CodOrg3)
instit_dft2a <- instit_dft2a %>% rename(Name_ZhT = Name_Zh)
institIMH_code <- left_join(institIMH_code, Industrialists_384_code, by = "Name_ZhT")

#Save results file
write_csv(institIMH_code, "institIMH_code.csv")

# institIMH_code is my final complete file for the extraction of all the institutions with 26,947 entries
# from IMH-zh and the persons related to these institutions
# to be fully complete, I would need to add manually a few names from instit_dftf_filt1

# I check the unique mentions of institutions and individuals
instit_dft2IU <- institIMH_code %>% distinct(Institution)
# I obtain 1,203 institutions
instit_dft2PU <- institIMH_code %>% distinct(Name_ZhT)
# I obtain 11,000 individuals



### TRIMMED DOWN FILE TO MATCH 1947 DATA
### Selection of individuals based on year

# To compare with the 1947 list of industrialists I need to filter out publications published before 1947 (possibly keeping 1944)
institIMH_wrk <- institIMH_code %>% filter(Year > 1937)
institIMH_wrk <- institIMH_wrk %>% filter(Year < 1949)
# I get 8,916 entries
# I checked whether some industrialists were lost who may have appeared only in post-1949 directories
# I matched with Industrialists_384_code, but found no name.

# I check the unique mentions of institutions and individuals
institIMH_wrkOrg <- institIMH_wrk %>% distinct(Institution)
# I obtain 973 institutions
institIMH_wrkPer <- institIMH_wrk %>% distinct(Name_ZhT)
# I obtain 3,765 individuals

# The institIMH_wrk file still contains duplicates because some institutions come under different names
# Data cleaning and homogenizing
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution, "上海公共租界工部局", "工部局"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海工部局", "工部局"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "公共租界工部局", "工部局"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海交通銀行", "交通銀行"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海市參議員", "上海市參議會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海市商會", "上海總商會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海市臨時市參議會", "上海市臨時參議會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海市輪船業公會", "上海市輪船商業同業公會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海市銀行商業同業公會", "上海市銀行公會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海市銀行業同業公會", "上海市銀行公會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海特別市政府", "上海市政府"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海特別市黨部", "上海市黨部"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海聖約翰大學", "聖約翰大學"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海銀行公會", "上海市銀行公會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "中國內衣紡織染廠股份有限公司", "中國內衣織染廠"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "中國內衣公司", "中國內衣織染廠"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "中國化學工業社總務科", "中國化學工業社"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "中國國民黨", "國民黨"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "中國工業協會上海分會", "全國工業協會上海分會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "中國靑年黨", "靑年黨"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "中華民國機器棉紡織工業同業聯合會", "機器棉紡織工業同業聯合會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "中華民國商會全國聯合會", "全國商會聯合會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "仁豐染織廠門市部", "仁豐染織廠"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "仁餘染織廠係股份有限公司", "仁餘染織廠"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "中國全國工業協會", "全國工業協會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "冠生園股份有限公司", "冠生園"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "冠生園食品公司", "冠生園"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "北京淸華學校", "淸華大學"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "南通學院紡織工程", "南通學院"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海商業儲蓄銀行", "商業儲蓄銀行"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "商業儲蓄銀行", "上海商業儲蓄銀行"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "商聯會", "全國商會聯合會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "國民參政會", "參政會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "參政會", "國民參政會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "國民政府財政部", "財政部"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "國民政府軍事委員會", "軍事委員會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "國民黨上海市黨部", "上海市黨部"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "國營招商局", "招商局"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "國立復旦大學", "復旦大學"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "實業部上海魚市場", "上海魚市場"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "市府", "上海市政府"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "中華國產廠商聯合會", "廠商聯合會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "廠商聯合會", "中華國產廠商聯合會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "恒", "恆"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "江蘇省農民銀行", "江蘇農民銀行"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "法租界公董局", "公董局"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "浙江省政府委員兼財政廳", "浙江省政府"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "浙江省財政廳長", "浙江省財政廳"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "浦東地方建設公司", "浦東建設公司"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "申新紡織廠", "申新紡織總公司"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "申新紡織廠第九廠", "申新紡織總公司"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "申新紗廠", "申新紡織總公司"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "申新一廠", "申新紡織總公司"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "私立立信會計專科學校", "立信"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "立信", "交通銀行"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "全國經濟委員會", "經濟委員會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "經濟委員會", "全國經濟委員會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "美國哥倫比亞大學", "哥倫比亞大學"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "華成烟公司", "華成烟草公司"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "華成菸草公司", "華成烟草公司"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "華比煙公司營業", "華比煙公司"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "菸", "煙"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "華美烟公司", "華美烟草公司"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "上海華商證券交易所", "證劵交易所"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "證劵交易所", "上海華商證券交易所"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "財政廳長", "財政廳"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "財政廳長", "財政整理委員會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "全國資源委員會", "資委會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "資源委員會", "資委會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "資委會", "全國資源委員會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "郵匯局", "郵政儲金匯業局"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "郵政儲金匯業局會計處", "郵政儲金匯業局"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "金屬業同業聯合會上海冶鑄廠業同業公會", "上海冶鑄廠業同業公會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "防癆會", "防癆協會"))
institIMH_wrk <- institIMH_wrk %>% mutate(Institution2 = str_replace(Institution2, "高院", "高等法院"))


# Save results file
write.csv(institIMH_wrk, "institIMH_wrk.csv")
# The file institIMH_wrk contains only the individuals and institutions for the period 1938-1949, 
# instit_wrk contains 8,916 entries

institIMH_org <- institIMH_wrk %>% group_by(Institution2) %>% count()
# It produces 923 institutions (vs. 973 before data cleaning)
institIMH_indiv <- institIMH_wrk %>% distinct(Name_ZhT)
# I obtain 3,765 individuals

# I do an antijoin with the full 384 list to eliminate duplicates
institIMH_wrk2 <- anti_join(institIMH_wrk, Industrialists_384, by = "Name_ZhT")
# The number of rows is 8,860 (vs. 8,916)

# I need to assess the importance of each individual in terms of connections
# Number of mentions of individuals
IMHpersNo <- institIMH_wrk2 %>% group_by(Name_ZhT) %>% count
# I obtain 3,757 individuals with mention ranging from 1 to 79
IMHpers2 <- IMHpersNo %>% select(Name_ZhT)

# Number of mentions of institutions
IMHorgNo <- institIMH_wrk2 %>% group_by(Institution2) %>% count
# I obtain 911 institutions with mentions ranging from 1 to 247
IMHorgNo2 <- IMHorgNo %>% select(Institution2)
IMHorgNo2 <- unique(IMHorgNo2)



library(stringr)
# NETWORK ANALYSIS (1940s SAMPLE) for the IMH data
# I want to produce a node list and an edge list from institIMH_wrk2
# Edge list
institIMH_Edge <-  institIMH_wrk2 %>% select(Name_ZhT, Institution2)
# Remove NAs and odd names
institIMH_Edge <- institIMH_Edge %>% filter(!str_detect(Institution2, "NA"))
institIMH_Edge <- unique(institIMH_Edge) 
# The edge list contains 6,876 unique pairs

# Save results file
write.csv(institIMH_Edge, "institIMH_Edge.csv") 
# Node list
institIMH_Node1 <-  institIMH_wrk2 %>% select(Name_ZhT, CodOrg, CodOrg2)
institIMH_Node2 <-  institIMH_wrk2 %>% select(Institution2, CodOrg, CodOrg2)
institIMH_Node2 <-  institIMH_Node2 %>% rename(ID = Institution2)
institIMH_Node1 <-  institIMH_Node1 %>% rename(ID = Name_ZhT)
# I need to empty the content of CodOrg and CodOrg2 for institIMH_Node1 (Individuals, not Institutions)
# I was unable to find a proper solution and did it manually
# Download institIMH_Node1
write_csv(institIMH_Node1, "institIMH_Node1.csv")
# Clean content manually
# Upload cleaned file
# Remove duplicates
institIMH_Node1 <- unique(institIMH_Node1)
# Need to add the type column for each file
institIMH_Node1 <- institIMH_Node1 %>% mutate(Type = "PER")
institIMH_Node2 <- institIMH_Node2 %>% mutate(Type = "ORG")
# Reorder columns
institIMH_Node1 <- institIMH_Node1 %>% relocate(Type, .after = ID)
institIMH_Node2 <- institIMH_Node2 %>% relocate(Type, .after = ID)

institIMH_Node <- bind_rows(institIMH_Node1, institIMH_Node2)
institIMH_Node <- left_join(institIMH_Node, Industrialists_384_code)
institIMH_Node <- unique (institIMH_Node)

# Correction of some names
institIMH_Node <- institIMH_Node %>% mutate(ID = str_replace(ID, "俞恩培", "俞恩培"))
institIMH_Node <- institIMH_Node %>% mutate(ID = str_replace(ID, "余樨敬", "余穉敬"))
institIMH_Node <- institIMH_Node %>% mutate(ID = str_replace(ID, "王啟宇", "王啓宇"))
institIMH_Node <- institIMH_Node %>% mutate(ID = str_replace(ID, "錢新之", "錢永銘"))
institIMH_Edge <- institIMH_Edge %>% mutate(Institution = str_replace(Institution, "南洋兄弟煙草公司", "南洋兄弟烟草公司"))
institIMH_Edge <- institIMH_Edge %>% mutate(Institution = str_replace(Institution, "國產中華國產廠商聯合會", "中華國產廠商聯合會"))
institIMH_Edge <- institIMH_Edge %>% mutate(Institution = str_replace(Institution, "藥廠業同業公會", "製藥工業同業公會"))
institIMH_Edge <- institIMH_Edge %>% mutate(Institution = str_replace(Institution, "大來上海商業儲蓄銀行", "大來上海商業儲蓄銀行"))
institIMH_Edge <- institIMH_Edge %>% mutate(Institution = str_replace(Institution, "淸華大學", "清華大學"))
# The node list contains 4,680 nodes
# institIMH_Edge contains 6,876 edges
# Save results file
write.csv(institIMH_Node, "institIMH_Node.csv")
write.csv(institIMH_Edge, "institIMH_Edge.csv")




## New search for biographies 

# Originally I searched all the institutions that were linked to my original list of 384 industrialists
# From there I looked up all the individuals who had these institutions in their biography
# This is the institIMH_wrk file
# Logically the institIMH_wrk file supplements the data extracted from the search based on the 384 names
# It expands the net to include individuals that were related to these 384  industrialists through at least one institution
# I create a new search list based on IMHpers2
# I was not able to find a way to trim the list of names with sensible criteria
# The list include any person who was linked to one of the institutions linked to any industrialist
# I creates artificial connections between people who did not know each other
# They were just members of the same institution
# But the scale of these institutions varied greatly (company, Guomindang, etc.)
# I could select subgroups based on CodOrg and CodOrg2
# What I want to do is to see whether I can categorize the individuals through TM


# First I turn my list of names into a vector
ListInd2 <- unlist(IMHpers2)

# Search the terms in IMH-zh, using the function search_documents() : 
# 1 - Create empty dataframe as a container for the DFs that each individual search will create
imhnew_df <- data.frame()

# 2 - Launch search
for (name in ListInd2) {
  print(name)
  term <-paste0('"', name, '"') 
  
  
  # 3 - Save all results to individual data frames for each name
  df <- histtext::search_documents(term, "imh-zh")
  df <- df %>% mutate(name = term) # add term to keep track
  
  # 4 - collect each individual dataframe in one giant dataframe
  imhnew_df <- rbind(imhnew_df, df)

}


# Save results file
write_csv(imhnew_df, "imhnew_df.csv")
# I obtain a file with 12,217 rows


# I retrieve the full text for the individuals in imhnew_df
imhnew_full_text <- histtext::get_documents(imhnew_df, "imh-zh")
imhnew_full_text <- unique(imhnew_full_text)


# I want to add a column with the name that served for the search
# I select only the DocId and name columns in institIMH_wrk
imhnew_pers <-  institIMH_wrk %>% select(Id, Name_ZhT)
# I rename the Id column
imhnew_pers <-  imhnew_pers %>% rename(DocId = Id)

# I join the two files by Id
imhnew_full_text2 <- left_join(imhnew_full_text, imhnew_pers, by = "DocId")
imhnew_full_text <- unique(imhnew_full_text2)

# Save results file
write_csv(imhnew_full_text, "imhnew_full_text.csv")

# The imhnew_full_text file does not have a clean and complete column with the name of the individuals
# Name_ZhT is incomplete
# Title is complete, but with lots of typos
# I first do a cleaning of the Title column
imhnew_full_text_corr <- imhnew_full_text %>% mutate(Title = str_replace_all(Title, "[^[\\p{Han}]]", " "))
imhnew_full_text_corr <- imhnew_full_text_corr %>% mutate(Title = str_remove_all(Title, "先生"))
# Remove blank spaces
imhnew_full_text_corr$Title <- str_squish(imhnew_full_text_corr$Title) 
# Extract names only (to remove additional characters that are not part of the names)
imhnew_full_text_corr$Title2 <- substr(imhnew_full_text_corr$Title,1,3)
# Merge the content Name_ZhT and Title2 to obtain a single Name_ZhT column
imhnew_full_text_corr <- imhnew_full_text_corr %>% mutate(NameNew = coalesce(Name_ZhT, Title2))
# Some names are missing due to their embedding in the text as before
# I filter out irrelevant sources (no biographical text)
imhnew_full_text_corr <- imhnew_full_text_corr %>% filter(!str_detect(Source, "國民政府職官表"))
imhnew_full_text_corr <- imhnew_full_text_corr %>% filter(!str_detect(Source, "近代海關人物"))
imhnew_full_text_corr <- imhnew_full_text_corr %>% filter(!str_detect(Source, "外交檔案人物"))


# I select the empty rows
imhnew_full_text_corrNA <- imhnew_full_text_corr %>% filter(str_detect(Source, "環球中國名人傳略"))
imhnew_full_text_corrNA <- imhnew_full_text_corrNA %>% filter(is.na(Name_ZhT))
# Remove all non Chinese characters in the Text column
imhnew_full_text_corrNA <- imhnew_full_text_corrNA %>% mutate(Text = str_replace_all(Text, "[^[\\p{Han}]]", " "))
# Remove blank spaces
imhnew_full_text_corrNA$Text <- str_squish(imhnew_full_text_corrNA$Text) 
# Remove the NameNew column
imhnew_full_text_corrNA <- imhnew_full_text_corrNA %>% select(-NameNew)
# Extract the names of individuals (first 3 characters)
imhnew_full_text_corrNA$NameNew <- substr(imhnew_full_text_corrNA$Text,1,3)

# I merge the original imhnew_full_text_corr file and imhnew_full_text_corrNA
# First I remove the empty rows from the 環球中國名人傳略 source
# I was not able to find a script that allows me to "str_detect" on two columns with two different criteria
# I want to "str_detect" 環球中國名人傳略 in the Source  column AND NAs in the Name_ZhT column
# I download imhnew_full_text_corr and clean manually
write_csv(imhnew_full_text_corr, "imhnew_full_text_corr.csv")
# I upload imhnew_full_text_corr from which I deleted the 73 rows with empty Name_ZhT value
imhnew_full_text_corr <- read_csv("imhnew_full_text_corr.csv",
col_types = cols(Date = col_character(),
...9 = col_skip(), ...10 = col_skip()))
# I reconstitute the whole imhnew_full_text_corr with bind_rows
imhnew_full_text_corr <- bind_rows(imhnew_full_text_corr, imhnew_full_text_corrNA)
# Remove the work columns
imhnew_full_text_corr <- imhnew_full_text_corr %>% select(-Name_ZhT, -Title, -Title2)
# Rename NameNew
imhnew_full_text_corr <- imhnew_full_text_corr %>% rename(Name_ZhT = NameNew)
# Reorder columns
imhnew_full_text_corr <- imhnew_full_text_corr %>% select(DocId, Name_ZhT, Date, Text, Source)
# Remove name of individuals in the Text column
imhnew_full_text_corr <- imhnew_full_text_corr %>% mutate(Text2= str_remove_all(Text, Name_ZhT))

# Save file
write_csv(imhnew_full_text_corr, "imhnew_full_text_corr.csv")

## Trimming down the individuals from the original IMHpers2 basis
# In Cytoscape I selected only the individuals with at least 3 degrees
# I want to limit the search in biographies to these individuals
# I do an antijoin with the full 384 list to eliminate the individuals I already have
Industrialists_384_code <- Industrialists_384_code %>% rename(Name_ZhT = ID)
FACTMC3 <- left_join(FACTMC3, Industrialists_384_code, by = "Name_ZhT")
FACTMC3 <- FACTMC3 %>% filter(!is.na(CodeOrg3))
# I join FACTMC3 and imhnew_TM2a
FACTMC3ft <- anti_join(imhnew_TM2a, FACTMC3)
FACTMC3ft <- unique(FACTMC3ft)
# I add the FACT code
FACTMC3ft <- left_join(FACTMC3ft, Industrialists_384_code, by = "Name_ZhT")
# I remove the individuals tagged as FACT
FACTMC3ft <- FACTMC3ft %>% filter(is.na(CodeOrg3))
# I count the number of mentions of individuals in the sources
FACTMC3ftPER <- FACTMC3ft %>% group_by(Name_ZhT) %>% count()
# I select only those with at least 5 mentions
FACTMC3ftPER5 <- FACTMC3ftPER %>% filter(n>4) 
FACTMC3ftPER5U <- FACTMC3ftPER5 %>% select(-n)
# I join FACTMC3ftPER5U and imhnew_TM2a to obtain the biographies
FACTMC3ftPER5U <- left_join(FACTMC3ftPER5U, imhnew_TM2a)
# The first rows come with erros in the name: 中日文, 中越文, 中韓文
# I need to repeat the name extraction procedure used above
library(stringi)
FACTMC3ftPER5U <- FACTMC3ftPER5U %>% mutate(NameTemp = stri_sub(Tokens, -3))
FACTMC3ftPER5U$NameTemp <- str_squish(FACTMC3ftPER5U$NameTemp) 
FACTMC3ftPER5Utmp1 <- FACTMC3ftPER5U %>% filter(str_detect(Name_ZhT, "中日文"))
FACTMC3ftPER5Utmp2 <- FACTMC3ftPER5U %>% filter(str_detect(Name_ZhT, "中越文"))
FACTMC3ftPER5Utmp3 <- FACTMC3ftPER5U %>% filter(str_detect(Name_ZhT, "中韓文"))
FACTMC3ftPER5Utmp <- bind_rows(FACTMC3ftPER5Utmp1, FACTMC3ftPER5Utmp2, FACTMC3ftPER5Utmp3)
FACTMC3ftPER5Utmp <- FACTMC3ftPER5Utmp %>% select(Tokens, DocId, Length, Date, Source, NameTemp)
FACTMC3ftPER5Utmp <- FACTMC3ftPER5Utmp %>% relocate(NameTemp, .after = Length)
FACTMC3ftPER5Utmp <- FACTMC3ftPER5Utmp %>% rename(Name_ZhT = NameTemp)
# I filter out the rows with wrong names
FACTMC3ftPER5Ua <- FACTMC3ftPER5U %>% filter(!str_detect(Name_ZhT, "中日文"|"中越文"|"中韓文"))
# I remove the nameTemp column from FACTMC3ftPER5Ua
FACTMC3ftPER5Ua <- FACTMC3ftPER5Ua %>% select(-NameTemp)
# I reconstitute the final FACTMC3ftPER5U file
FACTMC3ftPER5U <- bind_rows(FACTMC3ftPER5Ua, FACTMC3ftPER5Utmp)
# I count the number of mentions of individuals in the sources
FACTMC3ftPER5a<- FACTMC3ftPER5U %>% group_by(Name_ZhT) %>% count()
# I select only those with at least 5 mentions
FACTMC3ftPER5a <- FACTMC3ftPER5a %>% filter(n>4) 
# I link the name to the biographies
FACTMC3ftPER5a <- left_join(FACTMC3ftPER5a, imhnew_TM2a)
#  is the file from which I want to extract the biographical data
# I will add the new biographical data to the individuals analyzed in SNA
# Save file
write_csv(FACTMC3ftPER5a, "FACTMC3ftPER5a.csv")


# I want to extract the data in the biographies
# I plan to use a mix of regex rules to extract the data
# First separate row with dual information (two or more positions)
# I separate based on the name of the province
# Upload and filter list of provinces and location marker
# I create subfiles that target specifically indistrialists and businessmen
FACTplant <- FACTMC3ftPER5a %>% filter(str_detect(Tokens, "廠"))
FACTcomp <- FACTMC3ftPER5a %>% filter(str_detect(Tokens, "公司"))
FACTbusi <- bind_rows(FACTplant, FACTcomp)
FACTbusi <- unique(FACTbusi)
FACTbusi <- FACTbusi %>% separate_rows(Tokens, sep=" ")
FACTbusi <- FACTbusi %>% rename(Data = Tokens)
# I add the original Tokens column
FACTMC3lean <- FACTMC3ftPER5a %>% select(DocId, Tokens)
FACTbusi <- left_join(FACTbusi, FACTMC3lean)
FACTbusi <- unique(FACTbusi)
# Save file and edit manually
write_csv(FACTbusi, "FACTbusi.csv")

# I curated FACTbusi manually to homogenize names
# I used filters to split up the data by category (position, education, etc.)
# I merge these subfiles with the main file (FACTbusi2)
FACTbusi_Pos <- FACTbusi_Pos %>% rename (Position = Data_ed)
FACTbusi_Prov <- FACTbusi_Prov %>% rename (Province = Data_ed)
FACTbusi_Loc <- FACTbusi_Loc %>% rename (City = Data_ed)
FACTbusi_Educ <- FACTbusi_Educ %>% rename (Education = Data_ed)
FACTbusi_Deg <- FACTbusi_Deg %>% rename (Degree = Data_ed)
FACTbusi_Disci <- FACTbusi_Disci %>% rename (Discipline = Data_ed)

FACTbusi2a <- left_join(FACTbusiJ, FACTbusi_Prov, c("DocId"))
FACTbusi2b <- left_join(FACTbusi2a, FACTbusi_Loc, c("DocId"))
FACTbusi2c <- left_join(FACTbusi2b, FACTbusi_Educ, c("DocId"))
FACTbusi2d <- left_join(FACTbusi2c, FACTbusi_Deg, c("DocId"))
FACTbusi2e <- left_join(FACTbusi2d, FACTbusi_Disci, c("DocId"))
# Save file
write_csv(FACTbusi2e, "FACTbusi2e.csv")
# I edited FACTbusi2e.csv to homogenize all the data (Birth_Prov, Loc, Education, degree, etc.)
# I simplified by selecting only the relevant data as personal attributes and created FACTbusi2Attrib

# For MCGD I need to have both the institution and the position
# To achieve this, I implement NER on the set of documents in FACTbusi
# I select only the ORG
# I do a concordance search based on the list of institutions
# I extract the position from Before or After
# Select relevant columns to get documents
FACTbusi_ID <- FACTbusi %>% select(DocId)
FACTbusi_ID <- unique(FACTbusi_ID)
# Get documents based on ID list
FACTbusi_IDtxt <- get_documents(FACTbusi_ID, "imh-zh")
# Implement NER extraction
FACTbusi_IDner <- histtext::ner_on_corpus(FACTbusi_IDtxt, "imh-zh") 
# Select only institutions
FACTbusi_IDOrg <- FACTbusi_IDner %>% filter(str_detect(Type, "ORG"))
FactOrg <- FACTbusi_IDOrg %>% select(Text)
FactOrg <- unique(FactOrg)
# Add number of characters for Text
FactOrg <- FactOrg %>% mutate(N = nchar((Text)))
# Select names with at least 2 characters
FactOrg <- FactOrg %>% filter(N >1)
write_csv(FactOrg, "FactOrg.csv")


# First I turn my list of names into a vector
# Create vector
ListOrg <- unlist(FactOrg)

# Search the terms in the IMH-zh, using the function search_documents() : 
# 1 - Create empty dataframe as a container for the DFs that each individual search will create
complete_dft <- data.frame()

# 2 - Launch search
for (name in ListOrg) {
  print(name)
  term <-paste0('"', name, '"') 
  
  # 3 - Save all results to individual data frames for each name
  df <- histtext::search_concordance(term, corpus="imh-zh", context_size = 25)
  df <- df %>% mutate(name = term) # add term to keep track
  
  # 4 - collect each individual dataframe in one giant dataframe
  complete_dft <- rbind(complete_dft, df)
  
}

FACTbusiConc <- complete_dft

FACTbusiConcJ <- inner_join(FACTbusiConc, FACTbusi_ID, by = "DocId")
FACTbusiConcJ <- unique(FACTbusiConcJ)

#I create a list of positions FACTbusi_Pos
FACTbusiPosList <- FACTbusi_Pos%>% select(Position)
FACTbusiPosList <- unique(FACTbusiPosList)
write_csv(FACTbusiPosList, "FACTbusiPosList.csv")

# I extract the positions from FACTbusiConcJ in a new column
FACTbusiConcJ2 <- FACTbusiConcJ %>% mutate(Position = str_extract(After, "交通部次長|內務司司長|兵工組主任|利大號經理|副主任委員|勞工科主任|受託部經理|大理院院長|實業司司長|工商部次長|工業處處長|常務理事長|技術司司長|政治系主任|濬浦局局長|航政司司長|財政科科長|軍中校股長|中國代表|主任委員|主席委員|交通總長|代理廳長|候補理事|僉事秘書|內務總長|兵工委員|分區稽核|刑庭庭長|副工程師|副總經理|司法總長|名譽理事|國務總理|執業律師|執行委員|執行董事|外交祕書|專門委員|常任次長|常務委員|常務次長|常務理事|常務監事|常務董事|廣西提督|敎務主任|敎育科長|教育科長|教育總長|業務委員|游泳委員|營業主任|祕書主任|秘書主任|立法委員|管理主任|簡任技正|總務主任|英文祕書|華副經理|華會計長|訓導主任|設計委員|設計處長|財政廳長|財政總長|軍務課長|農商總長|醫務主任|副局長|副廠長|副會長|副校長|副經理|副總裁|副議長|創辦人|參政員|委員長|工程師|建築師|敎務長|教務長|會計師|會議長|監察人|祕書長|秘書長|總代表|總務長|總司理|總祕書|總經理|總編輯|繙譯官|華事長|華經理|董事長|省長|主任|主席|主持|代表|代辦|創立|創設|創辦|務長|協理|參事|台長|團長|委員|專事|少將|局長|幹丞|庭長|廠主|廠長|廳長|律師|所長|技士|技師|技正|敎員|敎席|敎授|教員|教授|會員|會董|會長|校董|校長|檢驗|理事|監事|監學|監察|監理|督辦|社長|祕書|科長|秘書|稽核|管理|經理|編纂|編輯|總理|總董|總辦|署長|職員|股東|董事|董監|處長|記者|課長|講師|議員|買辦|賬員|部長|醫師|院董|院長|顧問"))
write_csv(FACTbusiConcJ2, "FACTbusiConcJ2.csv")

# I filter out the empty rows in Position
FACTbusiPos2 <- FACTbusiConcJ2 %>% filter(!is.na(Position))
# I remove the concordance columns
FACTbusiPos2a <- FACTbusiPos2 %>% select(-Before, -Matched, -After)
# I remove the quotation marks from name
FACTbusiPos2a <- FACTbusiPos2a %>% mutate(name = str_remove_all(name, "\""))
# I select DocId, name and Position for matching with individuals
FACTbusiPos2b <- FACTbusiPos2a %>% select(DocId, name, Position)
# I select Individuals and DocId in FACTbusi because I want to process only the individuals in my initial FACTbusi file
FACTbusi_Per <- FACTbusi %>% select(Name_ZhT, DocId)
FACTbusi_Per <- unique(FACTbusi_Per)
# I join the file with Individuals and the file with positions
FACTbusiPosition <- left_join(FACTbusiPos2b, FACTbusi_Per)
write_csv(FACTbusiPosition, "FACTbusiPosition.csv")
# FACTbusiPosition can be used to importa data into MCBD

# Prepare data to add to initial IMH data for SNA
# Prepare edge list
FACTbusiEdge <- FACTbusiPosition %>% select(Name_ZhT, name)
# Rename column
FACTbusiEdge <- FACTbusiEdge %>% rename(Institution = name)
FACTbusiEdge <- FACTbusiEdge %>% filter(!str_detect(Name_ZhT, "馮玉祥"))
write_csv(FACTbusiEdge, "FACTbusiEdge.csv")

# Prepare node list
FACTbusiNode1 <- FACTbusiPosition %>% select(Name_ZhT)
# Add Type column
FACTbusiNode1 <- FACTbusiNode1 %>% mutate(Type = "PER")
# Rename column ID
 rename (ID = Name_ZhT)
 
FACTbusiNode1a <- FACTbusiNode1 %>% group_by(ID) %>% count()

FACTbusiNode2 <- FACTbusiPosition %>% select(name)
# Add Type column
FACTbusiNode2 <- FACTbusiNode2 %>% mutate(Type = "ORG")
# Rename column ID
FACTbusiNode2 <- FACTbusiNode2 %>% rename (ID = name)

# Bind to form the node list
FACTbusiNode <- bind_rows(FACTbusiNode1, FACTbusiNode2)
FACTbusiNode <- unique(FACTbusiNode)
# Remove 馮玉祥 
FACTbusiNode <- FACTbusiNode %>% filter(!str_detect(ID, "馮玉祥"))
# Corrections
FACTbusiNode <- FACTbusiNode %>% mutate(ID = str_replace(ID, "資 源委", "資源委員"))
FACTbusiNode <- FACTbusiNode %>% mutate(ID = str_replace(ID, "資源委員", "全國資源委員"))
FACTbusiEdge <- FACTbusiEdge %>% mutate(Institution = str_replace(Institution, "資 源委", "資源委員"))
FACTbusiEdge <- FACTbusiEdge %>% mutate(Institution = str_replace(Institution, "資源委員", "全國資源委員"))
FACTbusiNode <- FACTbusiNode %>% mutate(ID = str_replace(ID, "會民生橡皮廠", "民生橡皮廠"))
FACTbusiNode <- FACTbusiNode %>% mutate(ID = str_replace(ID, "上海民生橡", "民生橡皮廠"))
FACTbusiEdge <- FACTbusiEdge %>% mutate(Institution = str_replace(Institution, "會民生橡皮廠", "民生橡皮廠"))
FACTbusiEdge <- FACTbusiEdge %>% mutate(Institution = str_replace(Institution, "上海民生橡", "民生橡皮廠"))

write_csv(FACTbusiEdge, "FACTbusiEdge.csv")
write_csv(FACTbusiNode, "FACTbusiNode.csv")



## Processing the remain biographies [NOT DONE - FOR LATER]
# I implement the same procedure as for 廠 and 公司 fo the other institutions
FACToth1 <- FACTMC3ftPER5a %>% filter(!str_detect(Tokens, "廠"))
FACToth2 <- FACTMC3ftPER5a %>% filter(!str_detect(Tokens, "公司"))
# Bind to form the full list
FACToth <- bind_rows(FACToth1, FACToth2)
FACToth <- unique(FACToth)
# Check names in FACToth
FACTothname <- FACToth %>% group_by(Name_ZhT) %>% count()
FACTbusiname <- FACTbusi %>% group_by(Name_ZhT) %>% count()
FACTnewname <- anti_join(FACTothname, FACTbusiname, by = "Name_ZhT")
# FACTnewname has 66 names that were not include din the previous round of data processing (FACTbusi)
# I bing back with the FACToth to add the original tokens data
FACToth2 <- left_join(FACTnewname, FACToth, by = "Name_ZhT")

# I select the DocId of FACToth2 to retrieve the full text
FACToth2ID <- FACToth2 %>% select(DocId)
FACToth2ID <- unique(FACToth2ID)

# Get documents based on DocID list
FACToth2txt <- get_documents(FACToth2ID, "imh-zh")
# Implement NER extraction
FACToth2ner <- histtext::ner_on_corpus(FACToth2txt, "imh-zh") 
# Select only institutions
FACToth2nerOrg <- FACToth2ner %>% filter(str_detect(Type, "ORG"))
FACToth2nerPER <- FACToth2ner %>% filter(str_detect(Type, "PER"))
Factoth2Org <- FACToth2nerOrg %>% select(Text)
Factoth2Org <- unique(Factoth2Org)
# Add number of characters for Text
Factoth2Org <- Factoth2Org %>% mutate(N = nchar((Text)))
# Select names with at least 2 characters
Factoth2Org <- Factoth2Org %>% filter(N >2)
write_csv(Factoth2Org, "Factoth2Org.csv")
# I do a concordance search

# I extract the positions

#########
# First I turn my list of names into a vector
# Create vector
Factoth2Org <- Factoth2Org %>% select(Text)
ListOrg2 <- unlist(Factoth2Org)

# Search the terms in the IMH-zh, using the function search_documents() : 
# 1 - Create empty dataframe as a container for the DFs that each individual search will create
complete_dft <- data.frame()

# 2 - Launch search
for (name in ListOrg2) {
  print(name)
  term <-paste0('"', name, '"') 
  
  # 3 - Save all results to individual data frames for each name
  df <- histtext::search_concordance(term, corpus="imh-zh", context_size = 25)
  df <- df %>% mutate(name = term) # add term to keep track
  
  # 4 - collect each individual dataframe in one giant dataframe
  complete_dft <- rbind(complete_dft, df)
  
}

FACTothConc <- complete_dft

FACTothJ <- inner_join(FACTothConc, FACToth2ID, by = "DocId")
FACTothJ <- unique(FACTothJ)
write_csv(FACTothJ, "FACTothJ.csv")

# I extract the positions from FACTothJ in a new column
FACTothJ2 <- FACTothJ %>% mutate(Position = str_extract(After, "交通部次長|內務司司長|兵工組主任|利大號經理|副主任委員|勞工科主任|受託部經理|大理院院長|實業司司長|工商部次長|工業處處長|常務理事長|技術司司長|政治系主任|濬浦局局長|航政司司長|財政科科長|軍中校股長|中國代表|主任委員|主席委員|交通總長|代理廳長|候補理事|僉事秘書|內務總長|兵工委員|分區稽核|刑庭庭長|副工程師|副總經理|司法總長|名譽理事|國務總理|執業律師|執行委員|執行董事|外交祕書|專門委員|常任次長|常務委員|常務次長|常務理事|常務監事|常務董事|廣西提督|敎務主任|敎育科長|教育科長|教育總長|業務委員|游泳委員|營業主任|祕書主任|秘書主任|立法委員|管理主任|簡任技正|總務主任|英文祕書|華副經理|華會計長|訓導主任|設計委員|設計處長|財政廳長|財政總長|軍務課長|農商總長|醫務主任|副局長|副廠長|副會長|副校長|副經理|副總裁|副議長|創辦人|參政員|委員長|工程師|建築師|敎務長|教務長|會計師|會議長|監察人|祕書長|秘書長|總代表|總務長|總司理|總祕書|總經理|總編輯|繙譯官|華事長|華經理|董事長|省長|主任|主席|主持|代表|代辦|創立|創設|創辦|務長|協理|參事|台長|團長|委員|專事|少將|局長|幹丞|庭長|廠主|廠長|廳長|律師|所長|技士|技師|技正|敎員|敎席|敎授|教員|教授|會員|會董|會長|校董|校長|檢驗|理事|監事|監學|監察|監理|督辦|社長|祕書|科長|秘書|稽核|管理|經理|編纂|編輯|總理|總董|總辦|署長|職員|股東|董事|董監|處長|記者|課長|講師|議員|買辦|賬員|部長|醫師|院董|院長|顧問"))
write_csv(FACTothJ2, "FACTothJ2.csv")

# I filter out the empty rows in Position
FACTothJ2 <- FACTothJ2 %>% filter(!is.na(Position))
# I remove the concordance columns
FACTothJ2a <- FACTothJ2 %>% select(-Before, -Matched, -After)
# I remove the quotation marks from name
FACTothJ2a <- FACTothJ2a %>% mutate(name = str_remove_all(name, "\""))
# I select DocId, name and Position for matching with individuals
FACTothJ2b <- FACTothJ2a %>% select(Name_ZhT, name, Position, DocId)
write_csv(FACTothJ2b, "FACTothJ2b.csv")

# Corrections
# Establish list of unique names
FACTothJ2bnme <- FACTothJ2b %>% group_by(name) %>% count()
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海 市", "上海市"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海 市", "上海市"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海 市", "上海市"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "國 民政府", "國民政府"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海 市醫師公會", "上海市醫師公會"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "商務印書舘", "商務印書館"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "大夏 大學", "大夏大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海 美術專科學校", "上海美術專科學校"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海公共租界工部局", "工部局"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海同仁醫院", "同仁醫院"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海同德醫院", "同德醫院"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海商務印書館編譯", "上海商務印書館"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海大夏大學", "大夏大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海大陸銀行", "大陸銀行"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海特別市政府", "上海市政府"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海特別市政府教育局", "教育局"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海聖約翰", "聖約翰"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "翰大 學", "翰大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海聖約翰大學醫學院", "上海聖約翰大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海聖約翰大學醫科", "上海聖約翰大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海臨 時法院", "上海臨時法院"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "交通部上海工業 專門學校", "交通部上海工業專門學校"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "舘", "館"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "任", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "國民政 府司法部", "國民政府司法部"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海大陸銀行", "大陸銀行"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "北京協和醫院", "北京協和醫學院"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "北京協和醫學校", "北京協和醫學院"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "北京大學史", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "北京師範大學物理系", "北京師範大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "北平", "北京"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "農業專門 學校", "農業專門學校"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "北方總", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "北洋海 軍醫官大淸紅十字會醫學堂", "紅十字會醫學堂"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "南京國民政府", "國民政府"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "南京政府", "國民政府"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "南京金陵大學", "金陵大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "司法次長", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "司法行政部長", "司法行政部"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "同仁廣仁（宏仁）兩醫院", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "吳淞中國公學中學部", "吳淞中國公學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "商民部長", "商民部"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "四川威武將軍", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "國學專修 學校", "國學專修學校"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "國民參政", "國民參政會"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "國民政府司法行政部", "司法行政部"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "國民政府司法院", "司法院"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "國民政府外交部", "外交部"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "國民政府實業部", "實業部"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "國民政府教育部普通教育司", "教育部"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "國民政府立法院", "立法院"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "國民政府軍事委", "軍事委員會"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上 海醫學院", "上海醫學院"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "國立 ", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "國立", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "曁南大學商學院", "曁南大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "曁南大學教育學院", "曁南大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "大夏大學上海分校", "大夏大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "大夏大學經濟", "大夏大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "大淸紅十字會醫學堂", "紅十字會醫學堂"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "廣東新", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "敎", "教"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "本薛 爾凡宜亞大學", "本薛爾凡宜亞大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "杭州之江大學", "之江大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "江教育司長", "江教育司"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "江蘇教育廳長", "江蘇教育廳"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "江蘇省 敎育", "江蘇教育廳"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "江蘇省敎育廳", "江蘇敎育廳"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "浙江嘉善人", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "浙江民政長", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "淸華大學歷史學系", "淸華大學歷"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "滬江，光華等大學", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "爲國府", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "爲愛國女學校", "愛國女學校"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "留美同學", "留美同學會"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "紅十字會 第一醫院", "紅十字會第一醫院"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "美國哈佛大學", "哈佛大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "臺灣新", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "英國倫敦大學", "倫敦大學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "金華中", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "音廣 播電", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海St. Antoine", ""))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海中國公學", "中國公學"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海中華書局編輯", "上海中華書局"))
FACTothJ2b <- FACTothJ2b %>% mutate(name = str_replace(name, "上海光華大學", "光華大學"))

write_csv(FACTothJ2b, "FACTothJ2b.csv")
# FACTothJ2b can be used for import into MCBD



# Prepare data to add to initial IMH data for SNA
# Prepare edge list
FACTothEdge <- FACTothJ2b %>% select(Name_ZhT, name)
# Rename column
FACTothEdge <- FACTothEdge %>% rename(Institution = name)
write_csv(FACTothEdge, "FACTothEdge.csv")

# Prepare node list
FACTothNode1 <- FACTothJ2b %>% select(Name_ZhT)
# Add Type column
FACTothNode1 <- FACTothNode1 %>% mutate(Type = "PER")
# Rename column ID
FACTothNode1 <- FACTothNode1 %>% rename (ID = Name_ZhT)

FACTothNode2 <- FACTothJ2b %>% select(name)
# Add Type column
FACTothNode2 <- FACTothNode2 %>% mutate(Type = "ORG")
# Rename column ID
FACTothNode2 <- FACTothNode2 %>% rename (ID = name)

# Bind to form the node list
FACTothNode <- bind_rows(FACTothNode1, FACTothNode2)
FACTothNode <- unique(FACTothNode)

write_csv(FACTothEdge, "FACTothEdge.csv")
write_csv(FACTothNode, "FACTothNode.csv")



# FACTothEdge and FACTothNode constitute the last circle of individuals linked to industrialists
# My data is made up of two main sets: 
# the data based on the search for the 384 industrialists in IMH
# the data based on the search for individuals through the institutions associated to the industrialists

# I need to add the CodOrg coding to the edge lists
FACTbusiNode <- left_join(FACTbusiNode, Institution_Coding_join)
FACTothNode <- left_join(FACTothNode, Institution_Coding_join)

# I want ot add the CodOrg3 FACT to the name of individuals
# Produce a list of the individuals linked to 廠
FACTbusiEdgeFCT <- FACTbusiEdge %>% filter(str_detect(Institution, "廠"))
FACTbusiEdgeFCT <- FACTbusiEdgeFCT %>% mutate(CorOrg3 = "FACT")
FACTbusiEdgeFCTa <- FACTbusiEdgeFCT %>% select(Name_ZhT, CorOrg3)
FACTbusiEdgeFCTa <- FACTbusiEdgeFCTa %>% rename(CodOrg3 = CorOrg3)
FACTbusiEdgeFCTa <- unique(FACTbusiEdgeFCTa) 
FACTbusiEdgeFCTa <- FACTbusiEdgeFCTa %>% rename(ID = Name_ZhT)
# I add the CodOrg3 to FACTbusiNode
FACTbusiNode <- left_join(FACTbusiNode, FACTbusiEdgeFCTa)
write_csv(FACTbusiNode, "FACTbusiNode.csv")

# I do the same with FACTothNode
FACTothNode <- left_join(FACTothNode, FACTbusiEdgeFCTa)
# There is no match, which is ok

# I bind the two Node and Edge list to constitute the basis for matching with Edge47all and Node47all in 2 steps
# Step 1: bind with FACTbusi
Node47all <- Node47all %>% rename(CodOrg3 = CodeOrg3)
Node47allbusi <- bind_rows(Node47all, FACTbusiNode)
Node47allbusi <- unique(Node47allbusi)
write_csv(Node47allbusi, "Node47allbusi.csv")
Edge47allbusi <- bind_rows(Edge47all,FACTbusiEdge)
Edge47allbusi <- unique(Edge47allbusi)
write_csv(Edge47allbusi, "Edge47allbusi.csv")
# I obtain Node47allbusi with 6,237 rows and Edge47allbusi with 8,964 rows

# Step 2: bind with FACToth
Node47allbusiOth <- bind_rows(Node47allbusi, FACTothNode)
Node47allbusiOth <- unique(Node47allbusiOth)
write_csv(Node47allbusiOth, "Node47allbusiOth.csv")
Edge47allbusiOth <- bind_rows(Edge47allbusi, FACTothEdge)
Edge47allbusiOth <- unique(Edge47allbusiOth)
write_csv(Edge47allbusiOth, "Edge47allbusiOth.csv")
# I obtain Node47allbusiOth with 6,541 rows and Edge47allbusi with 9,448 rows


# I need to do a little tidying with the Edge47allbusiJ file
# I use FACT_Remov to tag the names I want ot remove from Edge47allbusiJ
FACT_Remov <- FACT_Remov %>% rename (Institution = ID)
Edge47allbusiJ <- left_join(Edge47allbusi, FACT_Remov)
Edge47allbusiJ <- Edge47allbusiJ %>% filter(is.na(CodOrg))
Edge47allbusi <- Edge47allbusiJ

#
Edge47allbusi <- Edge47allbusi %>% mutate(Institution = str_replace(Institution, "三一印刷股份有限公司", "三一印刷公司"))
Node47allbusi <- Node47allbusi %>% mutate(ID = str_replace(ID, "三一印刷股份有限公司", "三一印刷公司"))
Edge47allbusi <- Edge47allbusi %>% select(-CodOrg)

write_csv(Edge47allbusi, "Edge47allbusi.csv")
write_csv(Node47allbusi, "Node47allbusi.csv")



########



#XXX

# save objects in .RData file
save.image('industIMH.RData')

###UNUSED SCRIPT
FACTdat1 <- FACTMC3ftPER5a %>% separate_rows(Tokens, sep="安徽|安東|浙江|吉林|福建|黑龍江|合江|河南|河北|興安|湖南|湖北|熱河|甘肅|江西|江蘇|廣西|廣東|貴州|遼寧|遼北|嫩江|外蒙古|山西|山東|陝西|松江|四川|雲南|察哈爾|川邊|奉天|海南|遼東|遼西|蒙古|牡丹江|內蒙古|寧夏|平原|青海|盛京|綏遠|台灣|西康|新疆|西藏|直隸")
FACTdat2 <- FACTdat1 %>% separate_rows(Tokens, sep="縣")
# Separate by education marker
FACTdat3 <- FACTdat2 %>% separate_rows(Tokens, sep="畢業 於")
FACTdat4 <- FACTdat3 %>% separate_rows(Tokens, sep="畢業")
FACTdat5 <- FACTdat4 %>% separate_rows(Tokens, sep="肄業")
FACTdat6 <- FACTdat5 %>% separate_rows(Tokens, sep="肄 業")
FACTdat7 <- FACTdat6 %>% separate_rows(Tokens, sep=" ")
FACTdat7 <- FACTdat7 %>% mutate(Length = nchar(Tokens))
FACTdat8 <- FACTdat7 %>% filter(Length>1)
###END UNUSED SCRIPT
# Rename Tokens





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
imhnew_TM2 <- imhnew_TM2 %>% mutate(Tokens = str_remove_all(Tokens, "先生|電話|現任|曾任|歷任|中華民國|一覽|十二|姓名|民國|公曆|年|一|二|三|四|五|六|七|八|九|千"))
imhnew_TM2 <- imhnew_TM2 %>% mutate(Tokens = str_replace(Tokens, "丁悚&", "丁悚"))


# Save file
write_csv(imhnew_TM2, "imhnew_TM2.csv")


# The imhnew_TM2 file contains individuals that most likely appear only once
# I need to trim the invididuals so as to retain those with at least three degrees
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

# Weird expressions remain in the Name_ZhT column that need to be removed
# I will process each term separately to make the correction, then filter out from main file and merge with corrected file
library(stringi)
imhnew_TM2a臺灣省 <- imhnew_TM2a %>% filter(str_detect(Name_ZhT, "臺灣省"))
imhnew_TM2a臺灣省 <- imhnew_TM2a臺灣省 %>% mutate(NameTemp = stri_sub(Tokens, -3))
imhnew_TM2a臺灣省$NameTemp <- str_squish(imhnew_TM2a臺灣省$NameTemp) 
imhnew_TM2a臺灣省 <- imhnew_TM2a臺灣省 %>% select(-Name_ZhT)
imhnew_TM2a臺灣省 <- imhnew_TM2a臺灣省 %>% relocate(NameTemp, .after = Length)
imhnew_TM2a臺灣省 <- imhnew_TM2a臺灣省 %>% rename(Name_ZhT = NameTemp)
names(imhnew_TM2a臺灣省)[4] = "Name_ZhT"

imhnew_TM2a中華民 <- imhnew_TM2a %>% filter(str_detect(Name_ZhT, "中華民"))
imhnew_TM2a中華民 <- imhnew_TM2a中華民 %>% mutate(NameTemp = stri_sub(Tokens, -3))
imhnew_TM2a中華民$NameTemp <- str_squish(imhnew_TM2a中華民$NameTemp) 
imhnew_TM2a中華民 <- imhnew_TM2a中華民 %>% select(-Name_ZhT)
imhnew_TM2a中華民 <- imhnew_TM2a中華民 %>% relocate(NameTemp, .after = Length)
imhnew_TM2a中華民 <- imhnew_TM2a中華民 %>% rename(Name_ZhT = NameTemp)
names(imhnew_TM2a中華民)[4] = "Name_ZhT"

imhnew_TM2a行政院 <- imhnew_TM2a %>% filter(str_detect(Name_ZhT, "行政院"))
imhnew_TM2a行政院 <- imhnew_TM2a行政院 %>% mutate(NameTemp = stri_sub(Tokens, -3))
imhnew_TM2a行政院$NameTemp <- str_squish(imhnew_TM2a行政院$NameTemp) 
imhnew_TM2a行政院 <- imhnew_TM2a行政院 %>% select(-Name_ZhT)
imhnew_TM2a行政院 <- imhnew_TM2a行政院 %>% relocate(NameTemp, .after = Length)
imhnew_TM2a行政院 <- imhnew_TM2a行政院 %>% rename(Name_ZhT = NameTemp)
names(imhnew_TM2a行政院)[4] = "Name_ZhT"

imhnew_TM2a臺灣區 <- imhnew_TM2a %>% filter(str_detect(Name_ZhT, "臺灣區"))
imhnew_TM2a臺灣區 <- imhnew_TM2a臺灣區 %>% mutate(NameTemp = stri_sub(Tokens, -3))
imhnew_TM2a臺灣區$NameTemp <- str_squish(imhnew_TM2a臺灣區$NameTemp) 
imhnew_TM2a臺灣區 <- imhnew_TM2a臺灣區 %>% select(-Name_ZhT)
imhnew_TM2a臺灣區 <- imhnew_TM2a臺灣區 %>% relocate(NameTemp, .after = Length)
imhnew_TM2a臺灣區 <- imhnew_TM2a臺灣區 %>% rename(Name_ZhT = NameTemp)
names(imhnew_TM2a臺灣區)[4] = "Name_ZhT"

imhnew_TM2a附錄二 <- imhnew_TM2a %>% filter(str_detect(Name_ZhT, "附錄二"))
imhnew_TM2a附錄二 <- imhnew_TM2a附錄二 %>% mutate(Tokens = str_replace(Tokens, "附錄二", ""))
imhnew_TM2a附錄二 <- imhnew_TM2a附錄二 %>% mutate(Tokens = str_replace(Tokens, "名人", ""))
imhnew_TM2a附錄二 <- imhnew_TM2a附錄二 %>% mutate(Tokens = str_replace(Tokens, "附錄 二", ""))
imhnew_TM2a附錄二 <- imhnew_TM2a附錄二 %>% mutate(Tokens = str_replace(Tokens, "     ", ""))
imhnew_TM2a附錄二 <- imhnew_TM2a附錄二 %>% mutate(NameTemp = stri_sub(Tokens, 1, 3))
imhnew_TM2a附錄二$NameTemp <- str_squish(imhnew_TM2a附錄二$NameTemp) 
imhnew_TM2a附錄二 <- imhnew_TM2a附錄二 %>% select(-Name_ZhT)
imhnew_TM2a附錄二 <- imhnew_TM2a附錄二 %>% relocate(NameTemp, .after = Length)
imhnew_TM2a附錄二 <- imhnew_TM2a附錄二 %>% rename(Name_ZhT = NameTemp)
names(imhnew_TM2a附錄二)[4] = "Name_ZhT"

# Bind all files
imhnew_TM2aCorr <- bind_rows(imhnew_TM2a臺灣省, imhnew_TM2a中華民, imhnew_TM2a行政院, imhnew_TM2a臺灣區, imhnew_TM2a附錄二)

# Filter our the rows with the wrong names
imhnew_TM2atmp <- imhnew_TM2a %>% filter(!str_detect(Name_ZhT, "臺灣省|附錄二|臺灣區|行政院|中華民|臺灣省"))
# Bind files to reconstitute imhnew_TM2a
imhnew_TM2a <- bind_rows(imhnew_TM2atmp, imhnew_TM2aCorr)

# Remove all the names from Name_ZhT from Tokens
imhnew_TM2anonme <- imhnew_TM2a %>% mutate(Tokens = str_remove(Tokens, Name_ZhT))
# Remove other stop words
imhnew_TM2anonme <- imhnew_TM2anonme %>% mutate(Tokens = str_remove_all(Tokens, "民國|公曆|年|一|二|三|四|五|六|七|八|九|千|十|歲|生 "))
# correct one name
imhnew_TM2anonme <- imhnew_TM2anonme %>% mutate(Tokens = str_replace(Tokens, "丁悚&", "丁悚"))
# Remove bank spaces
imhnew_TM2anonme$Tokens <- str_squish(imhnew_TM2anonme$Tokens) 
# Remove again all the names from Name_ZhT from Tokens
imhnew_TM2anonme <- imhnew_TM2anonme %>% mutate(Tokens = str_remove(Tokens, Name_ZhT))


# At the end of the process, I rename imhnew_TM2anonme as imhnew_TM2a
imhnew_TM2a <- imhnew_TM2anonme
#CCC


imhnew_TM2apers <- imhnew_TM2a %>% group_by(Name_ZhT) %>% count()
# 5,167 individuals



## Integration of the SK7 and institIMH node and edge lists
# If I want to reconstitute the whole network of industrialists and institutions
# I need to combine the data in institIMH_Node and  institIMH_Edgee and the data in Industrialists_Sk7_Data
# This will include the industrialists and all the institutions that they were related to
# As well as all the individuals that were also associated with the same institutions
# The point of searching from institutions in IMH was to uncover links that could not be found from the search for industrialists


# Merging of the two nodes and edges files
# Preparation of files
# Add coding to SK7_Node
# Select relevant columns in the Institution_Coding
Institution_Coding_join <- Institution_Coding %>% select(ID, CodOrg, CodOrg2)
# Add institution codes
SK7_Node <- left_join(SK7_Node, Institution_Coding_join)
# Add industrialists code
SK7_Node <- left_join(SK7_Node, Industrialists_384_code)
# Remove the node with English names (will try later to find their Chinese equivalent)
SK7_NodeZh <- SK7_Node %>% filter(str_detect(ID, "[[\\p{Han}]]"))
SK7_EdgeZh <- SK7_Edge %>% filter(str_detect(Institution, "[[\\p{Han}]]"))

# Correction of some names
SK7_NodeZh <- SK7_NodeZh %>% mutate(ID = str_replace(ID, "俞恩培", "俞恩培"))
SK7_NodeZh <- SK7_NodeZh %>% mutate(ID = str_replace(ID, "余樨敬", "余穉敬"))
SK7_NodeZh <- SK7_NodeZh %>% mutate(ID = str_replace(ID, "王啟宇", "王啓宇"))
SK7_NodeZh <- SK7_NodeZh %>% mutate(ID = str_replace(ID, "錢新之", "錢永銘"))
SK7_NodeZh <- SK7_NodeZh %>% mutate(ID = str_replace(ID, "南洋兄弟煙草公司", "南洋兄弟烟草公司"))
SK7_NodeZh <- SK7_NodeZh %>% mutate(ID = str_replace(ID, "國產中華國產廠商聯合會", "中華國產廠商聯合會"))
SK7_NodeZh <- SK7_NodeZh %>% mutate(ID = str_replace(ID, "藥廠業同業公會", "製藥工業同業公會"))
SK7_NodeZh <- SK7_NodeZh %>% mutate(ID = str_replace(ID, "大來上海商業儲蓄銀行", "大來上海商業儲蓄銀行"))
SK7_NodeZh <- SK7_NodeZh %>% mutate(ID = str_replace(ID, "淸華大學", "清華大學"))
SK7_EdgeZh <- SK7_EdgeZh %>% mutate(Name_ZhT = str_replace(Name_ZhT, "俞恩培", "俞恩培"))
SK7_EdgeZh <- SK7_EdgeZh %>% mutate(Name_ZhT = str_replace(Name_ZhT, "余樨敬", "余穉敬"))
SK7_EdgeZh <- SK7_EdgeZh %>% mutate(Name_ZhT = str_replace(Name_ZhT, "王啟宇", "王啓宇"))
SK7_EdgeZh <- SK7_EdgeZh %>% mutate(Name_ZhT = str_replace(Name_ZhT, "錢新之", "錢永銘"))
SK7_EdgeZh <- SK7_EdgeZh %>% mutate(Institution = str_replace(Institution, "南洋兄弟煙草公司", "南洋兄弟烟草公司"))
SK7_EdgeZh <- SK7_EdgeZh %>% mutate(Institution = str_replace(Institution, "國產中華國產廠商聯合會", "中華國產廠商聯合會"))
SK7_EdgeZh <- SK7_EdgeZh %>% mutate(Institution = str_replace(Institution, "藥廠業同業公會", "製藥工業同業公會"))
SK7_EdgeZh <- SK7_EdgeZh %>% mutate(Institution = str_replace(Institution, "大來上海商業儲蓄銀行", "大來上海商業儲蓄銀行"))
SK7_EdgeZh <- SK7_EdgeZh %>% mutate(Institution = str_replace(Institution, "淸華大學", "清華大學"))



# Merging of the two nodes and edges files
Node47all <- bind_rows(institIMH_Node, SK7_NodeZh)
Node47all <- unique(Node47all)
Edge47all <- bind_rows(institIMH_Edge, SK7_EdgeZh)
Edge47all <- unique(Edge47all)
# Node47all has 5,582 nodes --> after manual cleaning 5,552
# Edge47all has 8,387 pairs --> after manual cleaning 8,139
# Using SK7 reintroduced errors due to name variants
# Had to go through manual cleaning (see IMHnew_Corr.xlsx for list of corrections)

# Save files
write_csv(Node47all, "Node47all.csv")
write_csv(Edge47all, "Edge47all.csv")

FACT_CodOrg3_LIst <- FACT_CodOrg3_LIst %>% rename(ID = Name_ZhT)
Node47allJ <- left_join(Node47all, FACT_CodOrg3_LIst)
Node47all <- Node47allJ %>% select(-CodeOrg4)
Node47all <- unique(Node47all)

FACTbusi2Attrib <- FACTbusi2Attrib %>% rename(ID = Name_ZhT)
Node47allbio <- left_join(Node47all, FACTbusi2Attrib)
# I add Institution and Positions
Node47allbio <- Node47allbio %>% rename(Name_ZhT = ID)
Node47allbio2 <- left_join(Node47allbio, FACTall_Position)
Node47allbio2 <- unique(Node47allbio2)

write_csv(Node47allbio2, "Node47allbio2.csv")


IMHFactTmp <- left_join(IMHFactTmp, Edge47all) 
write_csv(IMHFactTmp, "IMHFactTmp.csv")

Industrialists_384_code <- Industrialists_384_code %>% rename(CodOrg4 = CodeOrg3)
Industrialists_384_code <- Industrialists_384_code %>% rename(ID = Name_ZhT)
Node47allbusi <- left_join(Node47allbusi, Industrialists_384_code)
write_csv(Node47allbusi, "Node47allbusi.csv")

# ZZZ

####### NOT IN USE

# NETWORK ANALYSIS (WHOLE FILE) for the IMH data
# I want to produce a node list and an edge list
# Edge list
instEdge <-  instit_dft2a %>% select(Name_Zh, Institution)
# Remove NAs and odd names
instEdge <- instEdge %>% filter(!str_detect(Institution, "NA"))
instEdge <- unique(instEdge) 
# Save results file
write.csv(instEdge, "instEdge.csv") # manual editing
# Node list
instNode1 <-  instit_dft2a %>% select(Name_Zh, CodOrg, CodOrg2)
instNode2 <-  instit_dft2a %>% select(Institution, CodOrg, CodOrg2)
instNode2 <-  instNode2 %>% rename(Node = Institution)
instNode1 <-  instNode1 %>% rename(Node = Name_Zh)

instNode <- bind_rows(instNode1, instNode2)
# Save results file
write.csv(instNode, "instNode.csv") # manual editing

# instNode and instEdge are renamed IMHinstNode and IMHinstEdge in the Ind_IMH_1947 folder
# IMHinstNode (12,836) and IMHinstEdge (22,898) contain all the mentions of persons and institutions in the IMH collection


#######
# Script on the FACT data extracted from the IMH-SB join file
# Problem: if I select the FACT code, the data contains only the individuals with the FACT code
# Purpose: reconnect these individuals to the whole array of institutions and other individuals they were involved with
# Step 1: do a join between List_Name_FACT and the SBIMH_Samp_Edge file
# Objective: produce a file that contains these individuals and their connections to institutions
# Step 2: extract this list of institutions and join with the SBIMH_Samp_Edge
# Objective: produce a file that contains all the inviduals connected to these institutions
# Problem: The list of individuals obtained with the institutions will include duplicates of the 249 industrialists
# Step 3: Remove all the duplicates
# Step 4: select all the institutions with the FACT code
# Objective: select strictly all and only all the individuals connected to the institutions coded as FACT
# Step 5: merge the two lists to create the edge list for all the individuals connected to either individuals or institutuons coded as FACT, or both
# Step 6 : remove duplicates
# Step 7: create a node list from the edge list

# Upload FACT name list: this list includes the 249 individuals who owned or managed a factory
library(readr)
List_Name_FACT <- read_csv("List_Name_FACT.csv")
List_Name_FACT <- List_Name_FACT %>% rename(CodOrg3 = CorOrg2)
List_Name_FACT2 <- List_Name_FACT %>% rename(Name_Zh = ID)
# Upload SBIMH_Samp_Edge
SBIMH_Samp_Edge <- read_delim("SBIMH_Samp_Edge.csv",
delim = ";", escape_double = FALSE, trim_ws = TRUE)

SBIMH_Samp_Edge <- SBIMH_Samp_Edge %>% select(Name_Zh, Institution22, Source)
# Upload SBIMH_Samp_Edge
SBIMH_Samp_Edge <- SBIMH_Samp_Edge %>% rename(Institution = Institution22)

# Step 1: join FACT name list and SBIMH_Samp_Edge
factPer <- inner_join(List_Name_FACT2, SBIMH_Samp_Edge)
factPer <- unique(factPer)

# This produces an edge list of 1,976 edges between the 249 industrialists and the whole list of institutions in the general edge list (all individuals, all institutions)
write_csv(factPer, "factPer.csv")

factPer2 <- factPer %>% select(Name_Zh, Institution, Source)
write_csv(factPer2, "factPer2.csv")

# I select the Institution column in factPer
factOrg <- factPer2 %>% select(Institution)
factOrg <- unique(factOrg)
# This produces an edge list of 1,429 institution that I use to find all the connected persons in SBIMH_Samp_Edge
write_csv(factOrg, "factOrg.csv")

factOrg2 <- left_join(factOrg, SBIMH_Samp_Edge, by = "Institution")
factOrg2 <- unique(factOrg2)
factOrg2 <- factOrg2 %>% select(Name_Zh, Institution, Source)
# This produces an edge list of 12,605 edges between the institutions and individuals (including the individuals coded FACT)
write_csv(factOrg2, "factOrg2.csv")

# I merge factPer2 and factOrg2 and I remove the duplicates
IndSolo1 <- bind_rows(factPer2, factOrg2)
IndSolo1 <- unique(IndSolo1)
# This produces an edge list of 12,447 edges between the institutions and individuals
write_csv(IndSolo1, "IndSolo1.csv")

# Step 4: I want to do the same with the institutions coded FACT
# Upload SBIMH_Samp_Node
SBIMH_Samp_Node <- read_delim("SBIMH_Samp_Node.csv",
delim = ";", escape_double = FALSE, trim_ws = TRUE)
SBIMH_Samp_Node <- SBIMH_Samp_Node  %>% select(ID25, Type, CodOrg, CodOrg2, Source)
SBIMH_Samp_Node <- SBIMH_Samp_Node %>% rename(ID = ID25)

# I select the FACT code for institutions
factNode <- SBIMH_Samp_Node %>%  filter(str_detect(CodOrg2, "FACT"))
# I obtain a list of 526 institutions coded FACT
write_csv(factNode, "factNode.csv")

# I join factNode and SBIMH_Samp_Edge
factNode2 <- factNode %>% rename(Institution = ID)
factNode2 <- left_join(factNode2, SBIMH_Samp_Edge, by = "Institution")
factNode2 <- unique(factNode2)
write_csv(factNode2, "factNode2.csv")


# I need to retain only the ID.x column to get the names of persons linked to institutions
factNode3 <- factNode2 %>% select(Name_Zh, Institution, Type, CodOrg, CodOrg2, Source.x)
factNode3 <- factNode3 %>% rename(Source = Source.x)
factNode3 <- factNode3 %>% rename(Name_Zh = ID)
factNode3 <- factNode3 %>% rename(Type = Institution)
write_csv(factNode3, "factNode3.csv")

# Merge  factNode3 with IndSolo1
factNode4 <- factNode3 %>% select(Name_Zh, Institution, Source)
IndSolo2 <- bind_rows(factNode4, IndSolo1)
IndSolo2 <- unique(IndSolo2)
write_csv(IndSolo2, "IndSolo2.csv")

# I need to restore the coding for Institution and Persons
IndSolo3 <- left_join(IndSolo2, List_Name_FACT2)
IndSolo3 <- unique(IndSolo3)
write_csv(IndSolo3, "IndSolo3.csv")

# I rename the ID column in Institution_Coding
Institution_Coding <- Institution_Coding %>% rename(Institution = ID)
Institution_Coding <- Institution_Coding %>% select(Institution, Type, CodOrg, CodOrg2)

# I add the coding
IndSolo4 <- left_join(IndSolo3, Institution_Coding)

# There main problems of matching (no matching between code and institution) and name variants
# I chose to create a separate file with these cases
# First I filter out the rows with NAs in Name_Zh
IndSolo4 <- IndSolo4 %>% filter(!is.na(Name_Zh))
IndSolo4 <- IndSolo4 %>%
  filter(!str_detect(Institution, "蔣介石"))
write_csv(IndSolo4, "IndSolo4.csv")
 
# I filter the rows with empty CodOrg value
IndErrors <- IndSolo4 %>% filter(is.na(CodOrg))

# I corrected manually the names of institutions and added the codes
# Upload file
IndErrors_ed <- read_delim("IndErrors_ed.csv",
delim = ";", escape_double = FALSE, trim_ws = TRUE)

# I eliminate the rows with empty codes in CodOrg from the main file
IndSolo5 <- IndSolo4 %>% filter(!is.na(CodOrg))

# I merge IndustrialistsN_Edge and IndErrors_Ed to create the finale edge file

IndSolo6 <- bind_rows(IndSolo5, IndErrors_ed)
IndSolo6 <- unique(IndSolo6)
write_csv(IndSolo6, "IndSolo6.csv")

# IndSolo6 is my final file for "Industrialists only" with 13,684 edges, but only 12,950 after removing duplicates in Excel (duplicares remained due to the Source column)

# I prepare the node file
Indust_Node1 <- IndSolo6 %>% select(Institution, Type, CodOrg, CodOrg2, Source)
library(tibble)
Indust_Node1 <- Indust_Node1 %>%
  add_column(CodOrg3 = NA, .after="CodOrg2")
Indust_Node2 <- IndSolo6 %>% select(Name_Zh, Type, CodOrg, CodOrg2, CodOrg3, Source)
Indust_Node1 <- Indust_Node1 %>% rename(ID = Institution)
#replace missing values with 'PER' in Type column
Indust_Node1$Type <- Indust_Node1$Type %>% replace_na('ORG')
Indust_Node2 <- Indust_Node2 %>% rename(ID = Name_Zh)
#replace missing values with 'PER' in Type column
Indust_Node2$Type <- Indust_Node2$Type %>% replace_na('PER')
Indust_Node2$Type <- str_replace(Indust_Node2$Type, "ORG", "PER")
Indust_Node <- bind_rows(Indust_Node1, Indust_Node2)
Indust_Node <- unique(Indust_Node)
write_csv(Indust_Node, "Indust_Node.csv")

# Indust_Node is my final file for "Industrialists only" with 13,190 rows, but after removing duplicates manually 7,692 nodes (1,472 ORG and 6,220 PER)

# I rename both files
Industrialists_Edges <- IndSolo6
Industrialists_Nodes <- Indust_Node
write_csv(Industrialists_Edges, "Industrialists_Edges.csv")
write_csv(Industrialists_Nodes, "Industrialists_Nodes.csv")





---------------------
#### List of supplementary industrialists (names not found in the initial manual search)
# This section of the script deal only with individuals
# It is not related to the search done about Institutions above.
# Create vector
  
ListSupt <- unlist(Listsup)
ListSupt_vec <- paste0("(", paste(Listsup, sep = "", collapse = "|"), ")$")

# Search the terms in IMH-zh, using the function search_documents() : 

# 1 - Create empty dataframe as a container for the DFs that each individual search will create
ListSupt_df <- data.frame()

# 2 - Launch search
for (name in ListSupt) {
  print(name)
  term <-paste0('"', name, '"') 
  
# 3 - Save all results to individual data frames for each name
  df4 <- histtext::search_documents(term, "imh-zh")
  df4 <- df4 %>% mutate(name = term) # add term to keep track
  
# 4 - collect each individual dataframe in one giant dataframe
  ListSupt_df <- rbind(ListSupt_df, df4)
  
}

# Clean the name column
ListSupt_df <- ListSupt_df %>% mutate(name = str_remove_all(name, "\""))

# Save results file
write_csv(ListSupt_df, "ListSupt_df.csv")


# We retrieve the full text for each term using the function get_documents()
ListSupt_ftx <- histtext::get_documents(ListSupt_df, "imh-zh")

# Save results file
write_csv(ListSupt_ftx, "ListSupt_ftx.csv")


# Rename DocID column to Id in the full text files to enable join by Id
ListSupt_ftx <- ListSupt_ftx %>% rename(Id = DocID)

# We perform NER (Name Entity Recognition) to extract the name of persons, organizations, and places related to the two searched terms
ListSupt_ner <- histtext::ner_on_corpus(ListSupt_ftx, "imh-zh") 

# creation of a new Type2 column through an extraction of the type name
ListSupt_ner <- ListSupt_ner %>% mutate(Type2 = str_extract(Type, "GPE|PER|ORG|LOC"))

# Save results file
write_csv(ListSupt_ner, "ListSupt_ner.csv")

# I count the results by type of entity
ListSupt_ner <- ListSupt_ner %>% 
  group_by(Type2) %>% 
  count() %>% View

# I count the number of unique entities, without duplicates
ListSupt_ner_uniq <- ListSupt_ner %>% 
  distinct(Type2, Text) %>% 
  group_by(Type2) %>% 
  count() %>% rename(nuq = "n")

# I split up the information in the Text column to prepare data extraction

ListSupt_dt <- ListSupt_ftx %>% separate_rows(Text, sep="　|。|、|·| |，| 民國|歲|人|號")
# Save results file
write_csv(ListSupt_dt, "ListSupt_dt.csv")
# The extracted data was curated and integrated into the Industrialists_Sk7 file




instit_dft2at <- instit_dft2a %>% rename(Actor = Name_Zh)
factInststest <- left_join(instit_dft2at, List_Name_FACT)
factInststest2 <- factInststest %>% select(Actor, CodeOrg3)
factInststest3 <- factInststest2 %>% filter(!is.na(CodeOrg3))
factInststest3 <- unique(factInststest3)


#####################

#New search functions
huanqiutest <- histtext::search_documents_ex("人", "imh-zh", filter_query = list(book = "環球中國名人傳略"))

histtext::list_filter_fields("imh-zh")

histtext::list_possible_filters("imh-zh", "book")

