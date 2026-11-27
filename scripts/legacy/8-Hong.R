# Extraction of data from the Hong List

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
Hong3 <- read_delim("Hong3.csv", ";", escape_double = FALSE,
col_types = cols(X9 = col_skip(), X10 = col_skip(),
X11 = col_skip()), trim_ws = TRUE)

# Select the distinct name of companies
Hong3U <- Hong3 %>% distinct(Name_ZhT) %>% group_by(Name_ZhT)
# 9948 names (vs. 18885 entries)

# How to keep only one mention of each company with its earliest and latest mention in the HL
# Rename Year columns
Hong3 <- Hong3 %>% rename(Year_start = Start_Year)
Hong3 <- Hong3 %>% rename(Year_end = End_Year)

# Save results file
write_csv(Hong3, "Hong3.csv")

Hong4 <- Hong3 %>%
  pivot_longer(
    cols = starts_with("Year"),
    names_to = "start_end",
    names_prefix = "Year",
    values_to = "year") %>%
  mutate(start_end = str_remove_all(start_end,"_"))

Hong4<- Hong4 %>%
  group_by(Name_Eng, Name_ZhT) %>%
  summarise(start = min(year), end = max(year))

# Save results file
write_csv(Hong4, "Hong4.csv")

# I obtain a list in which there are duplicates
# These duplicates are created by minor variations in the name of the company
# Requires manual cleaning in Excel (on-going: Hong4_Ed)


# Select Japanese institutions based on 日本
Hong4UJapan <- Hong4 %>% filter(str_detect(Name_ZhT, "日本"))

# Select Textile industry by terms
Hong4UTex1 <- Hong3U %>% filter(str_detect(Name_ZhT, "絹絲"))
Hong4UTex2 <- Hong3U %>% filter(str_detect(Name_ZhT, "紡織"))
Hong4UTex3 <- Hong3U %>% filter(str_detect(Name_ZhT, "紗布"))
Hong4UTex4 <- Hong3U %>% filter(str_detect(Name_ZhT, "紗"))
Hong4UTex5 <- Hong3U %>% filter(str_detect(Name_ZhT, "棉"))
Hong4UTex6 <- Hong3U %>% filter(str_detect(Name_ZhT, "紡"))
Hong4UTex7 <- Hong3U %>% filter(str_detect(Name_ZhT, "布"))
Hong4UTex8 <- Hong3U %>% filter(str_detect(Name_ZhT, "毛"))
# Create join file and remove duplicates
Hong4Tex <- bind_rows(Hong4UTex1, Hong4UTex2, Hong4UTex3, Hong4UTex4, Hong4UTex5, Hong4UTex6, Hong4UTex7, Hong4UTex8)
Hong4Tex <- unique(Hong4Tex)
# Remove wrong entries
Hong4Tex <- Hong4Tex %>% filter(!str_detect(Name_ZhT, "行|號|布道|處|布盧特"))
Hong4Tex <- Hong4Tex %>% filter(!str_detect(Name_ZhT, "局|同業|醫生|委員會|絹絲部|毛達林"))
Hong4Tex <- Hong4Tex %>% filter(nchar(Name_ZhT) > 2) 
# Save results file
write_csv(Hong4Tex, "Hong4Tex.csv")





