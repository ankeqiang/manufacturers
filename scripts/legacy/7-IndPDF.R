# Processing Wong Siu-lun's book


library(enpchina)
library(dplyr)
library(lubridate)
library(stringr)
library(readr)
library(tidyr)


Wong <- Wong_Emigrant_Glossary

Wong <- Wong %>% extract(NAME, c("NameZh"), "(\\p{Han}+)", remove=FALSE) %>%
  mutate (NameTrans = str_remove_all(NAME, NameZh))

# Save results fine
write.csv(Wong, "Wong.csv")
