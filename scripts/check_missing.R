library(tidyverse); library(histtext)
setwd("~/Documents/R-Studio/Manufacturers")
decades <- c("1870s","1880s","1890s","1900s","1910s","1920s","1930s","1940s")

missing <- map(decades, function(p) {
  lst <- read_csv(file.path("output", p, "manuf_list.csv"), col_types = cols(.default = "c"))
  ft  <- read_csv(file.path("output", p, "manuf_ft.csv"), col_types = cols(.default = "c"),
                  col_select = DocId)
  anti_join(lst, ft, by = "DocId") %>% mutate(Period = p, .before = 1)
}) %>% list_rbind()

count(missing, Period)                      # which decades they come from
write_excel_csv(missing, "output/missing_texts.csv")

retry <- histtext::get_documents(select(missing, DocId), "shunpao-revised")
sum(!is.na(retry$Text) & retry$Text != "") # how many now have text