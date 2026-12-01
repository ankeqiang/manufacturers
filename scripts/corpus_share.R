# corpus_share.R
#
# Purpose: measure the weight of the industrial corpus within the Shenbao, by year
#          and by decade, as a share of the newspaper's total text.
#          The daily statistics give characters per day, not articles, so the share
#          is computed on characters: characters of the corpus articles divided by
#          all characters printed (OCR'd) in the Shenbao that year.
#
# Inputs:  Shunpao_Char_Count_By_Day.csv (columns Date, Character Count, Word Count)
#          output/<decade>/manuf_ft.csv from Manufacturers_revised.R
# Outputs: output/corpus_share_by_year.csv and output/corpus_share_by_decade.csv
#          Columns:
#            Articles, Articles_confirmed   articles with text (all / A_confirmed only)
#            Corpus_chars                   characters of those articles, whitespace removed
#            Shenbao_chars, Shenbao_days    totals from the daily statistics
#            Share_chars_pct                Corpus_chars / Shenbao_chars x 100 (confirmed articles)
#            Articles_per_M_chars           confirmed articles per million Shenbao characters
#
# Usage:   run from the working folder (the one holding output/):
#            Rscript corpus_share.R
#          or source("corpus_share.R") after setwd() to that folder.

library(tidyverse)

daily_file <- "Shunpao_Char_Count_By_Day.csv"
decades <- c("1870s", "1880s", "1890s", "1900s", "1910s", "1920s", "1930s", "1940s")

# ---- Shenbao totals per year ------------------------------------------------
daily <- read_csv(daily_file, col_types = cols(Date = col_date(), .default = col_double()))
shenbao_year <- daily %>%
  transmute(Year = year(Date), chars = `Character Count`) %>%
  group_by(Year) %>%
  summarise(Shenbao_days = n(), Shenbao_chars = sum(chars), .groups = "drop")

# ---- Corpus totals per year (read one decade at a time: the files are large) ----
corpus_year <- map(decades, function(p) {
  f <- file.path("output", p, "manuf_ft.csv")
  if (!file.exists(f)) return(NULL)
  message("Reading ", f)
  read_csv(f, col_types = cols(.default = "c"),
           col_select = c(DocId, Date, Text, A_confirmed)) %>%
    mutate(Year = year(ymd(Date, quiet = TRUE)),
           chars = nchar(str_remove_all(coalesce(Text, ""), "\\s+")),
           conf = A_confirmed == "TRUE") %>%
    group_by(Year) %>%
    summarise(Articles = n(),
              Articles_confirmed = sum(conf, na.rm = TRUE),
              Corpus_chars_all = sum(chars),
              Corpus_chars = sum(chars[conf %in% TRUE]),
              .groups = "drop")
}) %>% list_rbind()

if (any(is.na(corpus_year$Year))) warning("Some corpus articles have no readable date.")

add_shares <- function(df) {
  df %>% mutate(
    Share_chars_pct = round(Corpus_chars / Shenbao_chars * 100, 2),
    Articles_per_M_chars = round(Articles_confirmed / Shenbao_chars * 1e6, 1)
  )
}

by_year <- full_join(corpus_year, shenbao_year, by = "Year") %>%
  filter(!is.na(Year)) %>%
  mutate(across(c(Articles, Articles_confirmed, Corpus_chars_all, Corpus_chars), ~ coalesce(.x, 0))) %>%
  arrange(Year) %>%
  add_shares()

by_decade <- by_year %>%
  mutate(Decade = paste0(Year %/% 10 * 10, "s")) %>%
  group_by(Decade) %>%
  summarise(across(c(Articles, Articles_confirmed, Corpus_chars_all, Corpus_chars,
                     Shenbao_days, Shenbao_chars), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
  add_shares()

# Years in one source but not the other (gaps in the daily statistics or in the corpus)
gaps <- by_year %>% filter(is.na(Shenbao_chars) | Shenbao_chars == 0 | Articles == 0)
if (nrow(gaps) > 0) message("Years missing from one of the two sources: ", paste(gaps$Year, collapse = ", "))

write_excel_csv(by_year, "output/corpus_share_by_year.csv")
write_excel_csv(by_decade, "output/corpus_share_by_decade.csv")
print(select(by_decade, Decade, Articles_confirmed, Corpus_chars, Shenbao_chars,
             Share_chars_pct, Articles_per_M_chars))
message("Written: output/corpus_share_by_year.csv, output/corpus_share_by_decade.csv")
