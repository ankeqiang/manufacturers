# fix_A_confirmed.R
#
# Purpose: recompute the A_confirmed column in the results of an earlier run of
#          Manufacturers_revised.R, without searching or downloading again.
#          The earlier check missed variant characters (工塲 for 工場, 紗厰 for 紗廠,
#          機噐 for 機器 ...) and terms that appear only in the title.
#
# Inputs:  manufterms_tiered.csv and output/<decade>/manuf_ft.csv (same folder as
#          Manufacturers_revised.R)
# Outputs: overwrites the A_confirmed column in output/<decade>/manuf_ft.csv,
#          output/<decade>/manuf_nerPER.csv and output/ALL_manuf_nerPER.csv;
#          writes output/A_unconfirmed.csv (the documents still unconfirmed, for checking).
#          Drops documents with no text from output/<decade>/manuf_list.csv and
#          manuf_hits.csv, records them in output/<decade>/no_text_documents.csv and
#          output/ALL_no_text_documents.csv, and rebuilds output/hits_by_term_decade.csv
#          and output/ALL_manuf_list.csv from the documents that have text.
#          The first time, the previous hits_by_term_decade.csv is kept as
#          hits_by_term_decade_incl_no_text.csv.
#          Safe to run several times.
#
# Usage:   setwd("~/Documents/R-Studio/Manufacturers"); source("fix_A_confirmed.R")
#          or, in Terminal:  Rscript fix_A_confirmed.R

library(tidyverse)

terms_file <- "manufterms_tiered.csv"
decades <- c("1870s", "1880s", "1890s", "1900s", "1910s", "1920s", "1930s", "1940s")

# Keep these two lists identical to the ones in Manufacturers_revised.R
false_matches <- list(
  "業主"   = c("營業主任"),
  "工業會" = c("工業會議")
)
variant_map <- c(
  "厰" = "廠", "厂" = "廠", "塲" = "場", "场" = "場", "噐" = "器",
  "麫" = "麵", "麺" = "麵", "面粉" = "麵粉", "縂" = "總", "揔" = "總",
  "剏" = "創", "刱" = "創", "纱" = "紗", "丝" = "絲", "纸" = "紙",
  "制造" = "製造", "设" = "設", "机" = "機",
  "恊" = "協", "麪" = "麵", "缫" = "繅", "帋" = "紙"
)

detect_term <- function(text, term) {
  for (fm in false_matches[[term]]) text <- str_remove_all(text, fixed(fm))
  str_detect(text, fixed(term))
}
normalise <- function(x) {
  x %>% coalesce("") %>% str_remove_all("\\s+") %>% str_replace_all(fixed(variant_map))
}

terms_A <- read_csv(terms_file, col_types = cols(.default = "c")) %>%
  mutate(Term = str_squish(Term), Tier = str_to_upper(str_squish(Tier))) %>%
  filter(Tier == "A") %>% pull(Term) %>% unique()

unconfirmed <- list()
for (p in decades) {
  f_ft <- file.path("output", p, "manuf_ft.csv")
  if (!file.exists(f_ft)) next
  ft <- read_csv(f_ft, col_types = cols(.default = "c"))

  # -- Drop documents with no text from the document and hit lists
  f_list <- file.path("output", p, "manuf_list.csv")
  f_hits <- file.path("output", p, "manuf_hits.csv")
  f_none <- file.path("output", p, "no_text_documents.csv")
  if (file.exists(f_list)) {
    lst <- read_csv(f_list, col_types = cols(.default = "c"))
    none <- filter(lst, !DocId %in% ft$DocId)
    if (file.exists(f_none)) {
      none <- bind_rows(read_csv(f_none, col_types = cols(.default = "c")), none) %>% distinct(DocId, .keep_all = TRUE)
    }
    write_excel_csv(none, f_none)
    write_excel_csv(filter(lst, DocId %in% ft$DocId), f_list)
    message(p, ": ", nrow(none), " documents with no text recorded and dropped from the lists")
  }
  if (file.exists(f_hits)) {
    read_csv(f_hits, col_types = cols(.default = "c")) %>%
      filter(DocId %in% ft$DocId) %>%
      write_excel_csv(f_hits)
  }

  before <- sum(ft$A_confirmed == "FALSE", na.rm = TRUE)

  title_text <- paste(normalise(ft$Title), normalise(ft$Text))
  ft$A_confirmed <- map(terms_A, ~ detect_term(title_text, .x)) %>% reduce(`|`)
  write_excel_csv(ft, f_ft)
  message(p, ": A_confirmed = FALSE ", before, " -> ", sum(!ft$A_confirmed))

  unconfirmed[[p]] <- ft %>% filter(!A_confirmed) %>%
    transmute(Period = p, DocId, Date, Title, Terms, Count, Text)

  f_per <- file.path("output", p, "manuf_nerPER.csv")
  if (file.exists(f_per)) {
    read_csv(f_per, col_types = cols(.default = "c")) %>%
      select(-any_of("A_confirmed")) %>%
      left_join(select(ft, DocId, A_confirmed), by = "DocId") %>%
      write_excel_csv(f_per)
  }
}

write_excel_csv(list_rbind(unconfirmed), "output/A_unconfirmed.csv")

# Rebuild the combined files
combine <- function(file) {
  paths <- file.path("output", decades, file)
  paths <- paths[file.exists(paths)]
  if (length(paths) == 0) return(NULL)
  map(paths, ~ read_csv(.x, col_types = cols(.default = "c")) %>%
        mutate(Period = basename(dirname(.x)), .before = 1)) %>%
    list_rbind()
}
for (f in c("manuf_nerPER.csv", "manuf_list.csv", "no_text_documents.csv")) {
  combined <- combine(f)
  if (!is.null(combined)) write_excel_csv(combined, file.path("output", paste0("ALL_", f)))
}

old_counts <- "output/hits_by_term_decade.csv"
kept_counts <- "output/hits_by_term_decade_incl_no_text.csv"
if (file.exists(old_counts) && !file.exists(kept_counts)) invisible(file.copy(old_counts, kept_counts))
all_hits <- combine("manuf_hits.csv")
if (!is.null(all_hits)) {
  all_hits %>%
    count(Term, Period) %>%
    pivot_wider(names_from = Period, values_from = n, values_fill = 0) %>%
    mutate(Total = rowSums(across(where(is.numeric)))) %>%
    arrange(desc(Total)) %>%
    write_excel_csv(old_counts)
}
message("Done. Documents still unconfirmed are listed in output/A_unconfirmed.csv")
