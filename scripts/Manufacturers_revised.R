# Manufacturers_revised.R
#
# Purpose: retrieve Shenbao articles about industrial establishments and the
#          people connected with them, fetch their full text, record which
#          context terms they contain, and extract the persons they mention.
#          The work is done DECADE BY DECADE, and the slow steps in small chunks,
#          so that a crash or interruption loses very little.
#
# Inputs:  manufterms_tiered.csv : columns Term, Code, Field, Tier, Tier_note.
#            Tier A = searched in the Shenbao (defines the corpus)
#            Tier B = not searched; only detected in the texts retrieved by tier A
#            Tier C = not used
#          Terms in TRADITIONAL characters (the Shenbao is in traditional script).
#
# Outputs: output/<decade>/   one folder per decade, containing:
#            manuf_hits.csv          one row per (tier A term, document) hit
#            manuf_list.csv          one row per document, with the tier A terms it matched
#            manuf_ft.csv            full texts, one TRUE/FALSE column per tier B term
#                                    (B_<term>), a B_terms summary and an A_confirmed check
#            manuf_tierB_summary.csv number of documents containing each tier B term
#            manuf_ner_all.csv       all entities (PERSON, ORG, GPE, ...) with positions
#            manuf_nerPER.csv        distinct persons per document, with the matched terms
#          output/ (all decades combined, rebuilt at the end of every run):
#            hits_by_term_decade.csv number of hits per tier A term and decade
#            ALL_manuf_list.csv, ALL_manuf_nerPER.csv, ALL_manuf_ner_all.csv,
#            ALL_manuf_tierB_summary.csv
#            (full texts are NOT combined: the file would be too large; use the
#             per-decade manuf_ft.csv files)
#          checkpoints/<decade>/  saved results of each step and chunk
#
# Usage:   setwd() to the folder holding this script and manufterms_tiered.csv,
#          choose the decades in section 0 (run_periods), then
#          source("Manufacturers_revised.R").
#          After a crash or interruption, simply source it again: every finished
#          decade, search, text chunk and NER chunk is loaded from checkpoints/
#          instead of being redone. Delete checkpoints/<decade>/ to redo a decade.

# ---- Libraries --------------------------------------------------------------
library(histtext)
library(tidyverse)   # includes readr, dplyr, purrr, stringr, lubridate (>= 2.0)

# ---- 0. Parameters ----------------------------------------------------------
corpus     <- "shunpao-revised"
terms_file <- "manufterms_tiered.csv"

periods <- tribble(
  ~Period, ~Start, ~End,
  "1870s", 1872, 1879,
  "1880s", 1880, 1889,
  "1890s", 1890, 1899,
  "1900s", 1900, 1909,
  "1910s", 1910, 1919,
  "1920s", 1920, 1929,
  "1930s", 1930, 1939,
  "1940s", 1940, 1949
)

# Decades to process in this run. Start with the small ones, e.g.
#   run_periods <- c("1870s", "1880s")
# and add the others once the results look right.
run_periods <- periods$Period

chunk_docs <- 500   # documents per full-text download
chunk_ner  <- 200   # documents per NER request

# Hits saved by an earlier whole-period run (1872-1949). If this file exists,
# each decade takes its hits from it instead of searching again.
full_hits_file <- "checkpoints/hits_1872_1949.rds"

# Longer words that contain a term but mean something else. These strings are
# removed from the text before a term is detected, so they do not count as a match.
false_matches <- list(
  "業主"   = c("營業主任"),
  "工業會" = c("工業會議")
)

dir.create("checkpoints", showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

# ---- Helpers ----------------------------------------------------------------
# Load a saved result if it exists; otherwise compute it and save it.
# Empty or failed results (NULL, 0 rows) are never saved, so they are retried next run.
cached <- function(file, expr) {
  if (file.exists(file)) return(readRDS(file))
  res <- expr                     # evaluated only when no checkpoint exists
  if (is.data.frame(res) && nrow(res) > 0) {
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    saveRDS(res, file)
  }
  res
}

# Split a vector into chunks of n
chunk <- function(x, n) split(x, ceiling(seq_along(x) / n))

# Detect a term in a vector of texts, ignoring its known false matches.
detect_term <- function(text, term) {
  for (fm in false_matches[[term]]) text <- str_remove_all(text, fixed(fm))
  str_detect(text, fixed(term))
}

# ---- 1. Load the tiered list of terms --------------------------------------
term_table <- read_csv(terms_file, col_types = cols(.default = "c")) %>%
  mutate(Term = str_squish(Term), Tier = str_to_upper(str_squish(Tier))) %>%
  filter(!is.na(Term), Term != "") %>%
  distinct(Term, .keep_all = TRUE)

bad_tier <- filter(term_table, !Tier %in% c("A", "B", "C"))
if (nrow(bad_tier) > 0) stop("Missing or unknown Tier for: ", paste(bad_tier$Term, collapse = ", "))

terms_A <- term_table %>% filter(Tier == "A") %>% pull(Term)
terms_B <- term_table %>% filter(Tier == "B") %>% pull(Term)
message(nrow(term_table), " terms: ", length(terms_A), " tier A (searched), ",
        length(terms_B), " tier B (context), ",
        sum(term_table$Tier == "C"), " tier C (not used).")

bad_period <- setdiff(run_periods, periods$Period)
if (length(bad_period) > 0) stop("Unknown period(s) in run_periods: ", paste(bad_period, collapse = ", "))

# ---- 2. Functions for each step ----------------------------------------------
search_one <- function(term, dates) {
  message("  Searching: ", term)
  res <- tryCatch(
    histtext::search_documents_ex(paste0('"', term, '"'), corpus, dates = dates),
    error = function(e) {
      message("    ERROR for '", term, "': ", conditionMessage(e))
      NULL
    }
  )
  message("    ", if (is.null(res)) 0 else nrow(res), " hits")
  if (is.null(res) || nrow(res) == 0) {
    return(tibble(DocId = character(), Date = character(), Title = character(),
                  Source = character(), Term = character()))
  }
  res %>% mutate(across(everything(), as.character), Term = term)
}

search_period <- function(p, start, end) {
  cached(file.path("checkpoints", p, "hits.rds"), {
    if (file.exists(full_hits_file)) {
      message("  Taking ", p, " hits from the earlier whole-period search")
      readRDS(full_hits_file) %>%
        filter(between(as.integer(substr(Date, 1, 4)), start, end))
    } else {
      map(terms_A, search_one, dates = sprintf("[%d TO %d]", start, end)) %>% list_rbind()
    }
  })
}

get_texts <- function(p, ids) {
  chunks <- chunk(ids, chunk_docs)
  imap(chunks, function(idc, i) {
    cached(file.path("checkpoints", p, sprintf("docs_%04d.rds", as.integer(i))), {
      message("  Full texts: chunk ", i, " of ", length(chunks))
      tryCatch(
        histtext::get_documents(tibble(DocId = idc), corpus),
        error = function(e) {
          message("    ERROR in chunk ", i, ": ", conditionMessage(e), " (will retry next run)")
          NULL
        }
      )
    })
  }) %>%
    compact() %>%
    list_rbind() %>%
    mutate(DocId = as.character(DocId))
}

run_ner <- function(p, ft) {
  chunks <- chunk(seq_len(nrow(ft)), chunk_ner)
  imap(chunks, function(rows, i) {
    cached(file.path("checkpoints", p, sprintf("ner_%04d.rds", as.integer(i))), {
      message("  NER: chunk ", i, " of ", length(chunks))
      tryCatch(
        histtext::ner_on_corpus(ft[rows, c("DocId", "Text")], corpus),
        error = function(e) {
          message("    ERROR in NER chunk ", i, ": ", conditionMessage(e), " (will retry next run)")
          NULL
        }
      )
    })
  }) %>%
    compact() %>%
    list_rbind()
}

# ---- 3. Process one decade ---------------------------------------------------
process_period <- function(p, start, end) {
  message("\n========== ", p, " (", start, "-", end, ") ==========")
  out_dir <- file.path("output", p)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  # -- Search
  hits <- search_period(p, start, end)
  if (nrow(hits) == 0) {
    message("  No hits for ", p, ". Check the ERROR lines above.")
    return(invisible(NULL))
  }

  # Shenbao dates come as "YYYYMMDD"; ymd() also accepts "YYYY-MM-DD".
  hits <- hits %>% mutate(Date = ymd(Date, quiet = TRUE), Year = year(Date))
  if (any(is.na(hits$Date))) message("  WARNING: ", sum(is.na(hits$Date)), " dates could not be parsed.")
  # Keep only documents inside the decade (guards against overlap at the boundaries)
  hits <- hits %>% filter(is.na(Year) | between(Year, start, end))
  write_excel_csv(hits, file.path(out_dir, "manuf_hits.csv"))

  hit_counts <- hits %>% count(Term, name = "Hits") %>% mutate(Period = p)
  zero_terms <- setdiff(terms_A, hit_counts$Term)
  message("  ", length(zero_terms), " tier A terms with no hits in ", p, ": ",
          paste(zero_terms, collapse = ", "))

  manuf_list <- hits %>%
    group_by(DocId, Date, Year, Title, Source) %>%
    summarise(Terms = paste(sort(unique(Term)), collapse = "; "),
              N_terms = n_distinct(Term), .groups = "drop")
  message("  ", nrow(hits), " hits -> ", nrow(manuf_list), " distinct documents.")
  write_excel_csv(manuf_list, file.path(out_dir, "manuf_list.csv"))

  # -- Full texts
  docs_raw <- get_texts(p, unique(manuf_list$DocId))

  manuf_ft <- docs_raw %>%
    distinct(DocId, .keep_all = TRUE) %>%
    filter(!is.na(Text), Text != "") %>%
    select(-any_of(c("Source", "Date", "Title"))) %>%
    inner_join(select(manuf_list, DocId, Date, Year, Title, Terms, N_terms), by = "DocId") %>%
    mutate(Count = nchar(Text))
  rm(docs_raw)

  n_missing <- nrow(manuf_list) - nrow(manuf_ft)
  if (n_missing > 0) message("  ", n_missing, " documents have no text yet (empty, or in a failed chunk).")

  # -- Detect terms in the full texts (whitespace removed: OCR breaks inside words)
  text_nows <- str_remove_all(manuf_ft$Text, "\\s+")

  manuf_ft$A_confirmed <- map(terms_A, ~ detect_term(text_nows, .x)) %>% reduce(`|`)
  message("  ", sum(!manuf_ft$A_confirmed), " documents contain no tier A term once false ",
          "matches are removed (A_confirmed = FALSE).")

  b_flags <- map(terms_B, ~ detect_term(text_nows, .x)) %>%
    set_names(paste0("B_", terms_B)) %>%
    as_tibble()
  rm(text_nows)

  b_mat <- as.matrix(b_flags)
  manuf_ft <- bind_cols(manuf_ft, b_flags) %>%
    mutate(B_terms = apply(b_mat, 1, function(r) paste(terms_B[r], collapse = "; ")),
           N_B_terms = rowSums(b_mat))

  tierB_summary <- tibble(
    Period = p,
    Term = terms_B,
    Docs = colSums(b_mat),
    Share = round(colSums(b_mat) / nrow(manuf_ft), 3)
  ) %>%
    left_join(select(term_table, Term, Code, Field), by = "Term") %>%
    arrange(desc(Docs))
  write_excel_csv(tierB_summary, file.path(out_dir, "manuf_tierB_summary.csv"))
  write_excel_csv(manuf_ft, file.path(out_dir, "manuf_ft.csv"))

  # -- Named entity recognition
  manuf_ner <- run_ner(p, manuf_ft)
  if (nrow(manuf_ner) > 0) {
    write_excel_csv(manuf_ner, file.path(out_dir, "manuf_ner_all.csv"))

    manuf_nerPER <- manuf_ner %>%
      filter(Type == "PERSON") %>%
      transmute(DocId = as.character(DocId), Name_ZhT = str_squish(Text)) %>%
      filter(nchar(Name_ZhT) >= 2) %>%             # drop single-character fragments
      count(DocId, Name_ZhT, name = "Mentions") %>%
      left_join(select(manuf_ft, DocId, Date, Year, Terms, B_terms, A_confirmed), by = "DocId")
    write_excel_csv(manuf_nerPER, file.path(out_dir, "manuf_nerPER.csv"))
    message("  NER: ", nrow(manuf_ner), " entities; ",
            n_distinct(manuf_nerPER$Name_ZhT), " distinct person names.")
  } else {
    message("  NER returned nothing for ", p, " (see ERROR lines above).")
  }

  message("  ", p, " done. Files in ", out_dir)
  invisible(NULL)
}

# ---- 4. Run the selected decades ---------------------------------------------
for (p in run_periods) {
  row <- filter(periods, Period == p)
  process_period(p, row$Start, row$End)
  gc()   # free memory before the next decade
}

# ---- 5. Combine all decades processed so far ---------------------------------
combine <- function(file) {
  paths <- file.path("output", periods$Period, file)
  paths <- paths[file.exists(paths)]
  if (length(paths) == 0) return(NULL)
  map(paths, ~ read_csv(.x, col_types = cols(.default = "c")) %>%
        mutate(Period = basename(dirname(.x)), .before = 1)) %>%
    list_rbind()
}

all_hits <- combine("manuf_hits.csv")
if (!is.null(all_hits)) {
  hits_by_term_decade <- all_hits %>%
    count(Term, Period) %>%
    pivot_wider(names_from = Period, values_from = n, values_fill = 0) %>%
    mutate(Total = rowSums(across(where(is.numeric)))) %>%
    arrange(desc(Total))
  write_excel_csv(hits_by_term_decade, "output/hits_by_term_decade.csv")
  print(hits_by_term_decade, n = Inf)
}

for (f in c("manuf_list.csv", "manuf_nerPER.csv", "manuf_ner_all.csv")) {
  combined <- combine(f)
  if (!is.null(combined)) write_excel_csv(combined, file.path("output", paste0("ALL_", f)))
}
tierB_all <- combine("manuf_tierB_summary.csv")
if (!is.null(tierB_all)) write_excel_csv(tierB_all, "output/ALL_manuf_tierB_summary.csv")

message("\nFinished. Decades with results: ",
        paste(periods$Period[file.exists(file.path("output", periods$Period, "manuf_list.csv"))],
              collapse = ", "))
