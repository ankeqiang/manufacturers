#!/usr/bin/env Rscript
# Usage: Rscript segment_shenbao_1897.R export.csv Industrialists_382.xlsx output_dir
# Adapted from Shopkeepers Scripts/07-SB_Shop_Segment.R (Git blob
# d98ef9bb0bec5371a746789c26ac23b5112bc6ba). The staged workflow and court
# opening/closing cues are retained, with corpus-specific boundaries and offsets.
suppressPackageStartupMessages({
  library(readr)
  library(readxl)
  library(stringr)
})

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) {
  stop("Supply the 1897 full-text CSV, roster XLSX, and a separate output directory.")
}

documents <- read_csv(args[1], col_types = cols(.default = col_character()),
                      na = character(), trim_ws = FALSE, show_col_types = FALSE)
stopifnot(nrow(problems(documents)) == 0L,
          identical(names(documents), c("DocID", "Date", "Title", "Source", "Text")),
          nrow(documents) > 0L,
          all(str_detect(documents$Date, "^1897(?:[0-9]{4}|-[0-9]{2}-[0-9]{2})$")),
          all(nzchar(documents$DocID)))
documents <- unique(documents)
if (anyDuplicated(documents$DocID)) {
  stop("Conflicting export rows share a DocID. Resolve those before segmentation.")
}

roster <- read_excel(args[2], col_types = "text")
names_zh <- str_trim(roster[["Name_ZhT"]])
stopifnot(length(names_zh) == 382L, all(!is.na(names_zh)),
          all(nzchar(names_zh)), !anyDuplicated(names_zh))

# Measure the original Text field in Unicode characters, including its spacing.
# The length rule applies before segmentation so short recoverable notices survive.
documents$characters <- str_length(documents$Text)
documents$filter_status <- ifelse(
  documents$characters < 50L, "excluded_under_50",
  ifelse(documents$characters > 9000L, "excluded_over_9000", "eligible")
)
documents$genre <- ifelse(
  str_detect(documents$Title, "公堂瑣案|縣署瑣案|縣案瑣錄"), "court_digest",
  ifelse(str_detect(documents$Title, "京報全[錄録]|官報|本館接奉電音"), "official_compilation",
         ifelse(str_detect(documents$Title, "捐|清單|淸單|衆善奉行"), "donation", "other"))
)

court_open <- paste0(
  "^(?:包探|[一-龥]{1,7}巡捕|[一-龥]{1,8}(?:禀稱|稟稱|訴稱|扭控|扭送|控)|",
  "[一-龥]{1,9}(?:函送|函致|送案)|竊犯|流氓|已革|妓女|",
  "[一-龥]{1,8}號[一-龥]{0,4}捕)"
)
court_close <- paste0(
  "遞解|枷號|笞責|判令|以儆|交[人]?保|管押|營押|押候|示[衆眾]|",
  "領回|領去|具領|釋放|收監|發落|聽候|核辦|交案|給還|待領|退去|准之|准|定奪|",
  "嚴比|管束|解回|送縣|覆訊|手心.{0,6}下|掌頰.{0,6}下|給付|聲敘"
)
# Close reading revealed a donation list appended to a court digest without ○.
# Keep the correction anchored by exact text rather than a hard-coded offset.
reviewed_boundary <- data.frame(
  doc_id = "SPSP189706200901",
  anchor = "　　夀麒堂大善士洋三十元",
  evidence = "reviewed_transition_from_court_report_to_donation_list"
)

boundary_candidates <- function(text, doc_id, genre) {
  candidates <- data.frame(
    doc_id = character(), offset = integer(), marker = character(),
    action = character(), evidence = character(), stringsAsFactors = FALSE
  )
  circles <- str_locate_all(text, "○+")[[1]]
  for (i in seq_len(nrow(circles))) {
    start <- circles[i, "start"]
    end <- circles[i, "end"]
    before <- str_sub(text, max(1L, start - 28L), start - 1L)
    after <- str_trim(str_sub(text, end + 1L, end + 24L))
    action <- "retain_inside_document"
    evidence <- "marker_within_non_court_text"
    if (genre == "court_digest") {
      opening <- str_detect(after, court_open)
      closing <- str_detect(before, court_close)
      # A legal phrase within a case never creates a cut on its own.
      if (str_detect(after, "^(?:又訊|前報)")) {
        evidence <- "court_continuation"
      } else if (opening || closing) {
        action <- "split"
        evidence <- if (opening && closing) "court_opener_and_prior_disposition" else
          if (opening) "court_opener" else "prior_court_disposition"
      } else {
        action <- "review"
        evidence <- "unconfirmed_court_marker"
      }
    }
    candidates[nrow(candidates) + 1L, ] <- list(
      doc_id, start, str_sub(text, start, end), action, evidence
    )
  }
  correction <- reviewed_boundary[reviewed_boundary$doc_id == doc_id, ]
  if (nrow(correction) == 1L) {
    anchor <- str_locate_all(text, fixed(correction$anchor))[[1]]
    stopifnot(nrow(anchor) == 1L)
    candidates[nrow(candidates) + 1L, ] <- list(
      doc_id, anchor[1, "start"], correction$anchor, "split", correction$evidence
    )
  }
  candidates[order(candidates$offset), , drop = FALSE]
}

find_mentions <- function(text, doc_id, field, segment_id, source_offset) {
  rows <- lapply(names_zh, function(name) {
    spans <- str_locate_all(text, fixed(name))[[1]]
    if (nrow(spans) == 0L) return(NULL)
    data.frame(
      doc_id = doc_id, segment_id = segment_id, field = field,
      roster_name = name, start_char = source_offset + spans[, "start"] - 1L,
      end_char = source_offset + spans[, "end"] - 1L,
      context = str_sub(text, pmax(1L, spans[, "start"] - 24L), spans[, "end"] + 24L),
      identity_status = "unverified_exact_name"
    )
  })
  do.call(rbind, rows)
}

eligible <- which(documents$filter_status == "eligible")
if (length(eligible) == 0L) stop("No 1897 documents passed the source length filter.")
runs <- lapply(eligible, function(i) {
  doc <- documents[i, ]
  candidates <- boundary_candidates(doc$Text, doc$DocID, doc$genre)
  cuts <- candidates[candidates$action == "split", , drop = FALSE]
  cuts <- cuts[cuts$offset > 1L & cuts$offset <= doc$characters, , drop = FALSE]
  stopifnot(!anyDuplicated(cuts$offset))
  starts <- c(1L, cuts$offset)
  ends <- c(cuts$offset - 1L, doc$characters)
  text <- str_sub(doc$Text, starts, ends)
  stopifnot(identical(paste0(text, collapse = ""), doc$Text))
  segments <- data.frame(
    doc_id = doc$DocID, segment_id = sprintf("%s-%02d", doc$DocID, seq_along(starts)),
    date = doc$Date, document_title = doc$Title, document_genre = doc$genre,
    start_char = starts, end_char = ends, characters = str_length(text),
    boundary_before = c("document_start", cuts$evidence),
    segment_genre = ifelse(starts %in% cuts$offset[startsWith(cuts$evidence, "reviewed_transition")],
                           "donation", doc$genre),
    review_status = "provisional", text = text
  )
  mentions <- do.call(rbind, lapply(seq_along(starts), function(j) {
    find_mentions(text[j], doc$DocID, "Text", segments$segment_id[j], starts[j])
  }))
  title_mentions <- find_mentions(doc$Title, doc$DocID, "Title", NA_character_, 1L)
  list(segments = segments, candidates = candidates, mentions = rbind(mentions, title_mentions))
})

segments <- do.call(rbind, lapply(runs, function(run) run$segments))
boundaries <- do.call(rbind, lapply(runs, function(run) run$candidates))
mentions <- do.call(rbind, lapply(runs, function(run) run$mentions))
if (is.null(mentions)) {
  mentions <- data.frame(doc_id = character(), segment_id = character(), field = character(),
                         roster_name = character(), start_char = integer(), end_char = integer(),
                         context = character(), identity_status = character())
}
mentions <- mentions[order(mentions$doc_id, mentions$field, mentions$start_char, mentions$roster_name), ]
mentions$review_note <- rep("", nrow(mentions))
cross_name <- mentions$doc_id == "SPSP189708291101" & mentions$roster_name == "王玉書" &
  str_detect(mentions$context, fixed("端王玉書唐景崇"))
mentions$identity_status[cross_name] <- "likely_name_boundary_collision"
mentions$review_note[cross_name] <- "Likely 端王 / 玉書 / 唐景崇. Verify the reading against the scan."
segments$roster_mentions <- tabulate(match(mentions$segment_id, segments$segment_id), nrow(segments))
qualifying <- mentions$field == "Text" & mentions$identity_status == "unverified_exact_name"
segments$qualifying_roster_mentions <- tabulate(
  match(mentions$segment_id[qualifying], segments$segment_id), nrow(segments)
)
segments$meets_roster_requirement <- segments$qualifying_roster_mentions > 0L
qualified_segments <- segments[segments$meets_roster_requirement, , drop = FALSE]
documents$segments <- tabulate(match(segments$doc_id, documents$DocID), nrow(documents))
documents$roster_mentions <- tabulate(match(mentions$doc_id, documents$DocID), nrow(documents))
documents$roster_qualified_segments <- tabulate(
  match(qualified_segments$doc_id, documents$DocID), nrow(documents)
)

out <- normalizePath(args[3], mustWork = FALSE)
input_dirs <- dirname(normalizePath(args[1:2], mustWork = TRUE))
if (out %in% input_dirs) stop("Use an output directory separate from the source files.")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write_excel_csv(documents[, setdiff(names(documents), "Text")], file.path(out, "documents.csv"), na = "")
write_excel_csv(segments, file.path(out, "segments.csv"), na = "")
write_excel_csv(qualified_segments, file.path(out, "roster_qualified_segments.csv"), na = "")
write_excel_csv(mentions, file.path(out, "roster_mentions.csv"), na = "")
write_excel_csv(boundaries, file.path(out, "boundary_decisions.csv"), na = "")
cat(nrow(documents), "documents,", length(eligible), "eligible,", nrow(segments), "segments,",
    nrow(qualified_segments), "roster-qualified segments,",
    nrow(mentions), "exact roster-name occurrences\n")
