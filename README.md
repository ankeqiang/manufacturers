# Shanghai manufacturers and industrialists

Research materials for a study of Shanghai’s industrial elite. The retrospective study starts with a roster drawn from the 1947 manufacturing survey and traces names in the *Shenbao*. The forward study follows industrial vocabulary in the press. [The ESSCH abstract](docs/ESSCH_2027_Abstract_Henriot.docx) describes the two approaches.

## Where to resume

Start with the [close reading of all 23 records from 1897](results/close_reading/1897_document_review.csv) and the [14 examples from the other seven exports](results/close_reading/1907_to_1947_sample_review.csv). Each row records the source document, the roster match and its position, the reading decision, and, where possible, the complete selected text with source offsets. The other-year sample includes a short and a longer record from each file.

The 1897 review selected 16 candidate items. Fourteen appear complete in the available text, one has a provisional boundary, and one may be incomplete in the export. Six source records contain no exact roster name. One contains a probable match across the boundary between adjacent names. The 16 selected items still require identity verification.

The next segmentation pass should use a roster hit to locate the relevant item, then read outward to recover the entire published unit. Headings, datelines, shifts in event or participants, signatures and totals offer evidence for boundaries. Retain the lists, quotations and agenda items that belong to the same story. The role of the named person and the historical identity decision belong in separate fields from the boundary decision. Check ambiguous boundaries or possible continuations against page images where available.

## Repository contents

| Path | Contents |
| --- | --- |
| [data/source](data/source) | Corrected roster of 382 names, the manufacturing survey sample workbook and eight original full-text exports |
| [data/curated](data/curated) | Curated 1947 actor, event, institution and biographical evidence |
| [data/benchmarks/1927](data/benchmarks/1927) | Edited 1927 concordance and entity workbook |
| [data/forward](data/forward) and [data/reference](data/reference) | Industrial vocabulary, press concordances and the Hong directory extract |
| [scripts](scripts) | Automated pilot, verification and close-reading table generation. The [legacy scripts](scripts/legacy) include the original query script, `1-IndustSearch.R`. |
| [results/close_reading](results/close_reading) | Manually selected article spans and decisions |
| [results/1897_automated_pilot](results/1897_automated_pilot) | Earlier rules-based run, preserved for comparison |
| [archive](archive) | 1927 working tables and name lists, and legacy network outputs |
| [docs](docs) | ESSCH abstract, earlier file audit, and checksums for data, results and archive files |

## Corpus and provenance

The eight *Shenbao* files cover **1897, 1907, 1912, 1917, 1922, 1927, 1937 and 1947**. They contain 6,773 exported rows and 4,771 distinct source document IDs. The exported fields are `DocID`, `Date`, `Title`, `Source` and `Text`. The original [search script](scripts/legacy/1-IndustSearch.R) records the query term in the intermediate search results. The annual full-text exports have no query term field, and a complete query-to-document crosswalk is still missing.

The 50–9,000 character rule is inclusive and applies to the exported `Text` before segmentation. Short recovered published items remain eligible. Offsets in the result tables are 1-based Unicode character positions in the original field, with the end position included.

The publisher’s version of the 1947 study is Christian Henriot, “[Forging Bonds and Building Factories: The Networked World of Shanghai’s Industrial Elite](https://doi.org/10.1515/9783111374437-009).” The [earlier file audit](docs/earlier_file_audit.csv) also records historical files and members of older archives. Its repository path column indicates where a corresponding copy is available here.

## Reproduce the saved tables

Run the commands from the repository root. The R pilot uses `readr`, `readxl` and `stringr`. The Python scripts use Python 3.11 or later and `openpyxl`.

```sh
Rscript scripts/segment_shenbao_1897.R \
  data/source/ListIndust_FullText/ListIndust97_full_text.csv \
  data/source/Industrialists_382.xlsx \
  work/pilot_reproduction

python3 scripts/verify_1897_pilot.py
python3 scripts/annotate_close_reading.py work/close_reading_reproduction
shasum -a 256 -c docs/data_checksums.sha256
```

The automated pilot adapted the [Shopkeepers R script](https://github.com/ankeqiang/Shopkeepers/blob/main/Scripts/07-SB_Shop_Segment.R), source blob `d98ef9bb0bec5371a746789c26ac23b5112bc6ba`. It produced 81 provisional segments, of which 16 passed the roster-name requirement. Its court-digest rules are specific to that run. The close-reading script reproduces the manual annotations by locating their recorded anchors. It does not infer boundaries for new documents.
