## ALL FILE PATHS IN SCRIPT ARE RELATIVE TO THIS SCRIPT'S FOLDER LOCATION
## Cleans the Scopus paper data, so each paper (and each coauthorship) appears once:
##   1. Keeps journal articles only. Drops books, book chapters, anthologies of reprinted
##      work, conference papers, reviews, notes, editorials, ...
##   2. Drops duplicate copies of the same article (same title, same authors): Scopus
##      indexing a paper twice, or an old article reprinted in a journal years later.
##      The earliest copy is kept.
## Input:  ../../data/coauthor_papers_<tag>.csv, coauthor_authorships_<tag>.csv (from scopus_coauthors.py)
## Output: ../../data/coauthor_papers_<tag>_clean.csv, coauthor_authorships_<tag>_clean.csv
##         ../../data/duplicates_dropped_<tag>.csv (every group of copies, for checking by hand)

rm(list = ls())

library(data.table)

# Which sample: top10 (the 13 departments in the E&Y or RePEc top 10), top5 (earlier top-5 pull), or penn (Penn pilot)
tag <- "top10"

# Titles shorter than this (letters and numbers only) are never treated as copies:
# short generic titles ("Reply", "Comment") can be different pieces by the same authors
min_title_chars <- 20


#####################################################
# Pull in data
#####################################################

# Data output from scopus_coauthors.py: one row per paper, and one row per author per paper.
# Blank cells are read as missing.
papers <- fread(paste0("../../data/coauthor_papers_", tag, ".csv"),
	colClasses = "character", na.strings = c("", "NA"))
auth <- fread(paste0("../../data/coauthor_authorships_", tag, ".csv"),
	colClasses = "character", na.strings = c("", "NA"))

cat("Papers in the download:", nrow(papers), "\n")


#####################################################
# Journal articles only
#####################################################

# Document type: keep articles (drops reviews, notes, editorials, letters, book chapters, ...)
papers <- papers[doc_type == "Article"]
cat("Articles:", nrow(papers), "\n")

# Source type: keep journals. Drops books and book series (where anthologies of reprinted
# work show up, e.g. Schumpeter "publishing" in 2025), conference proceedings, trade journals.
papers <- papers[source_type == "Journal"]
cat("Journal articles:", nrow(papers), "\n")


#####################################################
# Drop duplicate copies of the same article
#####################################################

# Title for matching: lowercase, letters and numbers only, so differences in
# capitalization and punctuation don't count ("Non-linear" = "non linear")
papers[, title_match := tolower(title)]
papers[, title_match := gsub("[^\\p{L}\\p{N}]", "", title_match, perl = TRUE)]

# Authors on each paper, as one sorted list of Scopus IDs
author_lists <- auth[eid %in% papers$eid]
setorder(author_lists, eid, scopus_author_id)
author_lists <- author_lists[, .(author_ids = paste(scopus_author_id, collapse = ";")), by = eid]
papers <- merge(papers, author_lists, by = "eid", all.x = TRUE)

# Copies = same title and same authors. Number the copies from earliest to latest.
setorder(papers, title_match, author_ids, cover_date, eid)
papers[, copy_number := seq_len(.N), by = .(title_match, author_ids)]
papers[, n_copies := .N, by = .(title_match, author_ids)]

# Keep the earliest copy (later copies of short titles are kept too, see min_title_chars)
papers[, keep := TRUE]
papers[copy_number > 1 & nchar(title_match) >= min_title_chars, keep := FALSE]

# Save every group of copies, to check the matches by hand
duplicates <- papers[n_copies > 1 & nchar(title_match) >= min_title_chars,
	.(title_match, eid, year, journal, title, author_ids, keep)]
fwrite(duplicates, paste0("../../data/duplicates_dropped_", tag, ".csv"))

cat("Duplicate copies dropped:", sum(papers$keep == FALSE), "\n")

papers <- papers[keep == TRUE]
papers[, c("title_match", "author_ids", "copy_number", "n_copies", "keep") := NULL]


#####################################################
# Save
#####################################################

# Authorships: only the papers that are left
auth <- auth[eid %in% papers$eid]

setorder(papers, year, eid)
fwrite(papers, paste0("../../data/coauthor_papers_", tag, "_clean.csv"))
fwrite(auth, paste0("../../data/coauthor_authorships_", tag, "_clean.csv"))

cat("Papers left:", nrow(papers), "| Authorships left:", nrow(auth), "\n")
