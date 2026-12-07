## ALL FILE PATHS IN SCRIPT ARE RELATIVE TO THIS SCRIPT'S FOLDER LOCATION
## Builds the faculty file: one row per seed economist (the faculty found in the Scopus
## author search), with the controls used in the analysis. Career history is estimated
## from the affiliations on each person's Scopus papers; no API requests.
## Input:  ../../data/coauthor_authorships_<tag>_clean.csv, coauthor_papers_<tag>_clean.csv
##           (from clean_papers.R: journal articles only, each paper once)
##         ../../data/econ_authors_deptFilter_<tag>.csv (from scopus_extract_deptFilter.py)
##         ../../data/author_gender_<tag>.csv (from infer_gender_scopus.py)
##         ../../data/department_affiliations.csv (hand-made list of the Scopus IDs searched)
##         ../../data/name_origin/<tag>/origin_<rater>.csv (surname origin from three raters,
##           following name_origin_rater_prompt.md)
## Output: ../../data/author_controls_<tag>.csv (one row per seed)
##         ../../data/affiliation_crosswalk_<tag>.csv (Scopus affiliation ID -> institution, for checking)
## Caveats:
##   - Seeds are selected on CURRENT affiliation, so people who were denied tenure at
##     a top department and left are not in the sample.
##   - First job and PhD year are inferred from paper affiliations, so they are noisy.

rm(list = ls())

library(data.table)

# Which sample: top10 (the 13 departments in the E&Y or RePEc top 10), top5 (earlier top-5 pull), or penn (Penn pilot)
tag <- "top10"

# Departments in the sample: the union of two top-10 lists (13 departments).
# E&Y top 10: ey_rank <= 10 in department_affiliations.csv (Einav & Yariv's ranking).
# RePEc top 10: RePEc/IDEAS ranking of US economics departments, accessed December 2026.
ey_max_rank <- 10
repec_top10 <- c("Harvard", "MIT", "Berkeley", "UChicago", "Stanford", "Princeton", "Yale",
	"NYU", "Columbia", "Brown")

# A first spell this short (in years), followed by a move, is treated as grad school
grad_spell_max <- 3
# LATER IF TIME: robustness, test these assignments (e.g. +- 1 year, etc.)

# Filtered-seed flag (approximate department faculty): thresholds
faculty_max_business_share <- 0.5   # at most half of papers list a business school
faculty_min_articles <- 3           # at least 3 journal articles
faculty_started_by <- 2021          # first article in 2021 or earlier

# Recent cohorts only: first article in this year or later. Drops historical figures
# whose old work is reprinted today, and careers that start before Scopus coverage is good.
faculty_first_article_from <- 1990
# IF TIME: test across time (e.g. cutoffs of 1980, 1985, 1995)

# Research networks: listed on papers but not employers, so ignored for job history
networks <- "National Bureau of Economic Research|Centre for Economic Policy Research|\\bIZA\\b|Institute for the Study of Labor|CESifo"

# Words that mark a unit inside a university (a school, department, ...)
school_words <- "School|College of|Faculty|Department|Institute|Center|Centre|Hospital"


#####################################################
# Pull in data
#####################################################

# Blank cells are read as missing throughout (to match the Python scripts that made the files)

# Data output from clean_papers.R: one row per author per paper, and one row per paper
auth <- fread(paste0("../../data/coauthor_authorships_", tag, "_clean.csv"),
	colClasses = "character", na.strings = c("", "NA"))
papers <- fread(paste0("../../data/coauthor_papers_", tag, "_clean.csv"),
	colClasses = "character", na.strings = c("", "NA"), select = c("eid", "doc_type"))

# Data output from scopus_extract_deptFilter.py: one row per author found in the search
author_file <- fread(paste0("../../data/econ_authors_deptFilter_", tag, ".csv"),
	colClasses = "character", na.strings = c("", "NA"))

# Data output from infer_gender_scopus.py: gender for every author from gender-guesser,
# from WGND, and combined (hand-coded where available)
gender <- fread(paste0("../../data/author_gender_", tag, ".csv"),
	colClasses = "character", na.strings = c("", "NA"),
	select = c("scopus_author_id", "gender", "gender_guesser", "gender_wgnd"))

# Hand-made list of the Scopus affiliation IDs searched, with each one's university and
# unit type (main, arts_sciences, business, ...)
depts <- fread("../../data/department_affiliations.csv",
	colClasses = "character", na.strings = c("", "NA"))

# The Penn pilot file predates the university column
if (!"university" %in% names(author_file)) {
	author_file[, university := "Penn"]
}


#####################################################
# Seed authors' papers
#####################################################

# Keep only the seed authors (the faculty we searched for), not their outside coauthors
seeds <- auth[is_seed == "True"]

# Row number, to keep the file order after merging
seeds[, row_id := .I]

# Add each paper's document type (Article, Book Chapter, Review, ...)
seeds <- merge(seeds, papers, by = "eid", all.x = TRUE)
setorder(seeds, row_id)

seeds[, year := as.integer(year)]


#####################################################
# Affiliation crosswalk: Scopus affiliation ID -> institution
#####################################################

# An author can list several affiliations on a paper, separated by ";".
# Split them, so there is one row per author x paper x affiliation.
aff <- seeds[, .(afid = strsplit(afids, ";")[[1]],
	affiliation_name = strsplit(affiliations, ";")[[1]]),
	by = .(row_id, scopus_author_id, eid, year)]

# Drop papers with no affiliation listed
aff <- aff[!is.na(afid) & afid != ""]

## Name of each affiliation ID

# Each ID's name: the name it appears with most often (ties: alphabetically first)
crosswalk <- aff[!is.na(affiliation_name), .N, by = .(afid, affiliation_name)]
setorder(crosswalk, afid, -N, affiliation_name)
crosswalk <- unique(crosswalk, by = "afid")
crosswalk[, N := NULL]

# Start with each ID as its own institution
crosswalk[, institution := affiliation_name]

## IDs on the department list -> their university

# Each university's main name (e.g. "Harvard" -> "Harvard University")
main_names <- depts[unit_type == "main", .(university, main_name = affiliation_name)]

# Every ID on the department list (incl. business schools, arts & sciences) -> main name
dept_ids <- merge(depts[, .(afid, university)], main_names, by = "university")
crosswalk <- merge(crosswalk, dept_ids[, .(afid, main_name)], by = "afid", all.x = TRUE)
crosswalk[!is.na(main_name), institution := main_name]

## Other schools and departments -> their university

# A school-like unit folds into a university when the university's full name is part of
# its name: "Wharton School of the University of Pennsylvania" -> "University of Pennsylvania".
# Only school-like units are folded, so "Indiana University of Pennsylvania" stays separate.
# The university's name can't be followed by a comma, so "University of California,
# Berkeley" is not folded into "University of California".

# University names seen in the data, longest first (the longest match is the most specific)
uni_names <- unique(crosswalk[grepl("Universit", affiliation_name), affiliation_name])
uni_names <- uni_names[order(-nchar(uni_names))]

# Units to check: not on the department list, and with a school-like word in the name
to_fold <- which(is.na(crosswalk$main_name) &
	grepl(school_words, crosswalk$affiliation_name, ignore.case = TRUE))

for (i in to_fold) {

	unit_name <- crosswalk$affiliation_name[i]

	for (uni in uni_names) {

		# Skip the unit's own name, and short names that match too much
		if (uni == unit_name) next
		if (nchar(uni) <= 12) next

		# University name as a whole phrase, not followed by a comma
		pattern <- paste0("(*UCP)(?<!\\w)\\Q", uni, "\\E(?!\\w|,)")

		if (grepl(pattern, unit_name, perl = TRUE)) {
			crosswalk$institution[i] <- uni
			break
		}
	}
}

## Research networks

# NBER, CEPR, IZA, CESifo: flagged, and ignored for job history below
crosswalk[, is_network := grepl(networks, affiliation_name, ignore.case = TRUE, perl = TRUE)]

# Number of seed papers listing each ID (for checking the crosswalk by hand)
n_papers_by_id <- aff[, .(n_seed_papers = uniqueN(eid)), by = afid]
crosswalk <- merge(crosswalk, n_papers_by_id, by = "afid", all.x = TRUE)

crosswalk[, main_name := NULL]
setorder(crosswalk, -n_seed_papers)
fwrite(crosswalk, paste0("../../data/affiliation_crosswalk_", tag, ".csv"))


#####################################################
# Author-year panel: each seed's main institution in each year
#####################################################

# Attach institutions to each author x paper x affiliation row
jobs <- merge(aff, crosswalk[, .(afid, institution, is_network)], by = "afid")

# Drop research networks
jobs <- jobs[is_network == FALSE]

# Papers per author x year x institution
counts <- jobs[, .(n_papers = uniqueN(eid)), by = .(scopus_author_id, year, institution)]

# Papers per author x institution over the whole career (to break ties within a year)
counts[, total := sum(n_papers), by = .(scopus_author_id, institution)]

# Main institution each year: the one on the most papers that year. Ties go to the
# institution used most over the career, then to the alphabetically first.
setorder(counts, scopus_author_id, year, -n_papers, -total, institution)
panel <- unique(counts, by = c("scopus_author_id", "year"))
setnames(panel, "institution", "main_institution")


#####################################################
# Author-level controls
#####################################################

# One row per seed, with the name on their first row in the file
controls <- unique(seeds, by = "scopus_author_id")
controls <- controls[, .(scopus_author_id, surname, given_name)]

## Publication counts and years

# Journal articles: number, and year of the first one
articles <- seeds[doc_type == "Article",
	.(n_articles = uniqueN(eid), first_article_year = min(year)),
	by = scopus_author_id]

# All documents: first and last year
all_docs <- seeds[, .(first_pub_year = min(year), last_pub_year = max(year)), by = scopus_author_id]

controls <- merge(controls, articles, by = "scopus_author_id", all.x = TRUE)
controls <- merge(controls, all_docs, by = "scopus_author_id", all.x = TRUE)

# Seeds with no journal articles: 0 articles, and first year of any document instead
controls[is.na(n_articles), n_articles := 0]
controls[is.na(first_article_year), first_article_year := first_pub_year]

## Business-school share

# Business-school IDs from the department list (e.g. Wharton, Harvard Business School)
business_ids <- depts[unit_type == "business", afid]

# Papers (rows) where the seed lists one of them
business_rows <- unique(aff[afid %in% business_ids, row_id])
seeds[, lists_business := 0]
seeds[row_id %in% business_rows, lists_business := 1]

# Share of each seed's papers that list a business school
business <- seeds[, .(business_share = round(mean(lists_business), 2)), by = scopus_author_id]
controls <- merge(controls, business, by = "scopus_author_id", all.x = TRUE)

## Home university

# Home university: where the seed was found in the author search. A few were found at
# two universities ("Harvard;MIT"); the first is used.
home <- author_file[, .(scopus_author_id, university, current_is_query_university)]
home[, university := sub(";.*", "", university)]

# Which top-10 list(s) the home university is on
ey_universities <- unique(depts[as.integer(ey_rank) <= ey_max_rank, university])
home[, ey_top10 := university %in% ey_universities]
home[, repec_top10 := university %in% repec_top10]

# University's main Scopus name, to match the institution names above
home <- merge(home, main_names, by = "university", all.x = TRUE)
setnames(home, "main_name", "home_university")

# Currently listed at the home university (vs. moved, emeritus, visiting)
home[, current_at_home := FALSE]
home[current_is_query_university == "True", current_at_home := TRUE]

controls <- merge(controls, home[, .(scopus_author_id, home_university, ey_top10, repec_top10, current_at_home)],
	by = "scopus_author_id", all.x = TRUE)
controls[is.na(current_at_home), current_at_home := FALSE]

## Gender (from infer_gender_scopus.py)

controls <- merge(controls, gender, by = "scopus_author_id", all.x = TRUE)


#####################################################
# First job and inferred PhD year
#####################################################

# Papers written in grad school carry the PhD institution. So if the first institution
# is a short spell (grad_spell_max years or less after the first article) followed by a
# move, it is treated as grad school: the PhD year is the last year there, and the
# first job is the next institution. Otherwise the first papers are already from the
# first job, and the PhD year is the year of the first article.

# First institution: main institution in the first year with an affiliation listed
setorder(panel, scopus_author_id, year)
first_inst <- unique(panel, by = "scopus_author_id")
first_inst <- first_inst[, .(scopus_author_id, first_institution = main_institution)]

# Last year the first institution is the main one (even if they come back to it later)
at_first <- merge(panel, first_inst, by = "scopus_author_id")
at_first <- at_first[main_institution == first_institution,
	.(last_year_at_first = max(year)), by = scopus_author_id]

# Next institution: the main institution in the first year after that
later <- merge(panel, at_first, by = "scopus_author_id")
later <- later[year > last_year_at_first]
setorder(later, scopus_author_id, year)
later <- unique(later, by = "scopus_author_id")
later <- later[, .(scopus_author_id, next_institution = main_institution)]

controls <- merge(controls, first_inst, by = "scopus_author_id", all.x = TRUE)
controls <- merge(controls, at_first, by = "scopus_author_id", all.x = TRUE)
controls <- merge(controls, later, by = "scopus_author_id", all.x = TRUE)

# Grad-school spell: left the first institution, within grad_spell_max years of the first article
controls[, grad_spell := 0]
controls[!is.na(next_institution) & last_year_at_first - first_article_year <= grad_spell_max,
	grad_spell := 1]

# First job (missing if no affiliation is ever listed)
controls[grad_spell == 1, first_job_institution := next_institution]
controls[grad_spell == 0, first_job_institution := first_institution]

# LATER IF TIME: robustness, test these assignments (e.g. +- 1 year, etc.)
# Inferred PhD year (missing if no affiliation is ever listed)
controls[, phd_year_inferred := NA_integer_]
controls[grad_spell == 1, phd_year_inferred := last_year_at_first]
controls[grad_spell == 0 & !is.na(first_institution), phd_year_inferred := first_article_year]


#####################################################
# Filtered seeds (approximate department faculty)
#####################################################

# Filtered seeds: seed authors who meet all the criteria below. Approximates the Einav & Yariv
# faculty sample (vs. students, staff, business-school faculty, retirees).
# Everyone stays in the file; this is just a flag.
controls[, filtered_seed := TRUE]

# Currently listed at their home university
controls[current_at_home == FALSE, filtered_seed := FALSE]

# Mostly not in the business school. Keeps the sample to economics-department faculty,
# as in Einav & Yariv, and drops management, strategy, accounting and finance faculty
# without restricting on journals at this stage.
# IF TIME: robustness, drop this criterion (all economists at these universities)
controls[business_share > faculty_max_business_share, filtered_seed := FALSE]

# No "still publishing" rule (e.g. published in 2022 or later): it would drop current faculty
# who publish rarely, selecting on productivity. The cost: Scopus's current affiliation is
# the one on a person's latest paper, so someone who left research years ago can still look
# current here.
# IF TIME: robustness, add the rule back (e.g. published in 2018 or later)

# Enough journal articles
controls[n_articles < faculty_min_articles, filtered_seed := FALSE]

# Started publishing long enough ago (drops PhD students)
controls[first_article_year > faculty_started_by, filtered_seed := FALSE]

# Recent cohorts only: first article in faculty_first_article_from or later
# IF TIME: test across time (e.g. cutoffs of 1980, 1985, 1995)
controls[first_article_year < faculty_first_article_from, filtered_seed := FALSE]


#####################################################
# PhD year and tenure proxies
#####################################################

# Settings for this section
snapshot_year <- 2026   # "today", for career age and tenure
denial_min <- 5         # leaving a job 5 to 8 years in counts as a likely tenure denial
denial_max <- 8
tenure_clock <- 8       # top departments decide tenure by 8 years after the PhD

# Hand-coded PhD years and tenure (blank = not looked up)
manual <- fread("../../data/manual_author_info.csv",
	colClasses = "character", na.strings = c("", "NA"),
	select = c("scopus_author_id", "phd_year_manual", "tenure_manual"))
manual[, phd_year_manual := as.integer(phd_year_manual)]
manual[, tenure_manual := as.integer(tenure_manual)]

controls <- merge(controls, manual, by = "scopus_author_id", all.x = TRUE)

## PhD year and career age
# LATER IF TIME: robustness, test these assignments (e.g. +- 1 year, etc.)

# Simple proxy: year of the first journal article
controls[, phd_year_proxy := first_article_year]

# Final PhD year: hand-coded if there is one, otherwise the simple proxy
controls[, phd_year := phd_year_proxy]
controls[!is.na(phd_year_manual), phd_year := phd_year_manual]

controls[, career_age := snapshot_year - phd_year]

## Tenure-denial proxy: left the FIRST INSTITUTION 5-8 years after the first article
# LATER IF TIME: robustness, test these assignments (e.g. +- 1 year, etc.)

controls[, years_at_first := last_year_at_first - phd_year_proxy]

controls[, tenure_denial_proxy := FALSE]
controls[!is.na(next_institution) & years_at_first >= denial_min & years_at_first <= denial_max,
	tenure_denial_proxy := TRUE]

# Missing if no affiliation is ever listed
controls[is.na(first_institution), tenure_denial_proxy := NA]

## Tenure-denial proxy: left the FIRST JOB 5-8 years after starting it
# LATER IF TIME: robustness, test these assignments (e.g. +- 1 year, etc.)

# First year at the next institution (the first-job start, after a grad-school spell)
next_years <- merge(panel, controls[, .(scopus_author_id, last_year_at_first)], by = "scopus_author_id")
next_years <- next_years[year > last_year_at_first, .(next_year = min(year)), by = scopus_author_id]
controls <- merge(controls, next_years, by = "scopus_author_id", all.x = TRUE)

# First-job start: after a grad-school spell, the first year at the next institution;
# otherwise the first article year
controls[grad_spell == 1, first_job_start := next_year]
controls[grad_spell == 0 & !is.na(first_institution), first_job_start := first_article_year]

# Main institution each year from the first-job start on
job_years <- merge(panel,
	controls[!is.na(first_job_start), .(scopus_author_id, first_job_institution, first_job_start)],
	by = "scopus_author_id")
job_years <- job_years[year >= first_job_start]

# First year with a different main institution = left the first job
moves <- job_years[main_institution != first_job_institution,
	.(first_move_year = min(year)), by = scopus_author_id]

# First-job end: last year before the move (last year in the data if they never moved)
job_years <- merge(job_years, moves, by = "scopus_author_id", all.x = TRUE)
job_years <- job_years[is.na(first_move_year) | year < first_move_year]
job_ends <- job_years[, .(first_job_end = max(year)), by = scopus_author_id]

controls <- merge(controls, moves, by = "scopus_author_id", all.x = TRUE)
controls <- merge(controls, job_ends, by = "scopus_author_id", all.x = TRUE)

controls[, years_at_job := first_job_end - first_job_start]

controls[, tenure_denial_inferred := FALSE]
controls[!is.na(first_move_year) & years_at_job >= denial_min & years_at_job <= denial_max,
	tenure_denial_inferred := TRUE]

# Missing if no affiliation is ever listed
controls[is.na(first_institution), tenure_denial_inferred := NA]

## Current tenure (filtered seeds only)
# LATER IF TIME: robustness, test these assignments (e.g. +- 1 year, etc.)

# Faculty still at a top department tenure_clock or more years after the PhD are almost
# always tenured; below that they count as untenured (pre-tenure, so right-censored).
# PhD year: hand-coded if there is one, otherwise the inferred one
controls[, phd_year_for_tenure := phd_year_inferred]
controls[!is.na(phd_year_manual), phd_year_for_tenure := phd_year_manual]

controls[filtered_seed == TRUE & snapshot_year - phd_year_for_tenure >= tenure_clock, tenure_inferred := 1L]
controls[filtered_seed == TRUE & snapshot_year - phd_year_for_tenure < tenure_clock, tenure_inferred := 0L]

# Final tenure: hand-coded if there is one, otherwise inferred
controls[, tenure := tenure_inferred]
controls[!is.na(tenure_manual), tenure := tenure_manual]


#####################################################
# Surname origin (filtered seeds only)
#####################################################

# Three independent raters (Claude Opus, Sonnet, Haiku) each classified the surnames of the
# filtered seeds into the IPUMS USA ancestry groups (general codes of ANCESTR1, e.g. Western
# Europe, South Asia, Other Asia), plus the specific ancestry within the group (e.g. german,
# asian_indian, chinese), following the fixed instructions in name_origin_rater_prompt.md.
# Their files: ../../data/name_origin/<tag>/origin_<rater>.csv
# The names they rate (names_<tag>.csv) are written just below. If the filtered-seed
# criteria change, the new filtered seeds need rating too (see the check further down).

## Names for the raters

# Filtered seeds' names, sorted by surname
names_to_rate <- controls[filtered_seed == TRUE, .(scopus_author_id, surname, given_name)]
setorder(names_to_rate, surname, given_name)
fwrite(names_to_rate, paste0("../../data/name_origin/", tag, "/names_", tag, ".csv"))

## Ratings

rater_files <- Sys.glob(paste0("../../data/name_origin/", tag, "/origin_*.csv"))

ratings <- data.table()
for (f in rater_files) {
	one_rater <- fread(f, colClasses = "character", na.strings = c("", "NA"))
	one_rater[, rater := sub("origin_(.*)\\.csv", "\\1", basename(f))]
	ratings <- rbind(ratings, one_rater[, .(scopus_author_id, group, ancestry, rater)])
}

## Majority vote on the IPUMS group

# Number of raters choosing each group, for each person
votes <- ratings[, .(n_votes = .N), by = .(scopus_author_id, group)]

# Most common group (ties: alphabetically first; only matters when there is no majority)
setorder(votes, scopus_author_id, -n_votes, group)
votes <- unique(votes, by = "scopus_author_id")
setnames(votes, c("group", "n_votes"), c("origin", "origin_votes"))

# No majority: fewer than two raters agree
votes[origin_votes < 2, origin := "no_majority"]

controls <- merge(controls, votes[, .(scopus_author_id, origin, origin_votes)],
	by = "scopus_author_id", all.x = TRUE)

## Specific ancestry

# Among the raters who chose the majority group, the most common ancestry
# (ties: alphabetically first)
details <- merge(ratings, votes[, .(scopus_author_id, origin)], by = "scopus_author_id")
details <- details[group == origin, .(n_votes = .N), by = .(scopus_author_id, ancestry)]
setorder(details, scopus_author_id, -n_votes, ancestry)
details <- unique(details, by = "scopus_author_id")
setnames(details, "ancestry", "origin_detail")

controls <- merge(controls, details[, .(scopus_author_id, origin_detail)],
	by = "scopus_author_id", all.x = TRUE)

## Einav & Yariv (2006) groups

# Indian, other Asian, everyone else: IPUMS's South Asia and Other Asia groups.
# (E&Y also code Jewish; IPUMS has no such ancestry.)
controls[!is.na(origin), origin_ey := "other"]
controls[origin == "south_asia", origin_ey := "indian"]
controls[origin == "other_asia", origin_ey := "other_asian"]

# Check: every filtered seed should have a rating
n_unrated <- sum(controls$filtered_seed == TRUE & is.na(controls$origin))
cat("Rater files:", length(rater_files), "| filtered seeds without an origin rating:", n_unrated, "\n")


#####################################################
# Save
#####################################################

controls <- controls[, .(scopus_author_id, surname, given_name,
	gender, gender_guesser, gender_wgnd,
	home_university, ey_top10, repec_top10, current_at_home, filtered_seed,
	n_articles, first_pub_year, first_article_year, last_pub_year, business_share,
	first_institution, next_institution, grad_spell,
	first_job_institution, phd_year_inferred,
	phd_year_proxy, phd_year_manual, phd_year, career_age,
	tenure_denial_proxy, first_job_start, first_job_end, tenure_denial_inferred,
	tenure_inferred, tenure_manual, tenure,
	origin, origin_votes, origin_detail, origin_ey)]
setorder(controls, first_article_year, scopus_author_id)

fwrite(controls, paste0("../../data/author_controls_", tag, ".csv"))

cat("Seeds:", nrow(controls), "\n")
cat("Filtered seeds:", sum(controls$filtered_seed), "\n")
cat("Gender among filtered seeds (combined, gender-guesser, WGND):\n")
print(table(controls[filtered_seed == TRUE, gender], useNA = "ifany"))
print(table(controls[filtered_seed == TRUE, gender_guesser], useNA = "ifany"))
print(table(controls[filtered_seed == TRUE, gender_wgnd], useNA = "ifany"))
cat("PhD inferred from a grad-school spell:", sum(controls$grad_spell), "\n")
cat("Surname origin among filtered seeds (IPUMS groups, E&Y groups):\n")
print(table(controls[filtered_seed == TRUE, origin], useNA = "ifany"))
print(table(controls[filtered_seed == TRUE, origin_ey], useNA = "ifany"))
