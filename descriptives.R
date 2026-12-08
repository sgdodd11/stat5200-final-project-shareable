## ALL FILE PATHS IN SCRIPT ARE RELATIVE TO THIS SCRIPT'S FOLDER LOCATION
## Descriptive statistics for the final data product, before any analysis. Sample: seeds at
## the RePEc top-10 departments (the analysis sample; repec_top10 in author_controls.R).
## Five tables, one per category, plus one figure:
##   Table 1. Faculty: sample, career, surname initial, surname origin
##   Table 2. Papers: articles per seed, per career year, and journals
##   Table 3. Sample construction and coverage: sample flow, paper cleaning, gender
##            coding, origin ratings, missing fields
##   Table 4. Faculty by cohort (decade of first article) and gender: career, articles,
##            surname initial, surname origin
##   Table 5. Surname initial by surname origin (mean position, by gender)
##   Figure.  Surname initials by gender, with tests of whether they differ by gender
##   Numbers for the text, as LaTeX commands (desc_numbers.tex)
## No collaboration patterns here (number of authors, alphabetical order, coauthors).
## Input:  ../../data/author_controls_<tag>.csv (from author_controls.R)
##         ../../data/coauthor_papers_<tag>_clean.csv, coauthor_authorships_<tag>_clean.csv
##           (from clean_papers.R)
##         ../../data/author_gender_<tag>.csv (from infer_gender_scopus.py)
##         ../../data/name_origin/<tag>/origin_<rater>.csv (the three raters' surname origins)
##         ../../data/coauthor_papers_<tag>.csv (raw Scopus papers, for the cleaning counts)
## Output: ../../output/descriptives/desc_table*_*.csv and .tex, desc_initials_by_gender.pdf,
##         desc_numbers.tex (numbers for the text, as LaTeX commands)

rm(list = ls())

library(data.table)
library(stringi)

# Font (Latin Modern), colors, theme, and save_figure()
source("helpers/plot_settings.R")

# make_row(), format_table(), save_table(), add_number(), save_numbers()
source("helpers/table_settings.R")

# Which sample: top10 (the 13 departments in the E&Y or RePEc top 10), top5 (earlier top-5 pull), or penn (Penn pilot)
tag <- "top10"

# Paper window: 2026 is not complete yet
first_year <- 1990
last_year <- 2025

# Filtered-seed thresholds, copied from author_controls.R (for the sample-flow panel only)
faculty_max_business_share <- 0.5
faculty_min_articles <- 3
faculty_started_by <- 2021
faculty_first_article_from <- 1990

# PhD-year and tenure settings, copied from author_controls.R (for the numbers in the text only)
grad_spell_max <- 3
snapshot_year <- 2026
tenure_clock <- 8
denial_min <- 5
denial_max <- 8

# Journals: the "top five", and how many of the most common journals to list
top_five <- c("American Economic Review", "Econometrica", "Journal of Political Economy",
	"Quarterly Journal of Economics", "Review of Economic Studies")
n_top_journals <- 10

# Columns of Tables 1, 2 and 5
groups <- c("Women", "Men", "Not coded", "All")

# Columns of Table 4: cohorts by decade of first article (each split into women and men)
cohorts <- c("1990-1999", "2000-2009", "2010-2021", "All")

# Output folders. Tables and figures also go to the Overleaf folder, if it exists.
out_dir <- "../../output/descriptives/"
overleaf_dir <- "/Users/sgdodd/Library/CloudStorage/Dropbox-Penn/Stephanie Dodd/Apps/Overleaf/Stat 5200/final project/"


#####################################################
# Pull in data
#####################################################

# Data output from author_controls.R: one row per seed
controls <- fread(paste0("../../data/author_controls_", tag, ".csv"),
	colClasses = c(scopus_author_id = "character"), na.strings = c("", "NA"))

# Analysis sample: seeds at the RePEc top-10 departments. (The data also has the E&Y top-10
# departments, flagged ey_top10, for robustness checks.)
controls <- controls[repec_top10 == TRUE]

# Data output from clean_papers.R: one row per paper, and one row per author per paper
papers <- fread(paste0("../../data/coauthor_papers_", tag, "_clean.csv"),
	colClasses = c(eid = "character"), na.strings = c("", "NA"))
auth <- fread(paste0("../../data/coauthor_authorships_", tag, "_clean.csv"),
	colClasses = c(scopus_author_id = "character"), na.strings = c("", "NA"))

# Data output from infer_gender_scopus.py: gender for every author in the data (seeds and
# coauthors), from both sources, to compare them across everyone
gender_all <- fread(paste0("../../data/author_gender_", tag, ".csv"),
	colClasses = "character", na.strings = c("", "NA"),
	select = c("scopus_author_id", "gender_guesser", "gender_wgnd"))

# Surname-origin ratings from the three raters (name_origin_rater_prompt.md): one file each
rater_names <- c("opus", "sonnet", "haiku")
ratings <- data.table()
for (r in rater_names) {
	one_rater <- fread(paste0("../../data/name_origin/", tag, "/origin_", r, ".csv"),
		colClasses = "character", na.strings = c("", "NA"))
	one_rater[, rater := r]
	ratings <- rbind(ratings, one_rater[, .(scopus_author_id, group, rater)])
}

# Data output from scopus_coauthors.py: raw papers, before cleaning
papers_raw <- fread(paste0("../../data/coauthor_papers_", tag, ".csv"),
	select = c("eid", "year", "source_type", "doc_type"), na.strings = c("", "NA"))


#####################################################
# Variables for the tables
#####################################################

## Filtered seeds

fs <- controls[filtered_seed == TRUE]

# Gender group: women, men, or not coded
fs[, gender_group := "Not coded"]
fs[gender == "F", gender_group := "Women"]
fs[gender == "M", gender_group := "Men"]

# Surname initial: first letter, with accents removed ("Çelik" -> C) and in capitals
# ("de Souza" -> D). Position in the alphabet: A = 1, ..., Z = 26.
fs[, surname_ascii := stri_trans_general(surname, "Latin-ASCII")]
fs[, initial := substr(surname_ascii, 1, 1)]
fs[, initial := toupper(initial)]
fs[, initial_position := match(initial, LETTERS)]

# Cohort, by decade of first article (Table 4)
fs[, cohort_decade := "2010-2021"]
fs[first_article_year < 2010, cohort_decade := "2000-2009"]
fs[first_article_year < 2000, cohort_decade := "1990-1999"]

# Surname origin for the table: the IPUMS groups, with the smallest ones together
fs[, origin_table := "Other"]
fs[origin == "western_europe", origin_table := "Western Europe"]
fs[origin == "eastern_europe", origin_table := "Eastern Europe"]
fs[origin == "hispanic", origin_table := "Hispanic"]
fs[origin == "north_africa_sw_asia", origin_table := "North Africa and Southwest Asia"]
fs[origin == "south_asia", origin_table := "South Asia"]
fs[origin == "other_asia", origin_table := "Other Asia"]

## Journal articles in the paper window

window_eids <- papers[year >= first_year & year <= last_year, eid]

# Each filtered seed's articles in the window
seed_articles <- auth[eid %in% window_eids]
seed_articles <- seed_articles[scopus_author_id %in% fs$scopus_author_id, .(eid, scopus_author_id)]

# Number of articles per seed (0 if none in the window)
articles_per_seed <- seed_articles[, .(n_articles_window = uniqueN(eid)), by = scopus_author_id]
fs <- merge(fs, articles_per_seed, by = "scopus_author_id", all.x = TRUE)
fs[is.na(n_articles_window), n_articles_window := 0]

# Articles per career year: years from the first article to the end of the window
fs[, career_years := last_year - first_article_year + 1]
fs[, articles_per_year := n_articles_window / career_years]

## Everyone again as "All", for the total column

fs_all <- copy(fs)
fs_all[, gender_group := "All"]
fs_both <- rbind(fs, fs_all)


#####################################################
# Table 1. Faculty
#####################################################

## Sample

stat <- fs_both[, .(value = as.numeric(.N)), by = gender_group]
table_faculty <- make_row(stat, groups, "Sample", "Filtered seeds", "n")

stat <- fs_both[, .(value = .N / nrow(fs)), by = gender_group]
table_faculty <- rbind(table_faculty, make_row(stat, groups, "Sample", "Share of sample (%)", "pct"))

## Career

stat <- fs_both[, .(value = as.numeric(median(first_article_year))), by = gender_group]
table_faculty <- rbind(table_faculty, make_row(stat, groups, "Career", "First article year, median", "int"))

stat <- fs_both[, .(value = mean(career_age)), by = gender_group]
table_faculty <- rbind(table_faculty, make_row(stat, groups, "Career", "Career age (years), mean", "dec1"))

# One person has no affiliation on any paper, so no tenure proxy
stat <- fs_both[, .(value = mean(tenure == 1, na.rm = TRUE)), by = gender_group]
table_faculty <- rbind(table_faculty, make_row(stat, groups, "Career", "Tenured, inferred (%)", "pct"))

stat <- fs_both[, .(value = mean(business_share)), by = gender_group]
table_faculty <- rbind(table_faculty, make_row(stat, groups, "Career", "Papers listing a business school (%), mean", "pct"))

## Surname initial

stat <- fs_both[, .(value = mean(initial_position)), by = gender_group]
table_faculty <- rbind(table_faculty, make_row(stat, groups, "Surname initial", "Position in alphabet (A = 1), mean", "dec1"))

stat <- fs_both[, .(value = mean(initial_position <= 13)), by = gender_group]
table_faculty <- rbind(table_faculty, make_row(stat, groups, "Surname initial", "A to M (%)", "pct"))

## Surname origin: share of each column in each IPUMS group

origin_order <- c("Western Europe", "Eastern Europe", "Hispanic", "North Africa and Southwest Asia",
	"South Asia", "Other Asia", "Other")
for (o in origin_order) {
	stat <- fs_both[, .(value = mean(origin_table == o)), by = gender_group]
	table_faculty <- rbind(table_faculty, make_row(stat, groups, "Surname origin, IPUMS group (% of column)", o, "pct"))
}

save_table(table_faculty, "desc_table1_faculty", out_dir, overleaf_dir)


#####################################################
# Table 2. Papers
#####################################################

## Articles per filtered seed, 1990-2025

stat <- fs_both[, .(value = mean(n_articles_window)), by = gender_group]
table_papers <- make_row(stat, groups, "Articles per filtered seed", "Mean", "dec1")

stat <- fs_both[, .(value = as.numeric(median(n_articles_window))), by = gender_group]
table_papers <- rbind(table_papers, make_row(stat, groups, "Articles per filtered seed", "Median", "dec1"))

stat <- fs_both[, .(value = as.numeric(quantile(n_articles_window, 0.9))), by = gender_group]
table_papers <- rbind(table_papers, make_row(stat, groups, "Articles per filtered seed", "90th percentile", "dec1"))

## Articles per career year (counts grow with career length, so this compares like with like)

stat <- fs_both[, .(value = mean(articles_per_year)), by = gender_group]
table_papers <- rbind(table_papers, make_row(stat, groups, "Articles per career year", "Mean", "dec2"))

stat <- fs_both[, .(value = median(articles_per_year)), by = gender_group]
table_papers <- rbind(table_papers, make_row(stat, groups, "Articles per career year", "Median", "dec2"))

# Articles by cohort are in Table 4

## Journals

# One row per article per column: an article by two women in the sample counts once for
# women. Women + Men + Not coded can exceed All, because of articles by both.
seed_articles <- merge(seed_articles, fs[, .(scopus_author_id, gender_group)], by = "scopus_author_id")
seed_articles <- merge(seed_articles, papers[, .(eid, journal)], by = "eid")
seed_articles_all <- copy(seed_articles)
seed_articles_all[, gender_group := "All"]
group_articles <- rbind(seed_articles, seed_articles_all)
group_articles <- unique(group_articles[, .(eid, journal, gender_group)])

stat <- group_articles[, .(value = as.numeric(.N)), by = gender_group]
table_papers <- rbind(table_papers, make_row(stat, groups, "Journals", "Articles", "n"))

stat <- group_articles[, .(value = mean(journal %in% top_five)), by = gender_group]
table_papers <- rbind(table_papers, make_row(stat, groups, "Journals", "In a top-five journal (%)", "pct"))

# Most common journals overall, and the share of each column's articles in each
journal_order <- group_articles[gender_group == "All", .N, by = journal]
setorder(journal_order, -N)
for (j in journal_order$journal[1:n_top_journals]) {
	stat <- group_articles[, .(value = mean(journal == j)), by = gender_group]
	table_papers <- rbind(table_papers, make_row(stat, groups, "Most common journals (% of articles)", j, "pct"))
}

save_table(table_papers, "desc_table2_papers", out_dir, overleaf_dir)


#####################################################
# Table 3. Sample construction and coverage
#####################################################

## Sample flow: seeds -> filtered seeds

# Same criteria, in the same order, as author_controls.R. A missing value never drops
# anyone there, so it doesn't here either.
flow_panel <- "Sample construction (people)"
remaining <- copy(controls)
table_coverage <- data.table(panel = flow_panel, label = "Seeds at RePEc top-10 departments", fmt = "n", N = nrow(remaining))

# Currently listed at their home university
remaining <- remaining[is.na(current_at_home) | current_at_home == TRUE]
table_coverage <- rbind(table_coverage, data.table(panel = flow_panel, label = "Currently at home university", fmt = "n", N = nrow(remaining)))

# Mostly not in the business school
remaining <- remaining[is.na(business_share) | business_share <= faculty_max_business_share]
table_coverage <- rbind(table_coverage, data.table(panel = flow_panel, label = "At most half of papers list a business school", fmt = "n", N = nrow(remaining)))

# Enough journal articles
remaining <- remaining[is.na(n_articles) | n_articles >= faculty_min_articles]
table_coverage <- rbind(table_coverage, data.table(panel = flow_panel, label = "At least 3 journal articles", fmt = "n", N = nrow(remaining)))

# Started publishing long enough ago
remaining <- remaining[is.na(first_article_year) | first_article_year <= faculty_started_by]
table_coverage <- rbind(table_coverage, data.table(panel = flow_panel, label = "First article in 2021 or earlier", fmt = "n", N = nrow(remaining)))

# Recent cohorts only. Keep who this step drops, to describe them in the text.
cohort_dropped <- remaining[!is.na(first_article_year) & first_article_year < faculty_first_article_from]
remaining <- remaining[is.na(first_article_year) | first_article_year >= faculty_first_article_from]
table_coverage <- rbind(table_coverage, data.table(panel = flow_panel, label = "First article in 1990 or later (filtered seeds)", fmt = "n", N = nrow(remaining)))

# Check: the last step should match the filtered_seed flag
cat("Sample flow ends at", nrow(remaining), "| filtered_seed flag:", sum(controls$filtered_seed), "\n")

## Paper cleaning (clean_papers.R runs on the whole pull, all 13 departments)

cleaning_panel <- "Paper cleaning (papers)"
n_raw <- nrow(papers_raw)
n_articles_raw <- nrow(papers_raw[doc_type == "Article" & source_type == "Journal"])
n_clean <- nrow(papers)
n_window <- length(window_eids)
n_with_fs <- uniqueN(seed_articles$eid)

table_coverage <- rbind(table_coverage, data.table(panel = cleaning_panel, label = "Scopus records, all 13 departments", fmt = "n", N = n_raw))
table_coverage <- rbind(table_coverage, data.table(panel = cleaning_panel, label = "Journal articles", fmt = "n", N = n_articles_raw))
table_coverage <- rbind(table_coverage, data.table(panel = cleaning_panel, label = "After dropping duplicate copies", fmt = "n", N = n_clean))
table_coverage <- rbind(table_coverage, data.table(panel = cleaning_panel, label = paste0("Published ", first_year, "-", last_year), fmt = "n", N = n_window))
table_coverage <- rbind(table_coverage, data.table(panel = cleaning_panel, label = "With at least one filtered seed as author", fmt = "n", N = n_with_fs))

## Gender coding (filtered seeds)

# Hand-coded genders are counted under gender-guesser (they override both sources)
gender_panel <- "Gender coding (filtered seeds)"
n_guesser <- fs[!is.na(gender_guesser), .N]
n_wgnd_only <- fs[is.na(gender_guesser) & !is.na(gender_wgnd), .N]
n_not_coded <- fs[is.na(gender), .N]

# Where both sources code someone, how often do they agree?
both_sources <- fs[!is.na(gender_guesser) & !is.na(gender_wgnd)]
gender_agreement <- mean(both_sources$gender_guesser == both_sources$gender_wgnd)

table_coverage <- rbind(table_coverage, data.table(panel = gender_panel, label = "Coded by gender-guesser", fmt = "n", N = n_guesser))
table_coverage <- rbind(table_coverage, data.table(panel = gender_panel, label = "Coded by WGND only", fmt = "n", N = n_wgnd_only))
table_coverage <- rbind(table_coverage, data.table(panel = gender_panel, label = "Not coded", fmt = "n", N = n_not_coded))
table_coverage <- rbind(table_coverage, data.table(panel = gender_panel, label = "Sources agree where both code (%)", fmt = "pct", N = gender_agreement))

## Surname origin ratings (filtered seeds)

origin_panel <- "Surname origin ratings (filtered seeds)"
table_coverage <- rbind(table_coverage, data.table(panel = origin_panel, label = "All three raters agree", fmt = "n", N = fs[origin_votes == 3, .N]))
table_coverage <- rbind(table_coverage, data.table(panel = origin_panel, label = "Two of three agree", fmt = "n", N = fs[origin_votes == 2, .N]))
table_coverage <- rbind(table_coverage, data.table(panel = origin_panel, label = "Rated unknown", fmt = "n", N = fs[origin == "unknown", .N]))

## Missing fields

missing_panel <- "Missing fields"
fs_papers <- papers[eid %in% seed_articles$eid]
table_coverage <- rbind(table_coverage, data.table(panel = missing_panel, label = "Filtered seeds' articles without a DOI", fmt = "n", N = sum(is.na(fs_papers$doi))))
table_coverage <- rbind(table_coverage, data.table(panel = missing_panel, label = "Filtered seeds' articles without a journal", fmt = "n", N = sum(is.na(fs_papers$journal))))
table_coverage <- rbind(table_coverage, data.table(panel = missing_panel, label = "Filtered seeds with no affiliation on any paper", fmt = "n", N = fs[is.na(first_institution), .N]))

save_table(table_coverage, "desc_table3_coverage", out_dir, overleaf_dir)


#####################################################
# Table 4. Faculty by cohort and gender
#####################################################

# Same as Table 1, but one pair of columns (women, men) per cohort (decade of first
# article). People with no coded gender are left out. The sample is current faculty, so
# differences across cohorts mix who entered with who stayed.

## Women and men only, and everyone again as "All", for the total columns

fs_coded <- fs[gender_group != "Not coded"]
fs_coded_all <- copy(fs_coded)
fs_coded_all[, cohort_decade := "All"]
fs_cohort <- rbind(fs_coded, fs_coded_all)

# Column of each person: cohort and gender, e.g. "1990-1999 | Women"
fs_cohort[, cohort_gender := paste(cohort_decade, gender_group, sep = " | ")]

# Columns in order: women then men, within each cohort
cohort_columns <- c()
for (d in cohorts) {
	cohort_columns <- c(cohort_columns, paste(d, c("Women", "Men"), sep = " | "))
}

## Sample

stat <- fs_cohort[, .(value = as.numeric(.N)), by = cohort_gender]
table_cohort <- make_row(stat, cohort_columns, "Sample", "Filtered seeds", "n")

# Women's and men's shares of each cohort (so the Women column is the share female)
fs_cohort[, cohort_size := .N, by = cohort_decade]
stat <- fs_cohort[, .(value = .N / cohort_size[1]), by = cohort_gender]
table_cohort <- rbind(table_cohort, make_row(stat, cohort_columns, "Sample", "Share of cohort (%)", "pct"))

## Career

stat <- fs_cohort[, .(value = as.numeric(median(first_article_year))), by = cohort_gender]
table_cohort <- rbind(table_cohort, make_row(stat, cohort_columns, "Career", "First article year, median", "int"))

stat <- fs_cohort[, .(value = mean(career_age)), by = cohort_gender]
table_cohort <- rbind(table_cohort, make_row(stat, cohort_columns, "Career", "Career age (years), mean", "dec1"))

# No tenure row: the older cohorts are tenured by construction of the tenure rule

## Articles, 1990-2025

stat <- fs_cohort[, .(value = mean(n_articles_window)), by = cohort_gender]
table_cohort <- rbind(table_cohort, make_row(stat, cohort_columns, "Articles", "Per filtered seed, mean", "dec1"))

stat <- fs_cohort[, .(value = as.numeric(median(n_articles_window))), by = cohort_gender]
table_cohort <- rbind(table_cohort, make_row(stat, cohort_columns, "Articles", "Per filtered seed, median", "dec1"))

stat <- fs_cohort[, .(value = mean(articles_per_year)), by = cohort_gender]
table_cohort <- rbind(table_cohort, make_row(stat, cohort_columns, "Articles", "Per career year, mean", "dec2"))

stat <- fs_cohort[, .(value = median(articles_per_year)), by = cohort_gender]
table_cohort <- rbind(table_cohort, make_row(stat, cohort_columns, "Articles", "Per career year, median", "dec2"))

## Surname initial

stat <- fs_cohort[, .(value = mean(initial_position)), by = cohort_gender]
table_cohort <- rbind(table_cohort, make_row(stat, cohort_columns, "Surname initial", "Position in alphabet (A = 1), mean", "dec1"))

stat <- fs_cohort[, .(value = mean(initial_position <= 13)), by = cohort_gender]
table_cohort <- rbind(table_cohort, make_row(stat, cohort_columns, "Surname initial", "A to M (%)", "pct"))

## Surname origin: share of each column in each IPUMS group

for (o in origin_order) {
	stat <- fs_cohort[, .(value = mean(origin_table == o)), by = cohort_gender]
	table_cohort <- rbind(table_cohort, make_row(stat, cohort_columns, "Surname origin, IPUMS group (% of column)", o, "pct"))
}

save_table(table_cohort, "desc_table4_cohorts", out_dir, overleaf_dir)


#####################################################
# Table 5. Surname initial by surname origin
#####################################################

# One row per IPUMS group, one column per gender (as in Table 1)

## Mean position in the alphabet

table_origin <- data.table()
for (o in origin_order) {
	stat <- fs_both[origin_table == o, .(value = mean(initial_position)), by = gender_group]
	table_origin <- rbind(table_origin, make_row(stat, groups, "Position in alphabet (A = 1), mean", o, "dec1"))
}

## Number of filtered seeds behind each mean

for (o in origin_order) {
	stat <- fs_both[origin_table == o, .(value = as.numeric(.N)), by = gender_group]
	table_origin <- rbind(table_origin, make_row(stat, groups, "Filtered seeds", o, "n"))
}

# A group with nobody in it has 0 people (its mean stays a dash)
for (g in groups) {
	table_origin[panel == "Filtered seeds" & is.na(get(g)), (g) := 0]
}

save_table(table_origin, "desc_table5_initial_by_origin", out_dir, overleaf_dir)


#####################################################
# Figure. Surname initials by gender
#####################################################

# Share of women and of men with each initial
initial_shares <- fs[gender_group %in% c("Women", "Men"), .N, by = .(initial, gender_group)]
initial_shares[, share := N / sum(N), by = gender_group]

# Letters no woman (or no man) has get a zero, so every bar has the same width
all_pairs <- CJ(initial = unique(initial_shares$initial), gender_group = c("Women", "Men"))
initial_shares <- merge(all_pairs, initial_shares, by = c("initial", "gender_group"), all.x = TRUE)
initial_shares[is.na(share), share := 0]
initial_shares[, gender_group := factor(gender_group, levels = c("Women", "Men"))]

fig_initials <- ggplot(initial_shares, aes(x = initial, y = share, fill = gender_group))
fig_initials <- fig_initials + geom_col(position = position_dodge(width = 0.8), width = 0.75)
fig_initials <- fig_initials + scale_fill_manual(values = c(Women = color_women, Men = color_men), name = NULL)
fig_initials <- fig_initials + scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.05)))
fig_initials <- fig_initials + labs(x = "Surname initial", y = "Share of filtered seeds (within gender)")
fig_initials <- fig_initials + theme_paper
save_figure(fig_initials, "desc_initials_by_gender.pdf", out_dir, overleaf_dir)


## Tests: do women's and men's initials differ?

# Women's and men's initial positions (A = 1)
position_women <- fs[gender_group == "Women", initial_position]
position_men <- fs[gender_group == "Men", initial_position]

# Difference in means (t-test) and in distributions (Kolmogorov-Smirnov, alphabet as ordered)
p_ttest <- t.test(position_women, position_men)$p.value
p_ks <- suppressWarnings(ks.test(position_women, position_men)$p.value)

# Independence of initial and gender (letters as categories). Simulated p-value, because
# many letters have few people.
chisq_draws <- 10000
set.seed(5200)
coded <- fs[gender_group %in% c("Women", "Men")]
p_chisq <- chisq.test(table(coded$initial, coded$gender_group),
	simulate.p.value = TRUE, B = chisq_draws)$p.value

# Most common initials, among the people in the figure (coded gender)
initial_counts <- coded[, .N, by = initial]
setorder(initial_counts, -N)


#####################################################
# Numbers for the text (desc_numbers.tex)
#####################################################

# Each number becomes a LaTeX command, e.g. \filteredAuthorCount -> 770. Shares are
# percents without the percent sign (write \womenSharePct\% in the text).
numbers <- data.table(name = character(), value = character())

## Sample construction

numbers <- add_number(numbers, "seedCount", nrow(controls), "n")
numbers <- add_number(numbers, "filteredAuthorCount", nrow(fs), "n")
numbers <- add_number(numbers, "filteredPaperCount", n_with_fs, "n")
numbers <- add_number(numbers, "rawRecordCount", n_raw, "n")
numbers <- add_number(numbers, "journalArticleCount", n_articles_raw, "n")
numbers <- add_number(numbers, "duplicateCopyCount", n_articles_raw - n_clean, "n")
numbers <- add_number(numbers, "windowArticleCount", n_window, "n")
numbers <- add_number(numbers, "nonArticlePct", 1 - n_articles_raw / n_raw, "pct")
numbers <- add_number(numbers, "noDoiPct", mean(is.na(fs_papers$doi)), "pct")

# Sample flow: before and after the article-count rule (the largest drop)
numbers <- add_number(numbers, "beforeMinArticlesCount", table_coverage[label == "At most half of papers list a business school", N], "n")
numbers <- add_number(numbers, "afterMinArticlesCount", table_coverage[label == "At least 3 journal articles", N], "n")
numbers <- add_number(numbers, "minArticles", faculty_min_articles, "int")

## Filtered-seed criteria and the 1990 rule

numbers <- add_number(numbers, "filterCriteriaCount", 5, "int")
numbers <- add_number(numbers, "cohortCutoffYear", faculty_first_article_from, "int")

# People the 1990 rule drops who pass every other criterion: when they started, and whether
# they still publish
numbers <- add_number(numbers, "cohortDroppedCount", nrow(cohort_dropped), "n")
numbers <- add_number(numbers, "cohortDroppedPreSeventyPct", mean(cohort_dropped$first_article_year < 1970), "pct")
numbers <- add_number(numbers, "cohortDroppedSeventiesEightiesPct", mean(cohort_dropped$first_article_year >= 1970), "pct")
numbers <- add_number(numbers, "cohortDroppedRecentPubPct", mean(cohort_dropped$last_pub_year >= 2022, na.rm = TRUE), "pct")

## Gender

numbers <- add_number(numbers, "womenCount", fs[gender_group == "Women", .N], "n")
numbers <- add_number(numbers, "menCount", fs[gender_group == "Men", .N], "n")
numbers <- add_number(numbers, "genderNotCodedCount", fs[gender_group == "Not coded", .N], "n")
numbers <- add_number(numbers, "womenSharePct", fs[gender_group == "Women", .N] / nrow(fs), "pct")
numbers <- add_number(numbers, "genderGuesserCount", n_guesser, "n")
numbers <- add_number(numbers, "genderWgndOnlyCount", n_wgnd_only, "n")
numbers <- add_number(numbers, "genderCodedCount", fs[!is.na(gender), .N], "n")

# gender-guesser alone: who it codes, and who it leaves blank
numbers <- add_number(numbers, "guesserWomenCount", fs[gender_guesser == "F", .N], "n")
numbers <- add_number(numbers, "guesserMenCount", fs[gender_guesser == "M", .N], "n")
numbers <- add_number(numbers, "guesserBlankCount", fs[is.na(gender_guesser), .N], "n")
guesser_blank <- fs[is.na(gender_guesser)]
numbers <- add_number(numbers, "guesserBlankAsiaPct", mean(guesser_blank$origin %in% c("south_asia", "other_asia")), "pct")

# Not coded by either source: surname origin
not_coded <- fs[is.na(gender)]
numbers <- add_number(numbers, "notCodedOtherAsiaPct", mean(not_coded$origin == "other_asia"), "pct")
numbers <- add_number(numbers, "notCodedSouthAsiaPct", mean(not_coded$origin == "south_asia"), "pct")

# The two sources compared across every author in the data (seeds and coauthors)
both_all <- gender_all[!is.na(gender_guesser) & !is.na(gender_wgnd)]
numbers <- add_number(numbers, "genderAllAuthorsCount", nrow(gender_all), "n")
numbers <- add_number(numbers, "genderBothSourcesCount", nrow(both_all), "n")
numbers <- add_number(numbers, "genderSourcesDisagreeCount", sum(both_all$gender_guesser != both_all$gender_wgnd), "n")

## Career (all filtered seeds)

numbers <- add_number(numbers, "firstArticleYearMedian", median(fs$first_article_year), "int")
numbers <- add_number(numbers, "careerAgeMean", mean(fs$career_age), "dec1")
numbers <- add_number(numbers, "tenuredPct", mean(fs$tenure == 1, na.rm = TRUE), "pct")

## PhD year and tenure rules (settings), and how often each rule applies

numbers <- add_number(numbers, "gradSpellMaxYears", grad_spell_max, "int")
numbers <- add_number(numbers, "tenureClockYears", tenure_clock, "int")
numbers <- add_number(numbers, "tenureCutoffYear", snapshot_year - tenure_clock, "int")
numbers <- add_number(numbers, "denialMinYears", denial_min, "int")
numbers <- add_number(numbers, "denialMaxYears", denial_max, "int")
numbers <- add_number(numbers, "gradSpellPct", mean(fs$grad_spell == 1), "pct")
numbers <- add_number(numbers, "tenureDenialPct", mean(fs$tenure_denial_inferred == TRUE, na.rm = TRUE), "pct")

## Surname initial (figure and its notes)

numbers <- add_number(numbers, "initialMeanWomen", mean(position_women), "dec1")
numbers <- add_number(numbers, "initialMeanMen", mean(position_men), "dec1")
numbers <- add_number(numbers, "initialMedianWomen", median(position_women), "int")
numbers <- add_number(numbers, "initialMedianMen", median(position_men), "int")
numbers <- add_number(numbers, "initialSdWomen", sd(position_women), "dec1")
numbers <- add_number(numbers, "initialSdMen", sd(position_men), "dec1")
numbers <- add_number(numbers, "initialAtoMPctWomen", mean(position_women <= 13), "pct")
numbers <- add_number(numbers, "initialAtoMPctMen", mean(position_men <= 13), "pct")

# How much one person moves a letter's share among women (percentage points)
numbers <- add_number(numbers, "oneWomanSharePct", 1 / length(position_women), "pct")
numbers <- add_number(numbers, "initialTtestP", p_ttest, "dec2")
numbers <- add_number(numbers, "initialKsP", p_ks, "dec2")
numbers <- add_number(numbers, "initialChisqP", p_chisq, "dec2")
numbers <- add_number(numbers, "initialChisqDraws", chisq_draws, "n")
numbers <- add_number(numbers, "topInitialOne", initial_counts$initial[1], "text")
numbers <- add_number(numbers, "topInitialOneCount", initial_counts$N[1], "n")
numbers <- add_number(numbers, "topInitialTwo", initial_counts$initial[2], "text")
numbers <- add_number(numbers, "topInitialTwoCount", initial_counts$N[2], "n")
numbers <- add_number(numbers, "topInitialThree", initial_counts$initial[3], "text")
numbers <- add_number(numbers, "topInitialThreeCount", initial_counts$N[3], "n")

## Papers

numbers <- add_number(numbers, "articlesPerSeedMedian", median(fs$n_articles_window), "dec1")
numbers <- add_number(numbers, "articlesPerYearMedian", median(fs$articles_per_year), "dec2")
numbers <- add_number(numbers, "topFivePct", group_articles[gender_group == "All", mean(journal %in% top_five)], "pct")
numbers <- add_number(numbers, "topFivePctWomen", group_articles[gender_group == "Women", mean(journal %in% top_five)], "pct")
numbers <- add_number(numbers, "topFivePctMen", group_articles[gender_group == "Men", mean(journal %in% top_five)], "pct")

## Surname origin ratings

numbers <- add_number(numbers, "ratersAllAgreeCount", fs[origin_votes == 3, .N], "n")
numbers <- add_number(numbers, "ratersTwoAgreeCount", fs[origin_votes == 2, .N], "n")
numbers <- add_number(numbers, "ratersNoMajorityCount", fs[origin == "no_majority", .N], "n")

# Agreement between each pair of raters on the IPUMS group, among the filtered seeds:
# share agreeing, and Cohen's kappa (agreement beyond what chance would give)
fs_ratings <- ratings[scopus_author_id %in% fs$scopus_author_id]
wide <- dcast(fs_ratings, scopus_author_id ~ rater, value.var = "group")
rater_pairs <- list(c("opus", "sonnet"), c("opus", "haiku"), c("sonnet", "haiku"))
pair_agree <- c()
pair_kappa <- c()
for (pair in rater_pairs) {
	first <- wide[[pair[1]]]
	second <- wide[[pair[2]]]
	both_levels <- union(first, second)
	cross <- table(factor(first, both_levels), factor(second, both_levels))
	observed <- sum(diag(cross)) / sum(cross)
	expected <- sum(rowSums(cross) * colSums(cross)) / sum(cross)^2
	pair_agree <- c(pair_agree, observed)
	pair_kappa <- c(pair_kappa, (observed - expected) / (1 - expected))
}
numbers <- add_number(numbers, "raterAgreeMinPct", min(pair_agree), "pct")
numbers <- add_number(numbers, "raterAgreeMaxPct", max(pair_agree), "pct")
numbers <- add_number(numbers, "raterKappaMin", min(pair_kappa), "dec2")
numbers <- add_number(numbers, "raterKappaMax", max(pair_kappa), "dec2")

## Surname origin groups (E&Y version: South Asia = "Indian", Other Asia, everyone else)

numbers <- add_number(numbers, "originSouthAsiaCount", fs[origin == "south_asia", .N], "n")
numbers <- add_number(numbers, "originOtherAsiaCount", fs[origin == "other_asia", .N], "n")
numbers <- add_number(numbers, "originWesternEuropePct", mean(fs$origin == "western_europe"), "pct")

save_numbers(numbers, "desc_numbers", out_dir, overleaf_dir)


#####################################################
# Print the tables
#####################################################

cat("\n== Table 1. Faculty ==\n")
print(format_table(table_faculty))
cat("\n== Table 2. Papers ==\n")
print(format_table(table_papers))
cat("\n== Table 3. Sample construction and coverage ==\n")
print(format_table(table_coverage))
