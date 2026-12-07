## ALL FILE PATHS IN SCRIPT ARE RELATIVE TO THIS SCRIPT'S FOLDER LOCATION
## Descriptive statistics for the final data product, before any analysis. Sample: seeds at
## the RePEc top-10 departments (the analysis sample; repec_top10 in author_controls.R).
## Three tables, one per category, plus one figure:
##   Table 1. Faculty: sample, career, surname initial, surname origin
##   Table 2. Papers: articles per seed, per career year, by cohort, and journals
##   Table 3. Sample construction and coverage: sample flow, paper cleaning, gender
##            coding, origin ratings, missing fields
##   Figure.  Surname initials by gender
## No collaboration patterns here (number of authors, alphabetical order, coauthors).
## Input:  ../../data/author_controls_<tag>.csv (from author_controls.R)
##         ../../data/coauthor_papers_<tag>_clean.csv, coauthor_authorships_<tag>_clean.csv
##           (from clean_papers.R)
## Output: ../../output/descriptives/desc_table*_*.csv and .tex, desc_initials_by_gender.pdf

rm(list = ls())

library(data.table)
library(stringi)

# Font (Latin Modern), colors, theme, and save_figure()
source("helpers/plot_settings.R")

# make_row(), format_table(), save_table()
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

# Journals: the "top five", and how many of the most common journals to list
top_five <- c("American Economic Review", "Econometrica", "Journal of Political Economy",
	"Quarterly Journal of Economics", "Review of Economic Studies")
n_top_journals <- 10

# Columns of Tables 1 and 2
groups <- c("Women", "Men", "Not coded", "All")

# Output folders. Tables and figures also go to the Overleaf folder, if it exists.
out_dir <- "../../output/descriptives/"
overleaf_dir <- ""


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

# Broader cohort, by decade of first article, for the per-career-year rates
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

## Articles per career year by decade of first article (median)

for (d in c("1990-1999", "2000-2009", "2010-2021")) {
	stat <- fs_both[cohort_decade == d, .(value = median(articles_per_year)), by = gender_group]
	table_papers <- rbind(table_papers, make_row(stat, groups, "Articles per career year by first article, median", d, "dec2"))
}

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

# Recent cohorts only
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


#####################################################
# Print the tables
#####################################################

cat("\n== Table 1. Faculty ==\n")
print(format_table(table_faculty))
cat("\n== Table 2. Papers ==\n")
print(format_table(table_papers))
cat("\n== Table 3. Sample construction and coverage ==\n")
print(format_table(table_coverage))
