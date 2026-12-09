## ALL FILE PATHS IN SCRIPT ARE RELATIVE TO THIS SCRIPT'S FOLDER LOCATION
## Main analysis: does a later surname initial change how economists collaborate, and does
## the effect differ by gender? Sample: filtered seeds at the RePEc top-10 departments, one
## row per person, outcomes built from their journal articles published 1990-2025.
##   Primary outcomes, how much people collaborate:
##     mean number of coauthors per paper (team size top-coded at the 99th percentile),
##     share of papers solo-authored, share of papers
##     with large teams (large_team_min or more authors)
##   Primary outcomes, whom people collaborate with (multi-author papers only):
##     share of coauthors who are women, share of coauthors at a RePEc top-10 university
##     when the paper was published
##   Byline position (multi-author papers only), for the first stage of the
##     instrumental-variables strategy, not an outcome: average relative position,
##     0 = first, 100 = last
##   Secondary outcomes (multi-author papers only):
##     intentional alphabetical ordering (Waltman 2012), how often the person is listed first
##     when alphabetical order would not put them first (1 = as often as a random order),
##     excess share of coauthors whose initial comes after the person's
## Input:  ../../data/author_controls_<tag>.csv (from author_controls.R)
##         ../../data/coauthor_papers_<tag>_clean.csv, coauthor_authorships_<tag>_clean.csv
##           (from clean_papers.R)
##         ../../data/author_gender_<tag>.csv (from infer_gender_scopus.py)
##         ../../data/department_affiliations.csv (Scopus affiliation IDs of each university)
##         ../../data/affiliation_crosswalk_<tag>.csv (from author_controls.R)
## Output: ../../output/main/main_table_means.csv and .tex (outcome means by gender and initial group)
##         main_means_primary.pdf, main_means_secondary.pdf (outcome means by initial group and gender, with 95% CIs
##           and women-vs-men t-tests), main_table_gender_tests.csv and .tex (the t-tests)
##         main_table_primary.csv and .tex, main_table_secondary.csv and .tex (regressions)
##         main_table_first_stage.csv and .tex (first stage of the instrumental-variables strategy)
##         main_numbers.tex (numbers for the text, as LaTeX commands)
##         ../../data/analysis_people_<tag>.csv (one row per person with every outcome, for robustness.R)

rm(list = ls())

library(data.table)
library(stringi)

# make_row(), save_table(), add_number(), save_numbers()
source("helpers/table_settings.R")

# robust_vcov(), format_coef(), format_p()
source("helpers/regression_settings.R")

# Font (Latin Modern), colors, theme, and save_figure()
source("helpers/plot_settings.R")

# Several panels side by side in one figure
library(patchwork)

# Which sample: top10 (the 13 departments in the E&Y or RePEc top 10), top5 (earlier top-5 pull), or penn (Penn pilot)
tag <- "top10"

# Paper window: 2026 is not complete yet
first_year <- 1990
last_year <- 2025

# A "large team": this many authors or more
large_team_min <- 4

# Team size is top-coded at this percentile of people's papers before averaging, so a few
# very large papers (up to 100 authors) don't dominate a person's mean number of coauthors.
# The raw version is kept for the appendix.
team_size_top_percentile <- 0.99

# Top universities for the coauthor outcome: the RePEc top 10 (as in author_controls.R)
repec_top10 <- c("Harvard", "MIT", "Berkeley", "UChicago", "Stanford", "Princeton", "Yale",
	"NYU", "Columbia", "Brown")

# Output folders. Tables also go to the Overleaf folder, if it exists.
out_dir <- "../../output/main/"
overleaf_dir <- "/Users/sgdodd/Library/CloudStorage/Dropbox-Penn/Stephanie Dodd/Apps/Overleaf/Stat 5200/final project/"

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)


#####################################################
# Pull in data
#####################################################

# Data output from author_controls.R: one row per seed
controls <- fread(paste0("../../data/author_controls_", tag, ".csv"),
	colClasses = c(scopus_author_id = "character"), na.strings = c("", "NA"))

# Analysis sample: filtered seeds at the RePEc top-10 departments
people <- controls[repec_top10 == TRUE & filtered_seed == TRUE]

# Data output from clean_papers.R: one row per paper, and one row per author per paper
papers <- fread(paste0("../../data/coauthor_papers_", tag, "_clean.csv"),
	colClasses = c(eid = "character"), na.strings = c("", "NA"),
	select = c("eid", "year", "n_authors"))
auth <- fread(paste0("../../data/coauthor_authorships_", tag, "_clean.csv"),
	colClasses = "character", na.strings = c("", "NA"),
	select = c("eid", "scopus_author_id", "author_seq", "surname", "afids"))

# Data output from infer_gender_scopus.py: gender for every author in the data
gender_all <- fread(paste0("../../data/author_gender_", tag, ".csv"),
	colClasses = "character", na.strings = c("", "NA"),
	select = c("scopus_author_id", "gender"))

# Scopus affiliation IDs of each university (main ID, business school, ...)
depts <- fread("../../data/department_affiliations.csv",
	colClasses = "character", na.strings = c("", "NA"))

# Data output from author_controls.R: Scopus affiliation ID -> institution, with a
# university's schools and departments folded into the university
crosswalk <- fread(paste0("../../data/affiliation_crosswalk_", tag, ".csv"),
	colClasses = "character", na.strings = c("", "NA"))


#####################################################
# Variables for each person
#####################################################

# Surname initial, as in descriptives.R: first letter, accents removed, in capitals.
# Position in the alphabet: A = 1, ..., Z = 26.
people[, surname_ascii := stri_trans_general(surname, "Latin-ASCII")]
people[, initial := substr(surname_ascii, 1, 1)]
people[, initial := toupper(initial)]
people[, initial_position := match(initial, LETTERS)]

# Initial centered at M (13), so the coefficient on female is the gender gap in the middle
# of the alphabet; the slopes don't change
people[, initial_centered := initial_position - 13]

# Female: 1 for women, 0 for men, missing if gender is not coded
people[gender == "F", female := 1]
people[gender == "M", female := 0]

# Surname origin as a factor, with Western Europe (the largest group) as the base
people[, origin_factor := relevel(factor(origin), ref = "western_europe")]

# Cohort: decade of first article (as in descriptives.R)
people[, cohort_decade := "2010-2021"]
people[first_article_year < 2010, cohort_decade := "2000-2009"]
people[first_article_year < 2000, cohort_decade := "1990-1999"]

# Initial groups for the robustness checks (and the checks below)
people[, initial_group2 := "A-M"]
people[initial_position >= 14, initial_group2 := "N-Z"]
people[, initial_group3 := "A-H"]
people[initial_position >= 9, initial_group3 := "I-Q"]
people[initial_position >= 18, initial_group3 := "R-Z"]


#####################################################
# Each person's papers
#####################################################

# Journal articles in the paper window
papers[, year := as.integer(year)]
papers[, n_authors := as.integer(n_authors)]
papers <- papers[year >= first_year & year <= last_year]

# One row per person per paper
person_papers <- auth[scopus_author_id %in% people$scopus_author_id & eid %in% papers$eid,
	.(eid, scopus_author_id)]
person_papers <- unique(person_papers)
person_papers <- merge(person_papers, papers[, .(eid, n_authors)], by = "eid")


#####################################################
# Primary outcomes: how much people collaborate
#####################################################

# Top-coded team size: papers above the cutoff count as having the cutoff's number of authors
team_size_cap <- quantile(person_papers$n_authors, team_size_top_percentile, type = 1)
person_papers[, n_authors_capped := pmin(n_authors, team_size_cap)]
cat("Team size top-coded at", team_size_cap, "authors;", sum(person_papers$n_authors > team_size_cap),
	"of", nrow(person_papers), "papers are above it\n")

# Per paper: number of coauthors (top-coded and raw), solo, large team
person_papers[, n_coauthors := n_authors_capped - 1]
person_papers[, n_coauthors_raw := n_authors - 1]
person_papers[, solo := as.integer(n_authors == 1)]
person_papers[, large_team := as.integer(n_authors >= large_team_min)]

# Per person: averages over all their papers (each paper counts once)
how_much <- person_papers[, .(n_papers = .N,
	mean_coauthors = mean(n_coauthors),
	mean_coauthors_raw = mean(n_coauthors_raw),
	share_solo = mean(solo),
	share_large_team = mean(large_team)),
	by = scopus_author_id]

people <- merge(people, how_much, by = "scopus_author_id", all.x = TRUE)


#####################################################
# Primary outcomes: whom people collaborate with
#####################################################

## Coauthors on each multi-author paper

# One row per person x paper x coauthor (everyone else on the paper, faculty or not)
multi_papers <- person_papers[n_authors > 1, .(eid, scopus_author_id)]
setnames(multi_papers, "scopus_author_id", "person_id")
coauthors <- merge(multi_papers, auth[, .(eid, scopus_author_id, afids)], by = "eid",
	allow.cartesian = TRUE)
coauthors <- coauthors[scopus_author_id != person_id]

## Coauthor gender

coauthors <- merge(coauthors, gender_all, by = "scopus_author_id", all.x = TRUE)
coauthors[gender == "F", coauthor_female := 1]
coauthors[gender == "M", coauthor_female := 0]

## Coauthor at a RePEc top-10 university when the paper was published

# Affiliation IDs of the top-10 universities: every ID on the department list (main ID,
# business school, arts and sciences, ...), plus IDs the crosswalk folds into one of them
# (e.g. a university's economics department, when Scopus gives it its own ID)
top_ids <- depts[university %in% repec_top10, afid]
top_names <- depts[university %in% repec_top10 & unit_type == "main", affiliation_name]
top_ids <- union(top_ids, crosswalk[institution %in% top_names, afid])

# One row per coauthor x affiliation listed on the paper (several are separated by ";")
coauthor_affs <- coauthors[!is.na(afids), .(afid = strsplit(afids, ";")[[1]]),
	by = .(person_id, eid, scopus_author_id)]

# At a top-10 university if any affiliation they list on the paper is one
coauthor_top <- coauthor_affs[, .(coauthor_top10 = as.integer(any(afid %in% top_ids))),
	by = .(person_id, eid, scopus_author_id)]
coauthors <- merge(coauthors, coauthor_top, by = c("person_id", "eid", "scopus_author_id"), all.x = TRUE)

## Per paper, then per person

# Each paper's share of coauthors who are women (among coded) and at a top-10 university
# (among those listing an affiliation). Averaging per paper first gives each paper equal
# weight, so large teams don't dominate a person's average.
paper_shares <- coauthors[, .(share_female = mean(coauthor_female, na.rm = TRUE),
	share_top10 = mean(coauthor_top10, na.rm = TRUE)),
	by = .(person_id, eid)]

# NaN = no coauthor on that paper with a coded gender (or with an affiliation)
paper_shares[is.nan(share_female), share_female := NA]
paper_shares[is.nan(share_top10), share_top10 := NA]

whom <- paper_shares[, .(share_coauthors_female = mean(share_female, na.rm = TRUE),
	share_coauthors_top10 = mean(share_top10, na.rm = TRUE)),
	by = person_id]
whom[is.nan(share_coauthors_female), share_coauthors_female := NA]
whom[is.nan(share_coauthors_top10), share_coauthors_top10 := NA]
setnames(whom, "person_id", "scopus_author_id")

people <- merge(people, whom, by = "scopus_author_id", all.x = TRUE)


#####################################################
# Byline position (instrumental-variables first stage, not an outcome)
#####################################################

# Under the alphabetical norm a later initial puts a person later in the byline almost
# mechanically, so position is not an outcome here; it is the endogenous variable of the
# instrumental-variables strategy at the bottom of the script.

# Relative byline position on each multi-author paper: (position - 1) / (n - 1), so 0 is
# first and 1 is last at any team size (raw position would rise with team size). Averaged
# over the person's multi-author papers, each paper counted once.
own_positions <- merge(person_papers[n_authors > 1, .(eid, scopus_author_id, n_authors)],
	auth[, .(eid, scopus_author_id, own_seq = as.integer(author_seq))],
	by = c("eid", "scopus_author_id"))
own_positions <- unique(own_positions, by = c("eid", "scopus_author_id"))
own_positions[, relative_position := (own_seq - 1) / (n_authors - 1)]

where_listed <- own_positions[!is.na(relative_position), .(byline_position = mean(relative_position)),
	by = scopus_author_id]

people <- merge(people, where_listed, by = "scopus_author_id", all.x = TRUE)


#####################################################
# Secondary outcomes: author order and partner choice
#####################################################

## Sort key for alphabetical order: the full surname, accents removed, lower case, letters
## only ("de Souza" -> "desouza", "Çelik" -> "celik")

auth[, sort_key := stri_trans_general(surname, "Latin-ASCII")]
auth[, sort_key := tolower(sort_key)]
auth[, sort_key := gsub("[^a-z]", "", sort_key)]
auth[sort_key == "", sort_key := NA]
auth[, position := as.integer(author_seq)]

# Every author on each person's multi-author papers, in byline order. Papers where any
# author has no usable surname are dropped, since their order can't be checked.
bylines <- auth[eid %in% multi_papers$eid, .(eid, scopus_author_id, position, sort_key)]
bylines[, any_missing := any(is.na(sort_key)), by = eid]
bylines <- bylines[any_missing == FALSE]
setorder(bylines, eid, position)

## Per paper: alphabetical or not, and the chance a random order would be

# Alphabetical: surnames in byline order never go backwards
paper_order <- bylines[, .(n = .N, alphabetical = as.integer(!is.unsorted(sort_key))), by = eid]

# Chance: a random order is alphabetical with probability 1/n!, or (product over sets of
# identical surnames of their size!)/n!, since identical surnames can go in any order
ties <- bylines[, .(tie_size = .N), by = .(eid, sort_key)]
ties <- ties[, .(tie_orders = prod(factorial(tie_size))), by = eid]
paper_order <- merge(paper_order, ties, by = "eid")
paper_order[, chance := tie_orders / factorial(n)]

# Waltman (2012): (a - c) / (1 - c) estimates the probability the authors chose alphabetical
# order. Papers where every surname is identical (c = 1) say nothing and are dropped.
paper_order <- paper_order[chance < 1]
paper_order[, intentional := (alphabetical - chance) / (1 - chance)]

## Intentional alphabetical ordering, per person (in percentage points)

person_order <- merge(multi_papers, paper_order[, .(eid, n, intentional)], by = "eid")
order_outcome <- person_order[, .(intentional_alph_pp = 100 * mean(intentional)), by = person_id]

## Listed first when alphabetical order would not put them first

# The person's own sort key and byline position on each paper, and the paper's earliest key
own <- merge(multi_papers, bylines[, .(eid, person_id = scopus_author_id, own_key = sort_key, own_position = position)],
	by = c("eid", "person_id"))
earliest <- bylines[, .(earliest_key = min(sort_key)), by = eid]
own <- merge(own, earliest, by = "eid")
own <- merge(own, paper_order[, .(eid, n)], by = "eid")

# Not alphabetically first: some coauthor's surname comes strictly before theirs
own <- own[own_key > earliest_key]

# Score n if listed first, 0 if not: a random order puts them first with probability 1/n,
# so the score averages 1 under random ordering at any team size, and 0 under strict
# alphabetical order
own[, first_score := n * as.integer(own_position == 1)]
first_outcome <- own[, .(first_when_not_alph_first = mean(first_score)), by = person_id]

## Partner choice: coauthors whose initial comes after the person's

# Initials of every distinct author in the data (the pool coauthors could come from)
pool <- unique(auth[!is.na(sort_key), .(scopus_author_id, pool_initial = toupper(substr(sort_key, 1, 1)))],
	by = "scopus_author_id")
pool_counts <- pool[, .N, by = pool_initial]

# Expected share later for each initial: among pool authors with a different initial, the
# share whose initial comes after it
expected <- data.table(initial = LETTERS)
for (i in seq_along(LETTERS)) {
	n_later <- pool_counts[pool_initial > LETTERS[i], sum(N)]
	n_earlier <- pool_counts[pool_initial < LETTERS[i], sum(N)]
	expected$expected_later[i] <- n_later / (n_later + n_earlier)
}

# Each paper's share of coauthors with a later initial, among coauthors with a different
# initial; then averaged over the person's papers (each paper counts once)
partners <- merge(coauthors[, .(person_id, eid, scopus_author_id)], pool, by = "scopus_author_id")
partners <- merge(partners, people[, .(person_id = scopus_author_id, initial)], by = "person_id")
partners <- partners[pool_initial != initial]
partners[, later := as.integer(pool_initial > initial)]
paper_later <- partners[, .(share_later = mean(later)), by = .(person_id, eid)]
partner_outcome <- paper_later[, .(share_later_coauthors = mean(share_later)), by = person_id]

# Minus the expected share for the person's initial (in percentage points)
partner_outcome <- merge(partner_outcome, people[, .(person_id = scopus_author_id, initial)], by = "person_id")
partner_outcome <- merge(partner_outcome, expected, by = "initial")
partner_outcome[, excess_later_coauthors_pp := 100 * (share_later_coauthors - expected_later)]

## Add to each person

secondary <- merge(order_outcome, first_outcome, by = "person_id", all = TRUE)
secondary <- merge(secondary, partner_outcome[, .(person_id, excess_later_coauthors_pp)], by = "person_id", all = TRUE)
setnames(secondary, "person_id", "scopus_author_id")
people <- merge(people, secondary, by = "scopus_author_id", all.x = TRUE)


#####################################################
# Table: outcome means by gender and initial group
#####################################################

# People with a coded gender; one pair of columns (women, men) per initial group, so women
# and men with similar initials sit side by side. Column names "Top | Sub" give a two-level
# header (helpers/table_settings.R). Letter ranges use LaTeX's en dash ("A--H").
coded <- people[!is.na(female)]
coded[, gender_group := "Women"]
coded[female == 0, gender_group := "Men"]
coded[, group_label := sub("-", "--", initial_group3)]
coded[, column := paste(group_label, gender_group, sep = " | ")]

means_columns <- c()
for (d in c("A--H", "I--Q", "R--Z")) {
	means_columns <- c(means_columns, paste(d, c("Women", "Men"), sep = " | "))
}

## Sample

stat <- coded[, .(value = as.numeric(.N)), by = column]
table_means <- make_row(stat, means_columns, "Sample", "Filtered seeds", "n")

## How much people collaborate

stat <- coded[, .(value = mean(mean_coauthors)), by = column]
table_means <- rbind(table_means, make_row(stat, means_columns, "How much they collaborate", "Coauthors per paper, mean", "dec2"))

stat <- coded[, .(value = mean(share_solo)), by = column]
table_means <- rbind(table_means, make_row(stat, means_columns, "How much they collaborate", "Solo-authored papers (%)", "pct"))

stat <- coded[, .(value = mean(share_large_team)), by = column]
table_means <- rbind(table_means, make_row(stat, means_columns, "How much they collaborate",
	paste0("Papers with ", large_team_min, " or more authors (%)"), "pct"))

## Whom people collaborate with

stat <- coded[, .(value = mean(share_coauthors_female, na.rm = TRUE)), by = column]
table_means <- rbind(table_means, make_row(stat, means_columns, "Whom they collaborate with", "Coauthors who are women (%)", "pct"))

stat <- coded[, .(value = mean(share_coauthors_top10, na.rm = TRUE)), by = column]
table_means <- rbind(table_means, make_row(stat, means_columns, "Whom they collaborate with", "Coauthors at a top-10 university (%)", "pct"))

save_table(table_means, "main_table_means", out_dir, overleaf_dir)


#####################################################
# Figure and t-tests: women vs men within each initial group
#####################################################

# Raw means (no controls), with 95% confidence intervals, and a Welch t-test of women vs
# men within each initial group. Shares in percent.

# One row per person per outcome
figure_outcomes <- c("mean_coauthors", "share_solo", "share_large_team",
	"share_coauthors_female", "share_coauthors_top10")
figure_names <- c("Coauthors per paper", "Solo-authored papers (%)",
	paste0("Papers with ", large_team_min, "+ authors (%)"), "Coauthors who are women (%)",
	"Coauthors at a top-10 university (%)")

long <- melt(coded, id.vars = c("scopus_author_id", "gender_group", "group_label"),
	measure.vars = figure_outcomes, variable.name = "outcome", value.name = "value")
long <- long[!is.na(value)]

# Shares in percent
long[outcome != "mean_coauthors", value := 100 * value]

# Outcome names for the panels, in order
long[, outcome_name := factor(figure_names[match(outcome, figure_outcomes)], levels = figure_names)]
long[, gender_group := factor(gender_group, levels = c("Women", "Men"))]

## Means and 95% confidence intervals

bars <- long[, .(mean = mean(value), se = sd(value) / sqrt(.N), n = .N),
	by = .(outcome, outcome_name, group_label, gender_group)]
bars[, ci_low := mean - qt(0.975, n - 1) * se]
bars[, ci_high := mean + qt(0.975, n - 1) * se]

## t-tests: women vs men, within each outcome and initial group

gender_tests <- data.table()
for (o in figure_outcomes) {
	for (d in c("A--H", "I--Q", "R--Z")) {
		women <- long[outcome == o & group_label == d & gender_group == "Women", value]
		men <- long[outcome == o & group_label == d & gender_group == "Men", value]
		test <- t.test(women, men)
		one <- data.table(outcome = o, group_label = d,
			difference = mean(women) - mean(men), p_value = test$p.value)
		gender_tests <- rbind(gender_tests, one)
	}
}
gender_tests[, outcome_name := factor(figure_names[match(outcome, figure_outcomes)], levels = figure_names)]

# Label over each pair of bars: the p-value, placed just above the higher confidence
# interval (by 9% of the panel's height)
label_heights <- bars[, .(top = max(ci_high)), by = .(outcome, group_label)]
panel_heights <- bars[, .(panel_top = max(ci_high)), by = outcome]
label_heights <- merge(label_heights, panel_heights, by = "outcome")
label_heights[, label_y := top + 0.09 * panel_top]
gender_tests <- merge(gender_tests, label_heights[, .(outcome, group_label, label_y)],
	by = c("outcome", "group_label"))
gender_tests[, label := sprintf("p = %.2f", p_value)]
gender_tests[p_value < 0.01, label := "p < 0.01"]

## Figures: one for how much people collaborate, one for whom they collaborate with

# Each panel's title and y-axis label
panel_titles <- c(mean_coauthors = "Coauthors per paper",
	share_solo = "Solo-authorship rates",
	share_large_team = paste0(large_team_min, "+ authorship rates"),
	share_coauthors_female = "Women coauthor rates",
	share_coauthors_top10 = "Top-10 coauthor rates")
panel_y_labels <- c(mean_coauthors = "Number of coauthors",
	share_solo = "Percentage solo-authored",
	share_large_team = paste0("Percentage ", large_team_min, "+ authored"),
	share_coauthors_female = "Percentage of coauthors\nwho are women",
	share_coauthors_top10 = "Percentage of coauthors\nat a top-10 university")

# One panel: bars by initial group and gender, 95% confidence intervals, and the
# women-vs-men p-value over each pair. Text slightly larger than the default theme.
make_means_panel <- function(o) {
	fig <- ggplot(bars[outcome == o], aes(x = group_label, y = mean, fill = gender_group))
	fig <- fig + geom_col(position = position_dodge(width = 0.8), width = 0.75)
	fig <- fig + geom_errorbar(aes(ymin = ci_low, ymax = ci_high),
		position = position_dodge(width = 0.8), width = 0.2, linewidth = 0.3)
	fig <- fig + geom_text(data = gender_tests[outcome == o],
		aes(x = group_label, y = label_y, label = label),
		inherit.aes = FALSE, family = plot_font, size = 3.3)
	fig <- fig + scale_x_discrete(labels = c("A--H" = "A–H", "I--Q" = "I–Q", "R--Z" = "R–Z"))
	fig <- fig + scale_fill_manual(values = c(Women = color_women, Men = color_men), name = NULL)
	fig <- fig + scale_y_continuous(expand = expansion(mult = c(0, 0.16)))
	fig <- fig + labs(title = panel_titles[[o]], x = "Surname initial", y = panel_y_labels[[o]])
	fig <- fig + theme_paper
	fig <- fig + theme(text = element_text(size = 13))
	fig <- fig + theme(plot.title = element_text(size = 13, hjust = 0.5))
	fig <- fig + theme(panel.grid = element_blank())
	fig <- fig + theme(axis.line = element_line(colour = "black", linewidth = 0.3))
	fig <- fig + theme(axis.ticks = element_line(colour = "black", linewidth = 0.3))
	return(fig)
}

# Panels side by side, with one legend for the whole figure, at the bottom (patchwork)
make_means_figure <- function(outcomes) {
	panels <- list()
	for (o in outcomes) {
		panels[[o]] <- make_means_panel(o)
	}
	fig <- wrap_plots(panels, nrow = 1)
	fig <- fig + plot_layout(guides = "collect")
	fig <- fig & theme(legend.position = "bottom")
	return(fig)
}

fig_how_much <- make_means_figure(c("mean_coauthors", "share_solo", "share_large_team"))
save_figure(fig_how_much, "main_means_primary.pdf", out_dir, overleaf_dir, width = 9, height = 3.8)

fig_whom <- make_means_figure(c("share_coauthors_female", "share_coauthors_top10"))
save_figure(fig_whom, "main_means_secondary.pdf", out_dir, overleaf_dir, width = 7, height = 3.8)

## Table of the t-tests: difference (women minus men), p-value underneath in brackets

table_tests <- data.table()
for (j in seq_along(figure_outcomes)) {
	estimate_row <- data.table(panel = "Women minus men", label = figure_names[j], fmt = "text")
	p_row <- data.table(panel = "Women minus men", label = "", fmt = "text")
	for (d in c("A--H", "I--Q", "R--Z")) {
		one <- gender_tests[outcome == figure_outcomes[j] & group_label == d]
		estimate_row[, (d) := paste0(format_coef(one$difference), stars(one$p_value))]
		p_row[, (d) := sprintf("[%.2f]", one$p_value)]
	}
	table_tests <- rbind(table_tests, estimate_row, p_row)
}
save_table(table_tests, "main_table_gender_tests", out_dir, overleaf_dir)
print(gender_tests[, .(outcome, group_label, difference, p_value)], digits = 3)


#####################################################
# Regressions: primary outcomes
#####################################################

# Y = a + b initial + g female + d (female x initial) + origin FE + cohort FE, for people
# with a coded gender. b is the effect of one letter later for men, b + d for women.

# Shares (and byline position) in percentage points, so coefficients read as points per letter
people[, byline_position_pp := 100 * byline_position]
people[, share_solo_pp := 100 * share_solo]
people[, share_large_team_pp := 100 * share_large_team]
people[, share_coauthors_female_pp := 100 * share_coauthors_female]
people[, share_coauthors_top10_pp := 100 * share_coauthors_top10]

# Heteroskedasticity-robust (HC1) standard errors: robust_vcov() in helpers/regression_settings.R

# Results tables (primary outcomes, secondary outcomes): one column per outcome. Every
# regression has the same rows, so each covariate is one line across the table. Standard
# errors in the row under each estimate.
row_labels <- c("Initial: men", "", "Initial: women", "", "Female $\\times$ initial", "",
	"Female (at M)", "", "Origin fixed effects", "Cohort fixed effects",
	"Mean of outcome", "$R^2$", "$N$")
# Unlabeled panels (see table_settings.R): coefficients, then a rule, then the rest
row_panels <- c(rep("_coefficients", 8), rep("_fit", 5))
table_rows <- data.table(panel = row_panels, label = row_labels, fmt = "text")

# One outcome's regression: its column of the table, and its estimates for the numbers in
# the text. An outcome not built yet gets a column of dashes.
estimate_outcome <- function(y) {
	if (!y %in% names(people)) {
		cells <- c(rep("--", 8), "", "", "--", "--", "--")
		return(list(cells = cells, estimates = data.table()))
	}

	data_y <- people[!is.na(female) & !is.na(get(y))]

	reg <- lm(as.formula(paste(y, "~ initial_centered * female + origin_factor + factor(cohort_decade)")), data = data_y)
	b <- coef(reg)
	V <- robust_vcov(reg)

	# Effect for women: b + d, with its variance from both coefficients and their covariance
	b_women <- b["initial_centered"] + b["initial_centered:female"]
	se_women <- sqrt(V["initial_centered", "initial_centered"] + V["initial_centered:female", "initial_centered:female"]
		+ 2 * V["initial_centered", "initial_centered:female"])

	estimates <- c(b["initial_centered"], b_women, b["initial_centered:female"], b["female"])
	ses <- c(sqrt(V["initial_centered", "initial_centered"]), se_women,
		sqrt(V["initial_centered:female", "initial_centered:female"]), sqrt(V["female", "female"]))

	# p-values and 95% confidence intervals from the t distribution with the regression's
	# residual degrees of freedom
	df_resid <- reg$df.residual
	p_values <- 2 * pt(-abs(estimates / ses), df_resid)
	t_crit <- qt(0.975, df_resid)

	# Table cells: each estimate with its significance stars, the SE underneath
	cells <- c()
	for (e in seq_along(estimates)) {
		cells <- c(cells, paste0(format_coef(estimates[e]), stars(p_values[e])), sprintf("(%.3f)", ses[e]))
	}
	cells <- c(cells, "Yes", "Yes", sub("^-", "\\\\ensuremath{-}", sprintf("%.2f", mean(data_y[[y]]))),
		sprintf("%.3f", summary(reg)$r.squared), format_number(nrow(data_y), "n"))

	estimates_kept <- data.table(outcome = y, term = c("men", "women", "interaction", "female"),
		estimate = estimates, se = ses, p = p_values, low = estimates - t_crit * ses,
		high = estimates + t_crit * ses, n = nrow(data_y))

	return(list(cells = cells, estimates = estimates_kept))
}

## Primary outcomes

primary_outcomes <- c("mean_coauthors", "share_solo_pp", "share_large_team_pp",
	"share_coauthors_female_pp", "share_coauthors_top10_pp")
primary_columns <- c("How much they collaborate | Coauthors \\\\ per paper",
	"How much they collaborate | Solo (%)",
	paste0("How much they collaborate | ", large_team_min, "+ authors (%)"),
	"Whom they collaborate with | Women (%)",
	"Whom they collaborate with | Top-10 (%)")

table_primary <- copy(table_rows)
results <- data.table()
for (j in seq_along(primary_outcomes)) {
	one <- estimate_outcome(primary_outcomes[j])
	table_primary[, (primary_columns[j]) := one$cells]
	results <- rbind(results, one$estimates)
}

save_table(table_primary, "main_table_primary", out_dir, overleaf_dir, align = "c", column_numbers = TRUE)

## Secondary outcomes

secondary_outcomes <- c("intentional_alph_pp", "first_when_not_alph_first", "excess_later_coauthors_pp")
secondary_columns <- c("Intentional \\\\ alphabetical (%)", "Listed first \\\\ (1 = random)",
	"Later-initial \\\\ coauthors, excess (%)")

table_secondary <- copy(table_rows)
for (j in seq_along(secondary_outcomes)) {
	one <- estimate_outcome(secondary_outcomes[j])
	table_secondary[, (secondary_columns[j]) := one$cells]
	results <- rbind(results, one$estimates)
}

save_table(table_secondary, "main_table_secondary", out_dir, overleaf_dir, align = "c", column_numbers = TRUE)
print(results, digits = 3)


#####################################################
# Save the person-level data (for robustness.R)
#####################################################

# One row per filtered seed: controls, every outcome, and the number of papers
fwrite(people, paste0("../../data/analysis_people_", tag, ".csv"))


#####################################################
# Numbers for the text (main_numbers.tex)
#####################################################

# Each number becomes a LaTeX command, e.g. \teamSizeCap. In the document,
# \input{main_numbers.tex} next to the other numbers files.
numbers <- data.table(name = character(), value = character())

## Top-coding of team size

numbers <- add_number(numbers, "teamSizeCap", team_size_cap, "n")
numbers <- add_number(numbers, "teamSizeCappedCount", sum(person_papers$n_authors > team_size_cap), "n")
numbers <- add_number(numbers, "personPaperCount", nrow(person_papers), "n")
numbers <- add_number(numbers, "largeTeamMin", large_team_min, "n")

## Women-vs-men t-tests within each initial group (raw means figures)

# Command names: gap + outcome + group, e.g. \gapTopCoauthRZ (size of the women-men gap,
# without its sign, so the text states the direction in words) and \gapTopCoauthRZP (its
# p-value). Shares in percentage points with one decimal; coauthors with two.
test_names <- c(mean_coauthors = "Coauthors", share_solo = "Solo", share_large_team = "LargeTeam",
	share_coauthors_female = "WomenCoauth", share_coauthors_top10 = "TopCoauth")
group_names <- c("A--H" = "AH", "I--Q" = "IQ", "R--Z" = "RZ")

numbers <- add_number(numbers, "genderTestCount", nrow(gender_tests), "n")
for (i in seq_len(nrow(gender_tests))) {
	name <- paste0("gap", test_names[[gender_tests$outcome[i]]], group_names[[gender_tests$group_label[i]]])
	gap_fmt <- "dec1"
	if (gender_tests$outcome[i] == "mean_coauthors") {
		gap_fmt <- "dec2"
	}
	numbers <- add_number(numbers, name, abs(gender_tests$difference[i]), gap_fmt)
	p_text <- sprintf("%.2f", gender_tests$p_value[i])
	if (gender_tests$p_value[i] < 0.01) {
		p_text <- "\\ensuremath{<}0.01"
	}
	numbers <- add_number(numbers, paste0(name, "P"), p_text, "text")
}

## Regressions (main_table_primary, main_table_secondary)

# Command names: reg + outcome + term + statistic, e.g. \regAlphMenCoef, \regAlphMenSe,
# \regAlphMenP, \regAlphMenLow and \regAlphMenHigh (95% confidence interval). Same three
# decimals as the tables. Terms: Men, Women (the initial's effect), Inter (female x
# initial), Female (female at M).
# Plus the change from A to Z (25 letters) for men and women, with its 95% confidence
# interval: \regAlphMenAtoZ, \regAlphMenAtoZLow, \regAlphMenAtoZHigh. One decimal (two for
# coauthors per paper and listed first).
reg_names <- c(byline_position_pp = "Position", mean_coauthors = "Coauthors", share_solo_pp = "Solo", share_large_team_pp = "LargeTeam",
	share_coauthors_female_pp = "WomenCoauth", share_coauthors_top10_pp = "TopCoauth",
	intentional_alph_pp = "Alph", first_when_not_alph_first = "First",
	excess_later_coauthors_pp = "Later")
term_names <- c(men = "Men", women = "Women", interaction = "Inter", female = "Female")
letters_a_to_z <- 25

for (i in seq_len(nrow(results))) {
	name <- paste0("reg", reg_names[[results$outcome[i]]], term_names[[results$term[i]]])
	numbers <- add_number(numbers, paste0(name, "Coef"), format_coef(results$estimate[i]), "text")
	numbers <- add_number(numbers, paste0(name, "Se"), sprintf("%.3f", results$se[i]), "text")
	numbers <- add_number(numbers, paste0(name, "P"), format_p(results$p[i]), "text")
	numbers <- add_number(numbers, paste0(name, "Low"), format_coef(results$low[i]), "text")
	numbers <- add_number(numbers, paste0(name, "High"), format_coef(results$high[i]), "text")

	if (results$term[i] %in% c("men", "women")) {
		a_to_z_fmt <- "%.1f"
		if (results$outcome[i] %in% c("mean_coauthors", "first_when_not_alph_first")) {
			a_to_z_fmt <- "%.2f"
		}
		a_to_z <- letters_a_to_z * c(results$estimate[i], results$low[i], results$high[i])
		a_to_z <- sub("^-", "\\\\ensuremath{-}", sprintf(a_to_z_fmt, a_to_z))
		numbers <- add_number(numbers, paste0(name, "AtoZ"), a_to_z[1], "text")
		numbers <- add_number(numbers, paste0(name, "AtoZLow"), a_to_z[2], "text")
		numbers <- add_number(numbers, paste0(name, "AtoZHigh"), a_to_z[3], "text")
	}
}

# The instrumental-variables numbers are added at the bottom of the script, which saves
# main_numbers.tex


#####################################################
# Checks
#####################################################

outcomes <- c("mean_coauthors", "share_solo", "share_large_team",
	"share_coauthors_female", "share_coauthors_top10")

# How many people have each outcome
print(people[, lapply(.SD, function(x) sum(!is.na(x))), .SDcols = outcomes])

# Outcome means by gender and initial group (three groups)
check <- people[!is.na(female), lapply(.SD, mean, na.rm = TRUE),
	by = .(female, initial_group3), .SDcols = outcomes]
setorder(check, female, initial_group3)
print(check, digits = 3)


#####################################################
# Instrumental variables: first stage
#####################################################

# The planned strategy: the surname initial instruments average byline position, which
# then explains career outcomes (e.g. tenure). Only the first stage is estimated, to check
# relevance; the second stage is not run. Separately for men and women:
#   position = pi initial + origin FE + cohort FE, HC1 standard errors
# With one instrument, the first-stage F is the squared robust t-statistic of pi.

# Conventional threshold for a weak instrument (Staiger and Stock 1997)
weak_f_threshold <- 10

first_stage <- data.table()
for (g in c("men", "women")) {
	data_g <- people[female == as.integer(g == "women") & !is.na(byline_position_pp)]
	reg <- lm(byline_position_pp ~ initial_centered + origin_factor + factor(cohort_decade), data = data_g)
	V <- robust_vcov(reg)
	estimate <- coef(reg)[["initial_centered"]]
	se <- sqrt(V["initial_centered", "initial_centered"])
	p_value <- 2 * pt(-abs(estimate / se), reg$df.residual)
	first_stage <- rbind(first_stage, data.table(gender = g, estimate = estimate, se = se,
		p = p_value, f_stat = (estimate / se)^2, mean_position = mean(data_g$byline_position_pp),
		r_squared = summary(reg)$r.squared, n = nrow(data_g)))
}
print(first_stage, digits = 3)

## Table: a column for men and one for women, laid out like the main results tables

first_stage_labels <- c("Initial", "", "Origin fixed effects", "Cohort fixed effects",
	"Mean of position", "First-stage $F$", "$R^2$", "$N$")
first_stage_panels <- c(rep("_coefficients", 2), rep("_fit", 6))
table_first_stage <- data.table(panel = first_stage_panels, label = first_stage_labels, fmt = "text")
for (g in c("men", "women")) {
	r <- first_stage[gender == g]
	table_first_stage[, (ifelse(g == "men", "Men", "Women")) := c(
		paste0(format_coef(r$estimate), stars(r$p)), sprintf("(%.3f)", r$se), "Yes", "Yes",
		sprintf("%.2f", r$mean_position), sprintf("%.2f", r$f_stat), sprintf("%.3f", r$r_squared),
		format_number(r$n, "n"))]
}
save_table(table_first_stage, "main_table_first_stage", out_dir, overleaf_dir,
	title = "DV: Average Byline \\\\ Position (0--100)", align = "c", column_numbers = TRUE)

## Numbers for the text

# Command names: ivFirstStage + statistic + gender, e.g. \ivFirstStageCoefMen (points per
# letter), \ivFirstStageSeMen, \ivFirstStagePMen, \ivFirstStageAtoZMen (the change from A to
# Z, 25 letters), \ivFirstStageFMen, \ivFirstStageMeanMen (mean position), \ivFirstStageCountMen
# (N); plus the two thresholds
gender_names <- c(men = "Men", women = "Women")
for (i in seq_len(nrow(first_stage))) {
	g <- gender_names[[first_stage$gender[i]]]
	numbers <- add_number(numbers, paste0("ivFirstStageCoef", g), format_coef(first_stage$estimate[i]), "text")
	numbers <- add_number(numbers, paste0("ivFirstStageSe", g), sprintf("%.3f", first_stage$se[i]), "text")
	numbers <- add_number(numbers, paste0("ivFirstStageP", g), format_p(first_stage$p[i]), "text")
	numbers <- add_number(numbers, paste0("ivFirstStageAtoZ", g), letters_a_to_z * first_stage$estimate[i], "dec1")
	numbers <- add_number(numbers, paste0("ivFirstStageF", g), first_stage$f_stat[i], "dec1")
	numbers <- add_number(numbers, paste0("ivFirstStageMean", g), first_stage$mean_position[i], "dec1")
	numbers <- add_number(numbers, paste0("ivFirstStageCount", g), first_stage$n[i], "n")
}

# Thresholds: the conventional rule of thumb (Staiger and Stock 1997), and the first-stage F
# needed for a valid 5% t-test with one instrument (Lee et al. 2022)
numbers <- add_number(numbers, "ivWeakThreshold", weak_f_threshold, "int")
numbers <- add_number(numbers, "ivTfThreshold", 104.7, "dec1")


#####################################################
# Instrumental variables: second stage
#####################################################

# Outcome: left the first job 5 to 8 years after starting it (tenure_denial_inferred from
# author_controls.R), a proxy for being denied tenure. Not tenure itself: the tenure
# variable there is set by years since the PhD, and everyone in the sample reached a top-10
# department. In percentage points, so coefficients read as points per point of position.
people[, left_first_job_pp := 100 * as.integer(tenure_denial_inferred)]

# The window, as set in author_controls.R
departure_min <- 5
departure_max <- 8

# Shared right-hand side: origin and cohort fixed effects, as in the first stage
iv_controls <- "origin_factor + factor(cohort_decade)"

# Separately for men and women, on people with both position and the outcome:
#   OLS:           outcome on position
#   reduced form:  outcome on the initial
#   2SLS:          outcome on position, instrumented by the initial
# HC1 standard errors throughout
second_stage <- data.table()
for (g in c("men", "women")) {
	data_g <- people[female == as.integer(g == "women") & !is.na(byline_position_pp) & !is.na(left_first_job_pp)]

	reg_ols <- lm(as.formula(paste("left_first_job_pp ~ byline_position_pp +", iv_controls)), data = data_g)
	ols <- robust_coefs(reg_ols)["byline_position_pp", ]

	reg_reduced <- lm(as.formula(paste("left_first_job_pp ~ initial_centered +", iv_controls)), data = data_g)
	reduced <- robust_coefs(reg_reduced)["initial_centered", ]

	reg_first <- lm(as.formula(paste("byline_position_pp ~ initial_centered +", iv_controls)), data = data_g)
	first <- robust_coefs(reg_first)["initial_centered", ]

	iv <- iv_2sls(data_g, "left_first_job_pp", "byline_position_pp", "initial_centered", iv_controls)

	second_stage <- rbind(second_stage, data.table(gender = g,
		ols = ols["Estimate"], ols_se = ols["Std. Error"], ols_p = ols["Pr(>|t|)"],
		reduced = reduced["Estimate"], reduced_se = reduced["Std. Error"], reduced_p = reduced["Pr(>|t|)"],
		iv = iv$estimate, iv_se = iv$se, iv_p = iv$p, iv_df = iv$df,
		first_f = (first["Estimate"] / first["Std. Error"])^2,
		mean_outcome = mean(data_g$left_first_job_pp), n = nrow(data_g)))
}
print(second_stage, digits = 3)

## Table: a column per model, (1) 2SLS, (2) OLS, (3) reduced form; men and women in rows

# Model names over column numbers; what each model regresses on is in the table notes
second_columns <- c("2SLS | (1)", "OLS | (2)", "Reduced form | (3)")
men <- second_stage[gender == "men"]
women <- second_stage[gender == "women"]

# One row per gender: each model's estimate with stars, and the SEs underneath
model_cells <- function(r) {
	estimates <- c(paste0(format_coef(r$iv), stars(r$iv_p)), paste0(format_coef(r$ols), stars(r$ols_p)),
		paste0(format_coef(r$reduced), stars(r$reduced_p)))
	ses <- c(sprintf("(%.3f)", r$iv_se), sprintf("(%.3f)", r$ols_se), sprintf("(%.3f)", r$reduced_se))
	return(list(estimates = estimates, ses = ses))
}
cells_men <- model_cells(men)
cells_women <- model_cells(women)

# Rows that are the same in every model
same <- function(x) {
	return(rep(x, 3))
}

second_rows <- list(
	list("_coefficients", "Men", cells_men$estimates),
	list("_coefficients", "", cells_men$ses),
	list("_coefficients", "Women", cells_women$estimates),
	list("_coefficients", "", cells_women$ses),
	list("_fit", "Origin fixed effects", same("Yes")),
	list("_fit", "Cohort fixed effects", same("Yes")),
	list("_fit", "Mean of outcome, men", same(sprintf("%.2f", men$mean_outcome))),
	list("_fit", "Mean of outcome, women", same(sprintf("%.2f", women$mean_outcome))),
	list("_fit", "First-stage $F$, men", c(sprintf("%.2f", men$first_f), "", "")),
	list("_fit", "First-stage $F$, women", c(sprintf("%.2f", women$first_f), "", "")),
	list("_fit", "$N$, men", same(format_number(men$n, "n"))),
	list("_fit", "$N$, women", same(format_number(women$n, "n"))))

table_second_stage <- data.table()
for (row in second_rows) {
	one <- data.table(panel = row[[1]], label = row[[2]], fmt = "text")
	for (j in seq_along(second_columns)) {
		one[, (second_columns[j]) := row[[3]][j]]
	}
	table_second_stage <- rbind(table_second_stage, one)
}
save_table(table_second_stage, "main_table_second_stage", out_dir, overleaf_dir,
	title = "DV: Left First Job Within \\\\ Tenure Window (\\%)", align = "c", top_rules = FALSE)

## Numbers for the text

# The outcome: the window, and the share leaving for men and women (\departureShareMen)
numbers <- add_number(numbers, "departureMin", departure_min, "int")
numbers <- add_number(numbers, "departureMax", departure_max, "int")

# Command names: iv + model + statistic + gender, e.g. \ivSecondCoefMen, \ivSecondSeMen,
# \ivSecondPMen, \ivSecondLowMen, \ivSecondHighMen (95% confidence interval); \ivReducedCoefMen;
# \ivOlsCoefMen. Plus \ivSecondTenMen: the implied effect of being listed 10 points later
for (i in seq_len(nrow(second_stage))) {
	r <- second_stage[i]
	g <- gender_names[[r$gender]]
	numbers <- add_number(numbers, paste0("departureShare", g), r$mean_outcome, "dec1")
	numbers <- add_number(numbers, paste0("ivSecondCount", g), r$n, "n")

	t_crit <- qt(0.975, r$iv_df)
	numbers <- add_number(numbers, paste0("ivSecondCoef", g), format_coef(r$iv), "text")
	numbers <- add_number(numbers, paste0("ivSecondSe", g), sprintf("%.3f", r$iv_se), "text")
	numbers <- add_number(numbers, paste0("ivSecondP", g), format_p(r$iv_p), "text")
	numbers <- add_number(numbers, paste0("ivSecondLow", g), format_coef(r$iv - t_crit * r$iv_se), "text")
	numbers <- add_number(numbers, paste0("ivSecondHigh", g), format_coef(r$iv + t_crit * r$iv_se), "text")
	numbers <- add_number(numbers, paste0("ivSecondTen", g), sub("^-", "\\\\ensuremath{-}", sprintf("%.1f", 10 * r$iv)), "text")

	numbers <- add_number(numbers, paste0("ivReducedCoef", g), format_coef(r$reduced), "text")
	numbers <- add_number(numbers, paste0("ivReducedSe", g), sprintf("%.3f", r$reduced_se), "text")
	numbers <- add_number(numbers, paste0("ivReducedP", g), format_p(r$reduced_p), "text")

	numbers <- add_number(numbers, paste0("ivOlsCoef", g), format_coef(r$ols), "text")
	numbers <- add_number(numbers, paste0("ivOlsSe", g), sprintf("%.3f", r$ols_se), "text")
	numbers <- add_number(numbers, paste0("ivOlsP", g), format_p(r$ols_p), "text")
}

save_numbers(numbers, "main_numbers", out_dir, overleaf_dir)
