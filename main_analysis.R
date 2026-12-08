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
##         main_numbers.tex (numbers for the text, as LaTeX commands)

rm(list = ls())

library(data.table)
library(stringi)

# make_row(), save_table(), add_number(), save_numbers()
source("helpers/table_settings.R")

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

# Estimates: three decimals, with a proper minus sign in LaTeX, in text or math
format_coef <- function(x) {
	printed <- sprintf("%.3f", x)
	printed <- sub("^-", "\\\\ensuremath{-}", printed)
	return(printed)
}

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
		estimate_row[, (d) := format_coef(one$difference)]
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

# Shares in percentage points, so coefficients read as points per letter
people[, share_solo_pp := 100 * share_solo]
people[, share_large_team_pp := 100 * share_large_team]
people[, share_coauthors_female_pp := 100 * share_coauthors_female]
people[, share_coauthors_top10_pp := 100 * share_coauthors_top10]

# Heteroskedasticity-robust (HC1) variance matrix of a regression's coefficients
robust_vcov <- function(reg) {
	X <- model.matrix(reg)
	u <- residuals(reg)
	n <- nrow(X)
	k <- ncol(X)
	bread <- solve(crossprod(X))
	meat <- crossprod(X * u)
	vcov_hc1 <- bread %*% meat %*% bread * n / (n - k)
	return(vcov_hc1)
}

# Results tables (primary outcomes, secondary outcomes): one column per outcome. Every
# regression has the same rows, so each covariate is one line across the table. Standard
# errors in the row under each estimate.
row_labels <- c("Initial: men", "", "Initial: women", "", "Female $\\times$ initial", "",
	"Female (at M)", "", "Origin fixed effects", "Cohort fixed effects",
	"Mean of outcome", "Filtered seeds", "$R^2$")
row_panels <- c(rep("Coefficients", 8), rep("Specification", 2), rep("Fit", 3))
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

	cells <- c()
	for (e in seq_along(estimates)) {
		cells <- c(cells, format_coef(estimates[e]), sprintf("(%.3f)", ses[e]))
	}
	cells <- c(cells, "Yes", "Yes", sub("^-", "\\\\ensuremath{-}", sprintf("%.2f", mean(data_y[[y]]))),
		format_number(nrow(data_y), "n"), sprintf("%.3f", summary(reg)$r.squared))

	# p-values and 95% confidence intervals from the t distribution with the regression's
	# residual degrees of freedom
	df_resid <- reg$df.residual
	p_values <- 2 * pt(-abs(estimates / ses), df_resid)
	t_crit <- qt(0.975, df_resid)

	# Joint test that the initial has no effect for men or women (initial and interaction
	# both zero), robust Wald F. With intentional ordering as the outcome, this is the
	# first-stage F of the instrumental-variables strategy.
	initial_terms <- c("initial_centered", "initial_centered:female")
	b_initial <- b[initial_terms]
	joint_f <- as.numeric(t(b_initial) %*% solve(V[initial_terms, initial_terms]) %*% b_initial) / 2

	estimates_kept <- data.table(outcome = y, term = c("men", "women", "interaction", "female"),
		estimate = estimates, se = ses, p = p_values, low = estimates - t_crit * ses,
		high = estimates + t_crit * ses, n = nrow(data_y), joint_f = joint_f)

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

save_table(table_primary, "main_table_primary", out_dir, overleaf_dir, align = "c")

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

save_table(table_secondary, "main_table_secondary", out_dir, overleaf_dir, align = "c")
print(results, digits = 3)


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

# p-values: two decimals, or "<0.01"
format_p <- function(p) {
	if (p < 0.01) {
		return("\\ensuremath{<}0.01")
	}
	return(sprintf("%.2f", p))
}

# Command names: reg + outcome + term + statistic, e.g. \regAlphMenCoef, \regAlphMenSe,
# \regAlphMenP, \regAlphMenLow and \regAlphMenHigh (95% confidence interval). Same three
# decimals as the tables. Terms: Men, Women (the initial's effect), Inter (female x
# initial), Female (female at M).
# Plus the change from A to Z (25 letters) for men and women, with its 95% confidence
# interval: \regAlphMenAtoZ, \regAlphMenAtoZLow, \regAlphMenAtoZHigh. One decimal (two for
# coauthors per paper and listed first).
reg_names <- c(mean_coauthors = "Coauthors", share_solo_pp = "Solo", share_large_team_pp = "LargeTeam",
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

## First stage of the instrumental-variables strategy

# Endogenous variable: intentional alphabetical ordering; instrument: the initial. The
# first-stage F for men is the squared robust t-statistic of the initial; for women, of
# the initial's effect for women; jointly, the robust Wald F on both initial terms.
first_stage <- results[outcome == "intentional_alph_pp"]
numbers <- add_number(numbers, "ivFirstStageFMen",
	(first_stage[term == "men", estimate] / first_stage[term == "men", se])^2, "dec1")
numbers <- add_number(numbers, "ivFirstStageFWomen",
	(first_stage[term == "women", estimate] / first_stage[term == "women", se])^2, "dec1")
numbers <- add_number(numbers, "ivFirstStageFJoint", first_stage$joint_f[1], "dec1")
numbers <- add_number(numbers, "ivWeakThreshold", 10, "int")

save_numbers(numbers, "main_numbers", out_dir, overleaf_dir)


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
