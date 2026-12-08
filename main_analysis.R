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
	cells <- c(cells, "Yes", "Yes", sprintf("%.2f", mean(data_y[[y]])),
		format_number(nrow(data_y), "n"), sprintf("%.3f", summary(reg)$r.squared))

	estimates_kept <- data.table(outcome = y, term = c("men", "women", "interaction", "female"),
		estimate = estimates, se = ses, n = nrow(data_y))

	return(list(cells = cells, estimates = estimates_kept))
}

## Primary outcomes

primary_outcomes <- c("mean_coauthors", "share_solo_pp", "share_large_team_pp",
	"share_coauthors_female_pp", "share_coauthors_top10_pp")
primary_columns <- c("How much they collaborate | Coauthors per paper",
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

save_table(table_primary, "main_table_primary", out_dir, overleaf_dir)

## Secondary outcomes (built in the next section)

secondary_outcomes <- c("intentional_alph", "first_when_not_alph_first", "excess_later_coauthors_pp")
secondary_columns <- c("Intentional alphabetical", "Listed first", "Later-initial coauthors (%)")

table_secondary <- copy(table_rows)
for (j in seq_along(secondary_outcomes)) {
	one <- estimate_outcome(secondary_outcomes[j])
	table_secondary[, (secondary_columns[j]) := one$cells]
	results <- rbind(results, one$estimates)
}

save_table(table_secondary, "main_table_secondary", out_dir, overleaf_dir)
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
