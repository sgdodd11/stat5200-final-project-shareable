## ALL FILE PATHS IN SCRIPT ARE RELATIVE TO THIS SCRIPT'S FOLDER LOCATION
## Robustness checks for the main analysis (main_analysis.R). Every check
## re-estimates the effect of the surname initial for men and for women, for every outcome:
##   department fixed effects; weighting each person by their number of papers; the initial
##   as two groups (N-Z vs A-M) or three (R-Z vs A-H); coauthors per paper with the raw team
##   size (not top-coded)
## Input:  ../../data/analysis_people_<tag>.csv (from main_analysis.R)
## Output: ../../output/robustness/rob_table_primary.csv and .tex, rob_table_secondary.csv and .tex
##           (robustness checks, appendix)
##         rob_numbers.tex (numbers for the text, as LaTeX commands)

rm(list = ls())

library(data.table)

# make_row(), save_table(), add_number(), save_numbers()
source("helpers/table_settings.R")

# robust_vcov(), format_coef(), format_p()
source("helpers/regression_settings.R")

# Which sample: top10 (the 13 departments in the E&Y or RePEc top 10), top5 (earlier top-5 pull), or penn (Penn pilot)
tag <- "top10"

# Significance level for counting estimates in the text
alpha <- 0.05

# Output folders. Tables also go to the Overleaf folder, if it exists.
out_dir <- "../../output/robustness/"
overleaf_dir <- "/Users/sgdodd/Library/CloudStorage/Dropbox-Penn/Stephanie Dodd/Apps/Overleaf/Stat 5200/final project/"

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)


#####################################################
# Pull in data
#####################################################

# Data output from main_analysis.R: one row per filtered seed, with every outcome
people <- fread(paste0("../../data/analysis_people_", tag, ".csv"),
	colClasses = c(scopus_author_id = "character"), na.strings = c("", "NA"))

# Regressions use people with a coded gender
people <- people[!is.na(female)]


#####################################################
# Variables
#####################################################

# Surname origin as a factor, with Western Europe as the base (as in main_analysis.R)
people[, origin_factor := relevel(factor(origin), ref = "western_europe")]

# Initial groups: two (A-M, N-Z) and three (A-H, I-Q, R-Z), as indicators against the
# earliest group
people[, late2 := as.integer(initial_position >= 14)]
people[, middle3 := as.integer(initial_position >= 9 & initial_position <= 17)]
people[, late3 := as.integer(initial_position >= 18)]


#####################################################
# Outcomes and checks
#####################################################

primary_outcomes <- c("mean_coauthors", "share_solo_pp", "share_large_team_pp",
	"share_coauthors_female_pp", "share_coauthors_top10_pp")
primary_columns <- c("How much they collaborate | Coauthors \\\\ per paper",
	"How much they collaborate | Solo (%)",
	"How much they collaborate | 4+ authors (%)",
	"Whom they collaborate with | Women (%)",
	"Whom they collaborate with | Top-10 (%)")

secondary_outcomes <- c("intentional_alph_pp", "first_when_not_alph_first", "excess_later_coauthors_pp")
secondary_columns <- c("Intentional \\\\ alphabetical (%)", "Listed first \\\\ (1 = random)",
	"Later-initial \\\\ coauthors, excess (%)")

# Each check: the initial variable(s) in the regression, the one reported, any extra fixed
# effects, and whether people are weighted by their number of papers. The two- and
# three-group checks report a group gap (N-Z vs A-M, R-Z vs A-H), not a per-letter effect.
checks <- data.table(
	check = c("baseline", "department", "weighted", "groups2", "groups3", "raw_team"),
	label = c("Baseline", "Department fixed effects", "Weighted by papers", "N--Z vs A--M",
		"R--Z vs A--H", "Raw team size"),
	initial_terms = c("initial_centered", "initial_centered", "initial_centered", "late2",
		"middle3 + late3", "initial_centered"),
	reported = c("initial_centered", "initial_centered", "initial_centered", "late2", "late3",
		"initial_centered"),
	extra = c("", " + factor(home_university)", "", "", "", ""),
	weighted = c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE))


#####################################################
# Estimation
#####################################################

# Y = a + b x + g female + d (female x x) + origin FE + cohort FE (+ extra), HC1 standard
# errors. Returns the effect of x for men (b) and women (b + d), with SEs and p-values.
estimate_effects <- function(y, c) {
	data_y <- people[!is.na(get(y))]

	reg_formula <- as.formula(paste0(y, " ~ (", c$initial_terms, ") * female + origin_factor + factor(cohort_decade)", c$extra))
	if (c$weighted) {
		reg <- lm(reg_formula, data = data_y, weights = n_papers)
	} else {
		reg <- lm(reg_formula, data = data_y)
	}
	b <- coef(reg)
	V <- robust_vcov(reg)

	x <- c$reported
	x_female <- paste0(x, ":female")
	estimates <- c(b[x], b[x] + b[x_female])
	ses <- c(sqrt(V[x, x]), sqrt(V[x, x] + V[x_female, x_female] + 2 * V[x, x_female]))
	p_values <- 2 * pt(-abs(estimates / ses), reg$df.residual)

	return(data.table(outcome = y, check = c$check, gender = c("men", "women"),
		estimate = estimates, se = ses, p = p_values, n = nrow(data_y)))
}

results <- data.table()
for (i in seq_len(nrow(checks))) {
	c <- checks[i]
	for (y in c(primary_outcomes, secondary_outcomes)) {
		# Raw team size only changes coauthors per paper
		if (c$check == "raw_team") {
			if (y != "mean_coauthors") {
				next
			}
			one <- estimate_effects("mean_coauthors_raw", c)
			one[, outcome := "mean_coauthors"]
		} else {
			one <- estimate_effects(y, c)
		}
		results <- rbind(results, one)
	}
}
print(results, digits = 3)


#####################################################
# Tables
#####################################################

# One table: a panel for men and one for women, a row per check with its estimate and the
# SE underneath, a column per outcome. A check that doesn't apply to an outcome gets a dash.
make_effects_table <- function(outcomes, columns, check_list) {
	table <- data.table()
	for (g in c("men", "women")) {
		panel_name <- ifelse(g == "men", "Effect for men", "Effect for women")
		for (k in check_list) {
			label <- checks[check == k, label]
			estimate_row <- data.table(panel = panel_name, label = label, fmt = "text")
			se_row <- data.table(panel = panel_name, label = "", fmt = "text")
			for (j in seq_along(outcomes)) {
				r <- results[outcome == outcomes[j] & check == k & gender == g]
				if (nrow(r) == 0) {
					estimate_row[, (columns[j]) := "--"]
					se_row[, (columns[j]) := ""]
				} else {
					estimate_row[, (columns[j]) := paste0(format_coef(r$estimate), stars(r$p))]
					se_row[, (columns[j]) := sprintf("(%.3f)", r$se)]
				}
			}
			table <- rbind(table, estimate_row, se_row)
		}
	}
	return(table)
}

## Robustness checks (appendix)

robustness_checks <- c("baseline", "department", "weighted", "groups2", "groups3")

table_rob_primary <- make_effects_table(primary_outcomes, primary_columns, c(robustness_checks, "raw_team"))
save_table(table_rob_primary, "rob_table_primary", out_dir, overleaf_dir, align = "c", column_numbers = TRUE)

table_rob_secondary <- make_effects_table(secondary_outcomes, secondary_columns, robustness_checks)
save_table(table_rob_secondary, "rob_table_secondary", out_dir, overleaf_dir, align = "c", column_numbers = TRUE)


#####################################################
# Numbers for the text (rob_numbers.tex)
#####################################################

# Each number becomes a LaTeX command, e.g. \robPrimarySigCount. In the document,
# \input{rob_numbers.tex} next to the other numbers files.
numbers <- data.table(name = character(), value = character())

## Robustness: how many estimates are significant

# Primary outcomes: estimates (outcome x gender x check, baseline excluded) significant at alpha
rob_primary <- results[outcome %in% primary_outcomes & check %in% c(robustness_checks, "raw_team") & check != "baseline"]
numbers <- add_number(numbers, "robAlphaPct", 100 * alpha, "int")
numbers <- add_number(numbers, "robPrimaryEstimateCount", nrow(rob_primary), "n")
numbers <- add_number(numbers, "robPrimarySigCount", sum(rob_primary$p < alpha), "n")

# Secondary outcomes other than ordering, the same way
rob_other <- results[outcome %in% c("first_when_not_alph_first", "excess_later_coauthors_pp") &
	check %in% robustness_checks & check != "baseline"]
numbers <- add_number(numbers, "robOtherSecondaryEstimateCount", nrow(rob_other), "n")
numbers <- add_number(numbers, "robOtherSecondarySigCount", sum(rob_other$p < alpha), "n")

## Robustness: intentional alphabetical ordering, check by check

# Command names: robAlph + gender + check + statistic, e.g. \robAlphMenDeptCoef,
# \robAlphMenDeptSe, \robAlphMenDeptP. Plus how many of the checks are significant for each
# gender (\robAlphMenSigCount of \robAlphCheckCount).
check_names <- c(department = "Dept", weighted = "Weighted", groups2 = "GroupsTwo", groups3 = "GroupsThree")
gender_names <- c(men = "Men", women = "Women")
rob_alph <- results[outcome == "intentional_alph_pp" & check %in% names(check_names)]
for (i in seq_len(nrow(rob_alph))) {
	name <- paste0("robAlph", gender_names[[rob_alph$gender[i]]], check_names[[rob_alph$check[i]]])
	numbers <- add_number(numbers, paste0(name, "Coef"), format_coef(rob_alph$estimate[i]), "text")
	numbers <- add_number(numbers, paste0(name, "Se"), sprintf("%.3f", rob_alph$se[i]), "text")
	numbers <- add_number(numbers, paste0(name, "P"), format_p(rob_alph$p[i]), "text")
}
numbers <- add_number(numbers, "robAlphCheckCount", length(check_names), "n")
numbers <- add_number(numbers, "robAlphMenSigCount", sum(rob_alph[gender == "men", p] < alpha), "n")
numbers <- add_number(numbers, "robAlphWomenSigCount", sum(rob_alph[gender == "women", p] < alpha), "n")

save_numbers(numbers, "rob_numbers", out_dir, overleaf_dir)
