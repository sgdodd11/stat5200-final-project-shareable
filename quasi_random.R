## ALL FILE PATHS IN SCRIPT ARE RELATIVE TO THIS SCRIPT'S FOLDER LOCATION
## Checks, before any analysis of author order, that the surname initial is as good as
## randomly assigned among the filtered seeds at the RePEc top-10 departments:
##   1. Balance: within surname origin, the initial should be unrelated to gender and
##      cohort (first-article year). Regression of the initial on both, with origin fixed
##      effects, and a joint F-test.
##   2. Origin: how much of the variation in initials surname origin explains (R-squared),
##      which is why every main specification conditions on origin.
## Heteroskedasticity-robust (HC1) standard errors and Wald F-tests throughout, as in the
## main analysis.
## Input:  ../../data/author_controls_<tag>.csv (from author_controls.R)
## Output: ../../output/quasi_random/qr_table_balance.csv and .tex (summary, main text),
##         qr_table_regressions.csv and .tex (the full regressions, appendix),
##         qr_numbers.tex (numbers for the text, as LaTeX commands)

rm(list = ls())

library(data.table)
library(stringi)

# make_row(), format_number(), save_table(), add_number(), save_numbers()
source("helpers/table_settings.R")

# robust_coefs(), robust_wald() (HC1)
source("helpers/regression_settings.R")

# Which sample: top10 (the 13 departments in the E&Y or RePEc top 10), top5 (earlier top-5 pull), or penn (Penn pilot)
tag <- "top10"

# Output folders. Tables also go to the Overleaf folder, if it exists.
out_dir <- "../../output/quasi_random/"
overleaf_dir <- "/Users/sgdodd/Library/CloudStorage/Dropbox-Penn/Stephanie Dodd/Apps/Overleaf/Stat 5200/final project/"

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)


#####################################################
# Pull in data
#####################################################

# Data output from author_controls.R: one row per seed
controls <- fread(paste0("../../data/author_controls_", tag, ".csv"),
	colClasses = c(scopus_author_id = "character"), na.strings = c("", "NA"))

# Analysis sample: filtered seeds at the RePEc top-10 departments
fs <- controls[repec_top10 == TRUE & filtered_seed == TRUE]


#####################################################
# Variables
#####################################################

# Surname initial, as in descriptives.R: first letter, accents removed, in capitals.
# Position in the alphabet: A = 1, ..., Z = 26.
fs[, surname_ascii := stri_trans_general(surname, "Latin-ASCII")]
fs[, initial := substr(surname_ascii, 1, 1)]
fs[, initial := toupper(initial)]
fs[, initial_position := match(initial, LETTERS)]

# Female: 1 for women, 0 for men, missing if gender is not coded
fs[gender == "F", female := 1]
fs[gender == "M", female := 0]

# Cohort: decades since 2000, so the coefficient reads as letters per decade and the
# constant is for someone whose first article came out in 2000
fs[, cohort_decades := (first_article_year - 2000) / 10]

# Surname origin as a factor, with Western Europe (the largest group) as the base
origin_order <- c("western_europe", "eastern_europe", "hispanic", "north_africa_sw_asia",
	"south_asia", "other_asia", "subsaharan_africa", "non_hispanic_latin_am", "west_indies",
	"pacific", "north_american", "unknown")
origin_names <- c("Western Europe", "Eastern Europe", "Hispanic", "North Africa and Southwest Asia",
	"South Asia", "Other Asia", "Subsaharan Africa", "Non-Hispanic Latin America", "West Indies",
	"Pacific", "North American", "Unknown")
fs[, origin_factor := factor(origin, levels = origin_order)]

# Groups nobody in the sample belongs to are left out
fs[, origin_factor := droplevels(origin_factor)]


#####################################################
# 1. Balance on gender and cohort, within origin
#####################################################

# People with a coded gender
coded <- fs[!is.na(female)]
coded[, origin_factor := droplevels(origin_factor)]

# Initial on gender and cohort, with origin fixed effects
reg_balance <- lm(initial_position ~ female + cohort_decades + origin_factor, data = coded)
coefs <- robust_coefs(reg_balance)

# Joint test of gender and cohort (robust Wald F)
joint_test <- robust_wald(reg_balance, c("female", "cohort_decades"))
joint_f <- joint_test$f
joint_p <- joint_test$p

# Origin fixed effects alone, same people (column 2 of the appendix table)
reg_origin_coded <- lm(initial_position ~ origin_factor, data = coded)

## Robustness: department fixed effects

# Absorb any difference in initials across departments (e.g. from different hiring pools)
reg_balance_dept <- lm(initial_position ~ female + cohort_decades + origin_factor + factor(home_university), data = coded)
coefs_dept <- robust_coefs(reg_balance_dept)

# Joint test of gender and cohort, with both sets of fixed effects
joint_p_dept <- robust_wald(reg_balance_dept, c("female", "cohort_decades"))$p


#####################################################
# 2. How much of the initial surname origin explains
#####################################################

# All filtered seeds (origin is rated for everyone)
reg_origin <- lm(initial_position ~ origin_factor, data = fs)
origin_rsq <- summary(reg_origin)$r.squared

# Robust F-test of the origin fixed effects together
origin_terms <- grep("^origin_factor", names(coef(reg_origin)), value = TRUE)
origin_p <- robust_wald(reg_origin, origin_terms)$p


#####################################################
# Table
#####################################################

# One column: the surname initial's position in the alphabet. Standard errors in
# parentheses under each coefficient, so every cell is printed here, as text.
column <- "Initial (A = 1)"

# p-values: two decimals, or "<0.01". \ensuremath{<} prints a proper less-than sign both
# in text and inside math ($p \originFP$), where $<$ would break.
format_p <- function(p) {
	if (p < 0.01) {
		return("\\ensuremath{<}0.01")
	}
	return(sprintf("%.2f", p))
}

# Coefficients: two decimals, with a proper minus sign in LaTeX (not a hyphen), in text or math
format_coef <- function(x) {
	printed <- sprintf("%.2f", x)
	printed <- sub("^-", "\\\\ensuremath{-}", printed)
	return(printed)
}

balance_panel <- "Balance: initial on traits, origin fixed effects"
table_qr <- data.table(panel = balance_panel, label = "Female", fmt = "text",
	value = paste0(format_coef(coefs["female", "Estimate"]), stars(coefs["female", "Pr(>|t|)"])))
table_qr <- rbind(table_qr, data.table(panel = balance_panel, label = "", fmt = "text",
	value = sprintf("(%.2f)", coefs["female", "Std. Error"])))
table_qr <- rbind(table_qr, data.table(panel = balance_panel, label = "First-article year (decades)", fmt = "text",
	value = paste0(format_coef(coefs["cohort_decades", "Estimate"]), stars(coefs["cohort_decades", "Pr(>|t|)"]))))
table_qr <- rbind(table_qr, data.table(panel = balance_panel, label = "", fmt = "text",
	value = sprintf("(%.2f)", coefs["cohort_decades", "Std. Error"])))
table_qr <- rbind(table_qr, data.table(panel = balance_panel, label = "Joint F-test p-value", fmt = "text",
	value = format_p(joint_p)))
table_qr <- rbind(table_qr, data.table(panel = balance_panel, label = "Filtered seeds", fmt = "text",
	value = format_number(nrow(coded), "n")))

origin_panel <- "Surname origin: initial on origin fixed effects"
table_qr <- rbind(table_qr, data.table(panel = origin_panel, label = "$R^2$", fmt = "text",
	value = sprintf("%.3f", origin_rsq)))
table_qr <- rbind(table_qr, data.table(panel = origin_panel, label = "F-test p-value", fmt = "text",
	value = format_p(origin_p)))
table_qr <- rbind(table_qr, data.table(panel = origin_panel, label = "Filtered seeds", fmt = "text",
	value = format_number(nrow(fs), "n")))

setnames(table_qr, "value", column)

save_table(table_qr, "qr_table_balance", out_dir, overleaf_dir)


#####################################################
# Appendix table: the full regressions
#####################################################

# Four columns: (1) origin only, all filtered seeds; (2) origin only, coded gender (the
# baseline for the joint test); (3) adding gender and cohort; (4) adding department fixed
# effects (not shown as rows). Column names "Top | Sub" give a two-level header
# (helpers/table_settings.R).
models <- list(reg_origin, reg_origin_coded, reg_balance, reg_balance_dept)
model_columns <- c("All filtered seeds | (1)", "Coded gender | (2)", "Coded gender | (3)", "Coded gender | (4)")

# The rows: every coefficient, then fit statistics
terms <- c("female", "cohort_decades", paste0("origin_factor", levels(fs$origin_factor)[-1]), "(Intercept)")
term_labels <- c("Female", "First-article year (decades since 2000)",
	origin_names[match(levels(fs$origin_factor)[-1], origin_order)], "Constant")
term_panels <- c("Gender and cohort", "Gender and cohort",
	rep("Surname origin (relative to Western Europe)", nlevels(fs$origin_factor) - 1), "Constant")

# Each term: one row with the coefficient, one row under it with the standard error in
# parentheses. A term not in a model gets a dash.
table_full <- data.table()
for (i in seq_along(terms)) {
	coef_row <- data.table(panel = term_panels[i], label = term_labels[i], fmt = "text")
	se_row <- data.table(panel = term_panels[i], label = "", fmt = "text")
	for (m in seq_along(models)) {
		model_coefs <- robust_coefs(models[[m]])
		if (terms[i] %in% rownames(model_coefs)) {
			coef_row[, (model_columns[m]) := paste0(format_coef(model_coefs[terms[i], "Estimate"]),
				stars(model_coefs[terms[i], "Pr(>|t|)"]))]
			# A group with one person has no standard error (see helpers/regression_settings.R)
			se_text <- "--"
			if (!is.na(model_coefs[terms[i], "Std. Error"])) {
				se_text <- sprintf("(%.2f)", model_coefs[terms[i], "Std. Error"])
			}
			se_row[, (model_columns[m]) := se_text]
		} else {
			coef_row[, (model_columns[m]) := "--"]
			se_row[, (model_columns[m]) := ""]
		}
	}
	table_full <- rbind(table_full, coef_row, se_row)
}

## Department fixed effects: only in column (4)

dept_row <- data.table(panel = "Fixed effects", label = "Department", fmt = "text")
for (m in seq_along(models)) {
	dept_row[, (model_columns[m]) := "No"]
}
dept_row[, (model_columns[4]) := "Yes"]
table_full <- rbind(table_full, dept_row)

## Fit statistics

fit_panel <- "Fit"
n_row <- data.table(panel = fit_panel, label = "Filtered seeds", fmt = "text")
rsq_row <- data.table(panel = fit_panel, label = "$R^2$", fmt = "text")
adj_rsq_row <- data.table(panel = fit_panel, label = "Adjusted $R^2$", fmt = "text")
f_row <- data.table(panel = fit_panel, label = "F-test p-value, all terms", fmt = "text")
joint_row <- data.table(panel = fit_panel, label = "F-test p-value, gender and cohort", fmt = "text")

for (m in seq_along(models)) {
	model_summary <- summary(models[[m]])
	all_terms <- setdiff(names(coef(models[[m]])), "(Intercept)")
	n_row[, (model_columns[m]) := format_number(nobs(models[[m]]), "n")]
	rsq_row[, (model_columns[m]) := sprintf("%.3f", model_summary$r.squared)]
	adj_rsq_row[, (model_columns[m]) := sprintf("%.3f", model_summary$adj.r.squared)]
	f_row[, (model_columns[m]) := format_p(robust_wald(models[[m]], all_terms)$p)]
	joint_row[, (model_columns[m]) := "--"]
}

# The joint test of gender and cohort, in columns (3) and (4)
joint_row[, (model_columns[3]) := format_p(joint_p)]
joint_row[, (model_columns[4]) := format_p(joint_p_dept)]

table_full <- rbind(table_full, n_row, rsq_row, adj_rsq_row, f_row, joint_row)

save_table(table_full, "qr_table_regressions", out_dir, overleaf_dir,
	title = "DV: Surname Initial Position", align = "c")


#####################################################
# Numbers for the text (qr_numbers.tex)
#####################################################

# Each number becomes a LaTeX command, e.g. \balanceJointP. In the document,
# \input{qr_numbers.tex} next to desc_numbers.tex.
numbers <- data.table(name = character(), value = character())

## Balance

numbers <- add_number(numbers, "balanceCount", nrow(coded), "n")
numbers <- add_number(numbers, "balanceFemaleCoef", format_coef(coefs["female", "Estimate"]), "text")
numbers <- add_number(numbers, "balanceFemaleSe", coefs["female", "Std. Error"], "dec2")
numbers <- add_number(numbers, "balanceFemaleP", coefs["female", "Pr(>|t|)"], "dec2")
numbers <- add_number(numbers, "balanceCohortCoef", format_coef(coefs["cohort_decades", "Estimate"]), "text")
numbers <- add_number(numbers, "balanceCohortSe", coefs["cohort_decades", "Std. Error"], "dec2")
numbers <- add_number(numbers, "balanceCohortP", coefs["cohort_decades", "Pr(>|t|)"], "dec2")
numbers <- add_number(numbers, "balanceJointF", joint_f, "dec2")
numbers <- add_number(numbers, "balanceJointP", format_p(joint_p), "text")

# 95% confidence intervals: which differences the data rule out
t_crit <- qt(0.975, reg_balance$df.residual)
intervals <- cbind(coefs[, "Estimate"] - t_crit * coefs[, "Std. Error"],
	coefs[, "Estimate"] + t_crit * coefs[, "Std. Error"])
numbers <- add_number(numbers, "balanceFemaleLow", format_coef(intervals["female", 1]), "text")
numbers <- add_number(numbers, "balanceFemaleHigh", format_coef(intervals["female", 2]), "text")
numbers <- add_number(numbers, "balanceCohortLow", format_coef(intervals["cohort_decades", 1]), "text")
numbers <- add_number(numbers, "balanceCohortHigh", format_coef(intervals["cohort_decades", 2]), "text")

# Yardsticks for the intervals: the spread of initials, and the Eastern European gap
numbers <- add_number(numbers, "balanceInitialSd", sd(coded$initial_position), "dec1")
numbers <- add_number(numbers, "balanceEasternEuropeCoef", coefs["origin_factoreastern_europe", "Estimate"], "dec1")

## Balance with department fixed effects

numbers <- add_number(numbers, "deptCount", uniqueN(coded$home_university), "n")
numbers <- add_number(numbers, "deptFemaleCoef", format_coef(coefs_dept["female", "Estimate"]), "text")
numbers <- add_number(numbers, "deptFemaleP", coefs_dept["female", "Pr(>|t|)"], "dec2")
numbers <- add_number(numbers, "deptCohortCoef", format_coef(coefs_dept["cohort_decades", "Estimate"]), "text")
numbers <- add_number(numbers, "deptCohortP", coefs_dept["cohort_decades", "Pr(>|t|)"], "dec2")
numbers <- add_number(numbers, "deptJointP", format_p(joint_p_dept), "text")

## Origin

numbers <- add_number(numbers, "originRsqPct", origin_rsq, "pct")
numbers <- add_number(numbers, "originFP", format_p(origin_p), "text")
numbers <- add_number(numbers, "originGroupCount", uniqueN(fs$origin), "n")

save_numbers(numbers, "qr_numbers", out_dir, overleaf_dir)

print(table_qr)
print(numbers)
