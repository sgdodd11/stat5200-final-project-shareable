## Table helpers shared by every script that makes tables: building rows, formatting
## numbers, saving each table as CSV and as a LaTeX (booktabs) tabular, and saving single
## numbers as LaTeX commands for the text (\newcommand{\filteredAuthorCount}{770}).
## Load at the top of a script with: source("helpers/table_settings.R")
##
## A table is a data.table with one row per statistic:
##   panel = the panel the row belongs to (e.g. "Career"); a name starting with "_" makes an
##           unlabeled panel, set off by a rule instead of a header
##           (e.g. "_coefficients", "_fit")
##   label = the row's label (e.g. "Career age, mean")
##   fmt   = how to print it: n (count), pct (share, printed as a percent), dec1, dec2, int,
##           text (printed as is)
##   then one column per group (e.g. Women, Men, Not coded, All)

library(data.table)


#####################################################
# Building rows
#####################################################

# One table row from a statistic computed by group (a data.table with two columns: the
# group, e.g. gender_group or cohort_decade, and value). A group with no value gets NA.
make_row <- function(stat, groups, panel, label, fmt) {
	group_col <- setdiff(names(stat), "value")
	row <- data.table(panel = panel, label = label, fmt = fmt)
	for (g in groups) {
		value <- stat[get(group_col) == g, value]
		if (length(value) == 0) {
			value <- NA_real_
		}
		row[, (g) := value]
	}
	return(row)
}


#####################################################
# Formatting numbers
#####################################################

# Prints one number the way its row's fmt says. Missing values print as a dash.
format_number <- function(x, fmt) {
	if (is.na(x)) {
		return("--")
	}
	if (fmt == "n") {
		return(formatC(x, format = "d", big.mark = ","))
	}
	if (fmt == "pct") {
		return(sprintf("%.1f", 100 * x))
	}
	if (fmt == "dec1") {
		return(sprintf("%.1f", x))
	}
	if (fmt == "dec2") {
		return(sprintf("%.2f", x))
	}
	if (fmt == "int") {
		return(sprintf("%.0f", x))
	}
	if (fmt == "text") {
		return(as.character(x))
	}
	stop(paste("Unknown fmt:", fmt))
}

# Significance stars to paste after a coefficient in a table cell: * p < 0.10, ** p < 0.05,
# *** p < 0.01 (in LaTeX superscript). Not used for numbers in the text.
stars <- function(p) {
	if (is.na(p) || p >= 0.10) {
		return("")
	}
	if (p < 0.01) {
		return("$^{***}$")
	}
	if (p < 0.05) {
		return("$^{**}$")
	}
	return("$^{*}$")
}

# The whole table with every number printed as text
format_table <- function(table) {
	value_cols <- setdiff(names(table), c("panel", "label", "fmt"))
	printed <- copy(table)
	for (col in value_cols) {
		printed[, (col) := mapply(format_number, table[[col]], table$fmt)]
	}
	printed[, fmt := NULL]
	return(printed)
}


#####################################################
# Saving
#####################################################

# LaTeX special characters in labels
escape_latex <- function(text) {
	text <- gsub("&", "\\\\&", text)
	text <- gsub("%", "\\\\%", text)
	return(text)
}

# A column header for LaTeX: escaped, and stacked over two or more lines if the name
# contains a LaTeX line break (e.g. "Intentional \\\\ alphabetical (%)" in R)
format_header <- function(text) {
	text <- escape_latex(text)
	stacked <- grepl("\\\\", text, fixed = TRUE)
	text[stacked] <- paste0("\\shortstack{", text[stacked], "}")
	return(text)
}

# Writes the table as a LaTeX tabular (needs \usepackage{booktabs}): panel names as
# italic headers, rows indented under them. Columns named "Top | Sub" (e.g.
# "1990-1999 | Women") get a two-level header: "Top" spans its subcolumns. A column named
# " | Sub" has no top name.
# Optional title: one more header row above everything, in italics, centered over all the
# value columns (e.g. the dependent variable of a regression table).
# Columns named "spacer" (or "spacer2", ...) are left blank, with no header and no rule:
# a gap between groups of columns.
# align: how the value columns are aligned, "c" (centered, the default, for every table in
# the paper) or "r" (right). The label column is always left-aligned.
# top_rules: with a two-level header, draw a rule under each top name (TRUE, the default) or
# not (e.g. model names over column numbers).
# column_numbers: add a row of column numbers, (1), (2), ..., under the column names.
write_latex_table <- function(table, file_path, title = NULL, align = "c", top_rules = TRUE,
	column_numbers = FALSE) {
	printed <- format_table(table)
	value_cols <- setdiff(names(printed), c("panel", "label"))
	n_cols <- length(value_cols) + 1
	is_spacer <- grepl("^spacer", value_cols)

	col_types <- rep(align, length(value_cols))
	col_types[is_spacer] <- "c"
	lines <- paste0("\\begin{tabular}{l", paste(col_types, collapse = ""), "}")
	lines <- c(lines, "\\toprule")

	if (!is.null(title)) {
		# Each line of the title in italics; a title with a line break ("\\\\" in R) is
		# stacked, like a column header
		title_lines <- strsplit(title, " \\\\ ", fixed = TRUE)[[1]]
		title_text <- paste0("\\textit{", title_lines, "}", collapse = " \\\\ ")
		if (length(title_lines) > 1) {
			title_text <- paste0("\\shortstack{", title_text, "}")
		}
		lines <- c(lines, paste0(" & \\multicolumn{", length(value_cols), "}{c}{", title_text, "} \\\\"))
		lines <- c(lines, paste0("\\cmidrule(lr){2-", n_cols, "}"))
	}

	if (all(grepl(" | ", value_cols[!is_spacer], fixed = TRUE))) {
		# Two-level header: top names spanning runs of subcolumns, a rule under each, then
		# the subcolumn names. Spacer columns get blank headers and no rule.
		name_parts <- strsplit(value_cols, " | ", fixed = TRUE)
		tops <- sapply(name_parts, function(parts) parts[1])
		subs <- sapply(name_parts, function(parts) parts[2])
		tops[is_spacer] <- paste0("spacer", which(is_spacer))
		subs[is_spacer] <- ""
		runs <- rle(tops)
		run_ends <- cumsum(runs$lengths)
		run_starts <- run_ends - runs$lengths + 1
		# A column named " | Sub" has no top name: blank, with no rule, like a spacer
		run_is_spacer <- grepl("^spacer", runs$values) | runs$values == ""
		top_cells <- paste0("\\multicolumn{", runs$lengths, "}{c}{", escape_latex(runs$values), "}")
		top_cells[run_is_spacer] <- ""
		lines <- c(lines, paste0(" & ", paste(top_cells, collapse = " & "), " \\\\"))
		if (top_rules) {
			rules <- paste0("\\cmidrule(lr){", run_starts + 1, "-", run_ends + 1, "}")
			rules <- rules[!run_is_spacer]
			lines <- c(lines, paste(rules, collapse = " "))
		}
		lines <- c(lines, paste0(" & ", paste(format_header(subs), collapse = " & "), " \\\\"))
	} else {
		lines <- c(lines, paste0(" & ", paste(format_header(value_cols), collapse = " & "), " \\\\"))
	}
	if (column_numbers) {
		numbers <- paste0("(", cumsum(!is_spacer), ")")
		numbers[is_spacer] <- ""
		lines <- c(lines, paste0(" & ", paste(numbers, collapse = " & "), " \\\\"))
	}
	lines <- c(lines, "\\midrule")

	# Panels named with a leading "_" (e.g. "_coefficients") are unlabeled: no header and no
	# indent, and a rule above them instead (except the first), as in a regression table
	panels <- unique(printed$panel)
	for (k in seq_along(panels)) {
		p <- panels[k]
		unlabeled <- startsWith(p, "_")
		indent <- "\\quad "
		if (unlabeled) {
			indent <- ""
			if (k > 1) {
				lines <- c(lines, "\\midrule")
			}
		} else {
			lines <- c(lines, paste0("\\multicolumn{", n_cols, "}{l}{\\textit{", escape_latex(p), "}} \\\\"))
		}
		panel_rows <- printed[panel == p]
		for (i in seq_len(nrow(panel_rows))) {
			cells <- unlist(panel_rows[i, ..value_cols])
			lines <- c(lines, paste0(indent, escape_latex(panel_rows$label[i]), " & ",
				paste(cells, collapse = " & "), " \\\\"))
		}
	}

	lines <- c(lines, "\\bottomrule")
	lines <- c(lines, "\\end{tabular}")
	writeLines(lines, file_path)
}

# Saves the table as CSV (numbers printed) and LaTeX, to the output folder and to the
# Overleaf folder if it exists. Optional title, align, top_rules and column_numbers: see
# write_latex_table().
save_table <- function(table, file_name, out_dir, overleaf_dir, title = NULL, align = "c", top_rules = TRUE,
	column_numbers = FALSE) {
	fwrite(format_table(table), paste0(out_dir, file_name, ".csv"))
	write_latex_table(table, paste0(out_dir, file_name, ".tex"), title, align, top_rules, column_numbers)
	if (dir.exists(overleaf_dir)) {
		write_latex_table(table, paste0(overleaf_dir, file_name, ".tex"), title, align, top_rules, column_numbers)
	}
}


#####################################################
# Numbers for the text, as LaTeX commands
#####################################################

# Adds one number to the list. LaTeX command names can only contain letters, so
# "topFivePct" works but "top5Pct" doesn't. Shares are printed as percents without the
# percent sign: write \topFivePct\% in the text.
add_number <- function(numbers, name, value, fmt) {
	if (!grepl("^[A-Za-z]+$", name)) {
		stop(paste("LaTeX command names can only contain letters:", name))
	}
	if (name %in% numbers$name) {
		stop(paste("Number already defined:", name))
	}
	row <- data.table(name = name, value = format_number(value, fmt))
	numbers <- rbind(numbers, row)
	return(numbers)
}

# Writes the list as \newcommand lines, to the output folder and to the Overleaf folder if
# it exists. In the document: \input{desc_numbers.tex} once, then \filteredAuthorCount.
# Each command ends in \xspace, which adds a space after the number when a word follows but
# not before punctuation ("770 economists", "770."). Needs \usepackage{xspace} in the
# preamble, and \xspaceaddexceptions{\%} so "21.7\%" has no space before the percent sign.
save_numbers <- function(numbers, file_name, out_dir, overleaf_dir) {
	lines <- paste0("\\newcommand{\\", numbers$name, "}{", numbers$value, "\\xspace}")
	lines <- c("% Written by the analysis code; do not edit by hand.", lines)
	writeLines(lines, paste0(out_dir, file_name, ".tex"))
	if (dir.exists(overleaf_dir)) {
		writeLines(lines, paste0(overleaf_dir, file_name, ".tex"))
	}
}
