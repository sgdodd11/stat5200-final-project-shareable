## Table helpers shared by every script that makes tables: building rows, formatting
## numbers, and saving each table as CSV and as a LaTeX (booktabs) tabular.
## Load at the top of a script with: source("helpers/table_settings.R")
##
## A table is a data.table with one row per statistic:
##   panel = the panel the row belongs to (e.g. "Career")
##   label = the row's label (e.g. "Career age, mean")
##   fmt   = how to print it: n (count), pct (share, printed as a percent), dec1, dec2, int
##   then one column per group (e.g. Women, Men, Not coded, All)

library(data.table)


#####################################################
# Building rows
#####################################################

# One table row from a statistic computed by group (a data.table with columns
# gender_group and value). A group with no value gets NA.
make_row <- function(stat, groups, panel, label, fmt) {
	row <- data.table(panel = panel, label = label, fmt = fmt)
	for (g in groups) {
		value <- stat[gender_group == g, value]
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
	stop(paste("Unknown fmt:", fmt))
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

# Writes the table as a LaTeX tabular (needs \usepackage{booktabs}): panel names as
# italic headers, rows indented under them
write_latex_table <- function(table, file_path) {
	printed <- format_table(table)
	value_cols <- setdiff(names(printed), c("panel", "label"))
	n_cols <- length(value_cols) + 1

	lines <- paste0("\\begin{tabular}{l", strrep("r", length(value_cols)), "}")
	lines <- c(lines, "\\toprule")
	lines <- c(lines, paste0(" & ", paste(value_cols, collapse = " & "), " \\\\"))
	lines <- c(lines, "\\midrule")

	for (p in unique(printed$panel)) {
		lines <- c(lines, paste0("\\multicolumn{", n_cols, "}{l}{\\textit{", escape_latex(p), "}} \\\\"))
		panel_rows <- printed[panel == p]
		for (i in seq_len(nrow(panel_rows))) {
			cells <- unlist(panel_rows[i, ..value_cols])
			lines <- c(lines, paste0("\\quad ", escape_latex(panel_rows$label[i]), " & ",
				paste(cells, collapse = " & "), " \\\\"))
		}
	}

	lines <- c(lines, "\\bottomrule")
	lines <- c(lines, "\\end{tabular}")
	writeLines(lines, file_path)
}

# Saves the table as CSV (numbers printed) and LaTeX, to the output folder and to the
# Overleaf folder if it exists
save_table <- function(table, file_name, out_dir, overleaf_dir) {
	fwrite(format_table(table), paste0(out_dir, file_name, ".csv"))
	write_latex_table(table, paste0(out_dir, file_name, ".tex"))
	if (dir.exists(overleaf_dir)) {
		write_latex_table(table, paste0(overleaf_dir, file_name, ".tex"))
	}
}
