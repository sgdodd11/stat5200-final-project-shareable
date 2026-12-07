## Plot settings shared by every script that makes figures: font, colors, theme, saving.
## Load at the top of a script with: source("helpers/plot_settings.R")

library(ggplot2)


#####################################################
# Font: Latin Modern Roman (the LaTeX / Overleaf font)
#####################################################

# Needs the Latin Modern fonts installed on the computer (lmroman10-*.otf).
# Uses the Mac's Quartz graphics device, which can embed installed fonts in a PDF.
quartzFonts(lmroman = c("LMRoman10-Regular", "LMRoman10-Bold",
	"LMRoman10-Italic", "LMRoman10-BoldItalic"))
plot_font <- "lmroman"


#####################################################
# Colors
#####################################################

color_women <- "skyblue"
color_men <- "steelblue"

# Single-series figures
color_main <- "steelblue"


#####################################################
# Theme
#####################################################

# Minimal theme in Latin Modern, no vertical grid lines, legend on top
theme_paper <- theme_minimal(base_size = 11, base_family = plot_font)
theme_paper <- theme_paper + theme(panel.grid.major.x = element_blank())
theme_paper <- theme_paper + theme(panel.grid.minor = element_blank())
theme_paper <- theme_paper + theme(legend.position = "top")


#####################################################
# Saving
#####################################################

# Saves a figure as PDF to the output folder, and to the Overleaf folder if it exists
save_figure <- function(figure, file_name, out_dir, overleaf_dir, width = 7, height = 3.5) {
	ggsave(paste0(out_dir, file_name), figure, device = quartz, type = "pdf",
		width = width, height = height)
	if (dir.exists(overleaf_dir)) {
		ggsave(paste0(overleaf_dir, file_name), figure, device = quartz, type = "pdf",
			width = width, height = height)
	}
}
