# Surname initials and author order in economics

Code for a STAT 5200 final project: does a late surname initial push economists away from
alphabetical author order, and does this differ by gender?

The sample is economics faculty at 13 US economics departments ("seeds"), found in Scopus,
and all of their journal articles. The departments are those in the top 10 of either
Einav & Yariv's (2006) ranking or the RePEc/IDEAS ranking of US economics departments
(December 2026); each seed is flagged with the list(s) their department is on.

## Data

The raw data are Scopus author and paper records, pulled through the Elsevier Scopus API.
Elsevier's terms do not allow redistributing them, so neither the data nor the pull code is
included here. All scripts read from and write to `../../data/` (relative to this folder);
tables, figures and numbers for the text go to `../../output/`.

The gender step also needs the World Gender Name Dictionary (WGND 2.0, Raffo 2021,
https://doi.org/10.7910/DVN/MSEGSJ), cloned from WIPO's repository into `../../data/wgnd/`:

    git clone https://github.com/ClemSternWIPO/gender_it.git ../../data/wgnd/gender_it

## Run order

| Step | Script | What it does |
|------|--------|--------------|
| 1 | `clean_papers.R` | Keeps journal articles only; drops duplicate copies of the same article |
| 2 | `infer_gender_scopus.py` | Infers gender from first names (gender-guesser and WGND) |
| 3 | `author_controls.R` | Builds the one-row-per-seed file: career history, filtered-seed flag, PhD year and tenure proxies, surname origin |
| 4 | `name_origin_rater_prompt.md` | Fixed instructions for the three surname-origin raters (Claude Opus, Sonnet, Haiku), who rate the names `author_controls.R` writes out |
| 5 | `descriptives.R` | Descriptive tables and figures for the final data (no collaboration patterns) |
| 6 | `quasi_random.R` | Checks that the surname initial is as good as random: balance on gender and cohort within surname origin, and how much origin explains the initial (HC1 standard errors and robust Wald tests) |
| 7 | `main_analysis.R` | Main results, by gender: how the surname initial affects how much economists collaborate and whom with (primary outcomes), and author order and choice of later-initial coauthors (secondary outcomes); raw means by initial group with women-vs-men t-tests. Then the instrumental-variables strategy: the initial instruments average byline position (first stage), which explains leaving the first job within the tenure window, a proxy for tenure denial (second stage, with OLS and the reduced form). Also writes the one-row-per-person file that step 8 reads |
| 8 | `robustness.R` | Robustness checks for the main results (department fixed effects, weighting by papers, the initial as two or three groups, raw team size) |

Step 3 writes the list of names to rate (`../../data/name_origin/<tag>/names_<tag>.csv`) and
reads the three raters' files from the same folder to take the majority vote. It prints a
warning if any filtered seed has no rating, which happens when the filtered-seed criteria
change: the new names then need rating, following the prompt, before rerunning step 3.

Requirements: R with `data.table`, `stringi`, `ggplot2` and `patchwork`; Python with `pandas` and
`gender-guesser`. Figures use the Latin Modern Roman font (`helpers/plot_settings.R`) and
the Mac Quartz graphics device, so they need macOS with Latin Modern installed.

Shared helpers in `helpers/`: `table_settings.R` (LaTeX tables and the numbers-for-the-text
commands), `regression_settings.R` (HC1 standard errors, robust Wald tests, two-stage least
squares) and `plot_settings.R` (figure style).
