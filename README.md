# Surname initials and author order in economics: data cleaning

Code for a STAT 5200 final project: does a late surname initial push economists away from
alphabetical author order, and does this differ by gender?

The sample is economics faculty at the top-10 US economics departments ("seeds"), found in
Scopus, and all of their journal articles.

## Data

The raw data are Scopus author and paper records, pulled through the Elsevier Scopus API.
Elsevier's terms do not allow redistributing them, so neither the data nor the pull code is
included here. All scripts read from and write to `../../data/` (relative to this folder).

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

Step 3 writes the list of names to rate (`../../data/name_origin/<tag>/names_<tag>.csv`) and
reads the three raters' files from the same folder to take the majority vote. It prints a
warning if any filtered seed has no rating, which happens when the filtered-seed criteria
change: the new names then need rating, following the prompt, before rerunning step 3.

Requirements: R with `data.table`; Python with `pandas` and `gender-guesser`.
