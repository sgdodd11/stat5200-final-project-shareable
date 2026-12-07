## FILE PATHS RELATIVE TO THIS SCRIPT'S FOLDER
## Guesses gender for every author in the Scopus data (faculty and coauthors) from their
## first name, two ways (names stay on this machine):
##   1. the gender-guesser package
##   2. the World Gender Name Dictionary (WGND 2.0, WIPO)
## Input:  ../../data/coauthor_authorships_<tag>.csv (from scopus_coauthors.py)
##         ../../data/manual_author_info.csv (hand-coded genders, with sources)
##         ../../data/wgnd/gender_it/dictionaries/d3.csv.gz
##           (clone of https://github.com/ClemSternWIPO/gender_it)
## Output: ../../data/author_gender_<tag>.csv, one row per Scopus author ID:
##           first_name     = the first name used for both lookups
##           gender_guess   = gender-guesser's label: M, M?, F, F?, ambiguous, unknown, initial
##           gender_guesser = M or F from gender-guesser (clear M/F labels only), else blank
##           gender_wgnd    = M or F from WGND, else blank (name not in WGND)
##           gender         = combined: gender_guesser, filled in with gender_wgnd where blank
##         Hand-coded genders override all three.
## Install: pip install gender-guesser

import os
import unicodedata
import pandas as pd
import gender_guesser.detector as gd

# Work from this script's folder, so the relative paths below work from anywhere
os.chdir(os.path.dirname(os.path.abspath(__file__)))

# Which sample: top10 (the 13 departments in the E&Y or RePEc top 10), top5 (earlier top-5 pull), or penn (Penn pilot)
tag = "top10"


#####################################################
# Pull in data
#####################################################

# Data output from scopus_coauthors.py: one row per author per paper
auth = pd.read_csv(f"../../data/coauthor_authorships_{tag}.csv", dtype=str)
auth = auth[["scopus_author_id", "surname", "given_name"]]

# Hand-coded genders, for names the package can't guess or guesses wrong
manual = pd.read_csv("../../data/manual_author_info.csv", dtype=str)
manual = manual[["scopus_author_id", "gender_manual"]]


#####################################################
# First name on each paper
#####################################################

# The same person's given name is written differently across papers: "J." on one,
# "Jane" on another, and now and then with a typo ("By Esther", "Elahanan").
# Here: the first name on each paper. Next section: each person's most common one.

def first_full_name(given_name):
    # Treat "." and "-" as spaces, then split into words
    words = given_name.replace(".", " ").replace("-", " ").split()

    # First word longer than one letter, so "J. Aislinn" gives "Aislinn"
    for word in words:
        if len(word) > 1:
            return word

    # Only initials
    return ""


# Missing given names become blank
auth["given_clean"] = auth["given_name"].fillna("")

# Join accents stored as a separate character onto their letter (a + ´ -> á),
# so both spellings of "Iván" count as the same name
auth["given_clean"] = [unicodedata.normalize("NFC", name) for name in auth["given_clean"]]

auth["first_name"] = [first_full_name(name) for name in auth["given_clean"]]

# Same capitalization everywhere, so "ESTHER" and "Esther" count as the same name
auth["first_name"] = auth["first_name"].str.capitalize()


#####################################################
# One first name per person: the most common one
#####################################################

# Papers with only initials don't count
named = auth[auth["first_name"] != ""]

# Number of papers using each first name, for each person
name_counts = named.groupby(["scopus_author_id", "first_name"]).size()
name_counts = name_counts.reset_index(name="n_papers")

# Keep the most common name. Ties go to the longer name (more likely the full
# spelling), then alphabetical order.
name_counts["name_length"] = name_counts["first_name"].str.len()
name_counts = name_counts.sort_values(["scopus_author_id", "n_papers", "name_length", "first_name"],
                                      ascending=[True, False, False, True])
first_names = name_counts.drop_duplicates("scopus_author_id")
first_names = first_names[["scopus_author_id", "first_name"]]

# One row per person, with the surname and given name from their first row in the file
people = auth.drop_duplicates("scopus_author_id")
people = people[["scopus_author_id", "surname", "given_name"]]
people = people.merge(first_names, on="scopus_author_id", how="left")

# People with only initials on every paper have no first name
people["first_name"] = people["first_name"].fillna("")


#####################################################
# Guess gender
#####################################################

detector = gd.Detector(case_sensitive=False)

# gender-guesser's labels, shortened ("andy" = used for both genders)
labels = {"male": "M", "mostly_male": "M?", "female": "F", "mostly_female": "F?",
          "andy": "ambiguous", "unknown": "unknown"}

# Guess each distinct first name once
guesses = {}
for name in people["first_name"].unique():
    if name == "":
        guesses[name] = "initial"
    else:
        guesses[name] = labels[detector.get_gender(name)]

people["gender_guess"] = people["first_name"].map(guesses)

# gender-guesser's answer as M/F: only clear M or F guesses.
# Everyone else (M?, F?, ambiguous, unknown, initial) stays blank.
people["gender_guesser"] = None
people.loc[people["gender_guess"] == "M", "gender_guesser"] = "M"
people.loc[people["gender_guess"] == "F", "gender_guesser"] = "F"


#####################################################
# Look up gender in WGND
#####################################################

# World Gender Name Dictionary 2.0 (Raffo 2021, WIPO; https://doi.org/10.7910/DVN/MSEGSJ),
# from WIPO's gender_it repository. d3 is the version without country codes: one
# gender (M or F) per name, the most common one across all countries. Names that are
# used for both genders seem to be left out (e.g. "Andrea" is not in it).
wgnd = pd.read_csv("../../data/wgnd/gender_it/dictionaries/d3.csv.gz",
                   dtype=str, keep_default_na=False)

# Name -> gender, for looking up
wgnd_lookup = {}
for name, gender in zip(wgnd["name"], wgnd["gender"]):
    wgnd_lookup[name] = gender


def strip_accents(name):
    # "stéphane" -> "stephane"
    decomposed = unicodedata.normalize("NFKD", name)
    return "".join([char for char in decomposed if not unicodedata.combining(char)])


# WGND names are lowercase. Try the name as written first (WGND has "stéphane" but not
# "stephane"), then without accents.
people["gender_wgnd"] = None
for i in people.index:
    name = people.loc[i, "first_name"].lower()
    if name == "":
        continue
    if name in wgnd_lookup:
        people.loc[i, "gender_wgnd"] = wgnd_lookup[name]
    elif strip_accents(name) in wgnd_lookup:
        people.loc[i, "gender_wgnd"] = wgnd_lookup[strip_accents(name)]


#####################################################
# Final gender variables
#####################################################

# Add the hand-coded genders. They override both sources.
people = people.merge(manual, on="scopus_author_id", how="left")
has_manual = people["gender_manual"].notna()
people.loc[has_manual, "gender_guesser"] = people.loc[has_manual, "gender_manual"]
people.loc[has_manual, "gender_wgnd"] = people.loc[has_manual, "gender_manual"]

# Combined gender: gender-guesser where it gives M or F, otherwise WGND
# IF TIME: robustness, run the analysis with gender_guesser only and with gender_wgnd only
people["gender"] = people["gender_guesser"]
no_guesser = people["gender"].isna()
people.loc[no_guesser, "gender"] = people.loc[no_guesser, "gender_wgnd"]


#####################################################
# Save
#####################################################

out_path = f"../../data/author_gender_{tag}.csv"
people.to_csv(out_path, index=False)

print(f"Saved {len(people)} authors to {out_path}")
print("gender-guesser labels:", people["gender_guess"].value_counts().to_dict())
print(f"Coded M/F - gender_guesser: {people['gender_guesser'].notna().mean():.1%}, "
      f"gender_wgnd: {people['gender_wgnd'].notna().mean():.1%}, "
      f"combined gender: {people['gender'].notna().mean():.1%}")

# Where both sources give an answer, how often do they agree?
both = people[people["gender_guesser"].notna() & people["gender_wgnd"].notna()]
print(f"Both sources answer: {len(both)} | agree: {(both['gender_guesser'] == both['gender_wgnd']).mean():.1%}")
