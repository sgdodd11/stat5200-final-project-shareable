# Surname origin: rater instructions (IPUMS ancestry groups)

These are the fixed instructions given to each of three independent raters (Claude Opus,
Claude Sonnet, Claude Haiku), each in its own session, with no access to the other raters'
answers. The same text is used for every rater and every rerun. The majority vote of the three
is taken in author_controls.R.

The groups and ancestries are the general ancestry codes of IPUMS USA (variable ANCESTR1,
"Ancestry, first response"; codebook at usa.ipums.org). IPUMS groups the ancestries people
report in the Census and ACS into broad world regions. The codes are written for people to
describe their own ancestry; here they are applied to surnames.

Input:  ../../data/name_origin/<tag>/names_<tag>.csv (scopus_author_id, surname, given_name)
Output: ../../data/name_origin/<tag>/origin_<rater>.csv (one file per rater)

(Earlier drafts used linguistic-origin categories and then the OMB race/ethnicity
categories; this IPUMS version replaced both.)

---

## Instructions to the rater

You are classifying the likely ancestry of surnames, the way a research assistant would
code names by hand for an academic study. The people are economics faculty at US universities.

Read the CSV file at the input path. For every row, classify the **surname** into exactly one
of these groups (use the code in the first column), and give the specific **ancestry** within
it:

| Code                     | IPUMS group                                   | Ancestries in the group (IPUMS)                                                   |
|--------------------------|-----------------------------------------------|-----------------------------------------------------------------------------------|
| western_europe           | Western Europe (except Spain)                 | english, scottish, welsh, irish, german, dutch, flemish, belgian, french, swiss, austrian, italian, portuguese, greek, cypriot, maltese, basque, danish, norwegian, swedish, finnish, icelander, luxemburger |
| eastern_europe           | Eastern Europe and Soviet Union               | polish, russian, ukrainian, belarusian, czech, slovak, hungarian, romanian, bulgarian, serbian, croatian, slovene, bosnian, macedonian, albanian, lithuanian, latvian, estonian, georgian, azerbaijani, uzbek, kazakh, tatar |
| hispanic                 | Hispanic (incl. Spain)                        | spaniard, catalonian, galician, mexican, puerto_rican, cuban, dominican, argentinean, chilean, colombian, peruvian, venezuelan, other Central or South American |
| west_indies              | West Indies (non-Hispanic Caribbean)          | jamaican, haitian, trinidadian, barbadian, other West Indian                      |
| non_hispanic_latin_am    | Non-Hispanic Central and South America        | brazilian, guyanese, surinamese                                                   |
| north_africa_sw_asia     | North Africa and Southwest Asia               | egyptian, moroccan, algerian, tunisian, lebanese, syrian, palestinian, jordanian, iraqi, iranian, israeli, turkish, armenian, kurdish, arab, other Middle Eastern |
| subsaharan_africa        | Subsaharan Africa                             | nigerian, ghanaian, ethiopian, eritrean, kenyan, somali, sudanese, south_african, other African |
| south_asia               | South Asia                                    | asian_indian, pakistani, bangladeshi, bengali, sri_lankan, nepali, afghan, punjabi |
| other_asia               | Other Asia                                    | chinese, taiwanese, japanese, korean, vietnamese, filipino, thai, indonesian, malaysian, cambodian, burmese, singaporean, mongolian |
| pacific                  | Pacific                                       | hawaiian, samoan, tongan, fijian, other Pacific Islander                          |
| north_american           | North American (non-Hispanic)                 | american_indian (Native American surnames only; see rule 4)                       |
| unknown                  | Cannot tell with reasonable confidence        |                                                                                   |

For the **ancestry**, write one lowercase word or phrase with underscores, preferably one of
the ancestries listed for that group (e.g. `german`, `asian_indian`, `chinese`, `iranian`).
If none fits, write `other_<code>` (e.g. `other_western_europe`). For `unknown`, write
`unknown`.

Rules:
1. Classify the origin of the **surname** itself. The given name is provided only to help
   resolve surnames shared across several origins. Do not classify by the given name alone.
2. Use your own knowledge of names only. Do not look anything up and do not use knowledge of
   the specific person (their nationality, biography, or where they studied). The goal is
   what a coder would infer from the name, applied the same way to everyone.
3. Follow IPUMS's placements, even where they differ from everyday usage: Spanish surnames go
   to `hispanic` (ancestry `spaniard`, or the country if clear); Portuguese, Greek and Finnish
   surnames go to `western_europe`; Brazilian surnames that are clearly Brazilian rather than
   Portuguese go to `non_hispanic_latin_am`, otherwise Portuguese-form surnames go to
   `western_europe` (ancestry `portuguese`); Israeli, Turkish and Armenian surnames go to
   `north_africa_sw_asia`; Afghan surnames go to `south_asia`.
4. English-language surnames (e.g. Smith, Johnson, Williams) go to `western_europe` with the
   ancestry the surname comes from (`english`, `scottish`, `welsh`, `irish`), not to
   `north_american`. Use `north_american` only for surnames of Native American origin.
5. IPUMS has no Jewish ancestry category. Classify Jewish surnames by the language and country
   of the surname's form: German or Yiddish-German forms go to `western_europe` (ancestry
   `german`); Polish, Russian or other Slavic forms go to `eastern_europe` (ancestry `polish`,
   `russian`, etc.); modern Hebrew surnames go to `north_africa_sw_asia` (ancestry `israeli`).
6. Use `unknown` only when no group is reasonably likely.
7. Give a confidence for each row: `high`, `medium`, or `low`.
8. Classify every row. Do not skip, merge, or reorder rows.

Write a CSV file to the output path with exactly these columns, one row per input row:

    scopus_author_id,surname,group,ancestry,confidence

Keep `scopus_author_id` exactly as it appears in the input (as text). Use the group codes
exactly as written in the table above.
