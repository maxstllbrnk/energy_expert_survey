# Notes on the data

What was found while building the cleaning, for whoever has to rely on it. The rules
themselves are in the comments of `R/cleaning/`; the columns are in `docs/data_contract.md`.

## How waves are merged

Columns are matched to the raw exports **by question code**, never by position. The CSV headers
carry the code (`"Q24[SQ005]. Haben Sie …"`), so a wave with a different number of columns still
lines up.

This matters: the two soft-launch waves have 415 and 416 columns where the main waves have 417. `Q24a` does not exist in either, wave 334335 has an extra sixth rank on `Q7`, and the numeric
`groupTime<id>` values differ in every wave, so group times are matched on their German label, which is identical across all twelve.

The column separator is read off each file's header rather than assumed. The LimeSurvey export dialog decides it, and it has already changed once between export batches (semicolon to comma); assuming the wrong one reads a whole file as a single column and fails much later, looking like a naming bug.

The self-test proves the alignment: all nine design attributes must jointly resolve to a row of
`vignetten_kombinationen.xlsx`, which cannot happen by chance if columns are misaligned.

## Time and risk preferences

`R/cleaning/00_preferences.R` turns the two staircases (`tp_*`, `risk_*`) into scores: the
quantitative component of the Global Preference Survey (Falk, Becker, Dohmen, Enke, Huffman and Sunde 2018, QJE, section II.B). Each expert makes up to five binary choices, each setting the terms of the next, closing in on their point of indifference. Five choices sort them into one of 32 ordered cells.

The published GPS measure combines the staircase with a Likert self-assessment, weighted 71/29 for patience and 47/53 for risk taking. This questionnaire has no such item, so these scores are the
staircase alone: a valid ordering of experts, not comparable to published GPS country means.

- **Not everyone gets five levels.** LimeSurvey never generated `Time5ABBA` or `Time5ABBB`, so an
  expert whose first three time answers were A, B, B stops after four. Others broke off. A shorter path gives a wider cell, and its midpoint is exactly the average of the two cells it contains, so nobody is pushed in either direction. Use `*_levels` to drop shallow paths; at depth 1 the score is only 0.25 or  0.75.
- **A z-score depends on who is in the sample.** Between everyone who answered and completers only, the scores move by up to 0.07 SD. So `experts.rds` holds only the scores, and a script that wants z-scores computes them on its sample.

## Bundesland

`bundesland` and `bundesland_source` are derived from the postcode `plz`; the questionnaire never asks for the state. The lookup is a plain CSV in Dropbox, built **once** by
`R/geodata/build_plz_bundesland.R`. Nothing in the pipeline downloads anything.

| Source | For | Licence |
|---|---|---|
| [BKG VG2500](https://daten.gdz.bkg.bund.de/produkte/vg/vg2500/aktuell/), the federal mapping agency | the official state keys and names, and the polygons for maps | dl-de/by-2-0 |
| [GeoNames postal codes DE](https://download.geonames.org/export/zip/DE.zip) | the postcodes, with the official AGS district key | CC-BY 4.0 |

The first two digits of the AGS are the official state key, so the state is read straight off the
postcode's district, with no geometry at all. Checked against a point-in-polygon join on the BKG
polygons, the two agree on 99.80% of GeoNames' 23,297 rows, and the exceptions are border cases. GeoNames' own state column is not used: it holds 23 spellings for 16 states and agrees with the AGS-derived state only 90.3% of the time.

Postcodes are Deutsche Post routing areas, not administrative units, so `bundesland_source` says how each one was reached:

| | |
|---|---|
| `plz` | in the lookup, and the postcode lies in one state only |
| `plz_border` | in the lookup, but it straddles a state line: assigned to the state holding most of it (32 of 10,812 postcodes) |
| `plz_prefix` | not in the lookup, but every postcode sharing its first three digits is in one state. Reproduces the right state 98.3% of the time (leave-one-out) |
| `unmatched` | five digits, but no such postcode exists in Germany: a typo, left as `NA` |
| `no_postcode` | Q0 was blank or unusable |

To rebuild with a newer vintage: `Rscript R/geodata/build_plz_bundesland.R refresh`, then rerun the cleaning.

## NUTS3

`nuts3` and `plz_in_nuts_list` come from Eurostat's postcode to NUTS correspondence (GISCO; postcodes 2025, NUTS 2024). The list puts every postcode in exactly one NUTS3 region, so there is no border or prefix rule: a postcode is either in the list or `nuts3` is `NA`.

The list holds only geographic postcodes. P.O.-box and large-customer postcodes are valid and keep `plz` and `bundesland`, but get no NUTS3 region, so no degree days. Of the 10,812 postcodes in the GeoNames lookup, 2,502 are not in Eurostat's list. The report gives counts only: a large-customer postcode can identify a firm.

24 postcodes are in Eurostat's list but not in GeoNames. Several look miscoded, because Eurostat puts them in a different state than their postcode area: 04728, 04730, 04731 and 04760 (Saxon postcodes) in Nordrhein-Westfalen, 06280 (Sachsen-Anhalt) in Schleswig-Holstein, and 57320 and 57350 (Siegen area) in the Saarland. An expert with one of these gets the Kreis, and so the degree days, of the other state. `nuts3` and `bundesland` can disagree for those and for 22113, 26954, 64754 and four postcodes on a state line. The cleaning report counts the disagreements.

## BAFA's funded heating systems

BAFA's export of 2024-07-05 of the BEG EM (Bundesförderung für effiziente Gebäude, Einzelmaßnahmen), with the funding up to 2023: three files in `BAFA/` on the secure drive, for heat pumps, biomass heating and solar thermal systems (`BAFA_FILES` in `config.R`). Each has one sheet, `<technology> VN` (`BAFA_SHEETS`; step 06 stops if a file has another sheet, which it would not read), with one row per proof of use (Verwendungsnachweis): a building whose system BAFA funded and that was installed and documented. The columns include the dates of application (`ANTRAGSDATUM`) and commissioning (`INBETRIEBNAHMEDATUM`), the postcodes of the site (`STANDORT_PLZ`) and of the applicant (`ANTRAGSTELLER_PLZ`), `STATUS`, the type of applicant and building, the number of systems (`ANZAHL_ANLAGEN_VN`; not in the solar file) and technical details. Licence: TODO.

The files are `.xlsb`, Excel's binary format, which `readxl` cannot read; step 06 reads them with `openxlsx2` (Max, 2026-11-29). The postcode is a number in the heat pump and solar files, which drops the leading 0 of 01067 to 09999, and text in the biomass file. Step 06 reads both as the number they show, and a postcode is a whole number from 01001 to 99998, as for the experts (`03_recode.R`), so text of four digits has lost its leading 0 as a number has. A synthetic run writes `.xlsx` files with the same columns, as R cannot write `.xlsb`. In the real biomass file the date of application is read as text (first run, 2026-11-29): where some cells of a date column are text, `openxlsx2` reads the whole column as text, a date cell as 2022-01-05. Step 06 reads that form and a German date (05.01.2022); anything else counts as no date, and the sheet `bafa_dates` shows the forms it could not read, a digit as 9 and a letter as a (Claude's proposal, open).

Step 06 counts, by technology and postcode, every row at the site's postcode, one per row, whatever the year it went into operation (Max, 2026-11-29; until then the same day, only the rows in operation in 2021 to 2023). The files hold the applications of 2021 to 2023, so the years in operation run into 2024, and the count is that cohort as far as the export of July 2024 shows it: a system whose proof of use came later is missing. An expert gets the count of a geographic postcode (Eurostat's list, as for the degree days), and 0 there without any row, as BAFA funded no such system there; any other postcode (a P.O. box, a large customer) or none gets `NA`, also where BAFA's file has rows at it, which can only be wrong postcodes (Claude's proposals, open). The postcodes are those of the funding years, while Eurostat's list is of 2025, so a postcode that changed in between can get 0 instead of its count.

The cleaning report counts what the rules do and how well BAFA's postcodes match (Max, 2026-11-29). `bafa_rows`, by technology: the rows without a usable postcode, the rows counted, and of those the rows at a geographic postcode, at one that only the lookup of states knows (a P.O. box or a large customer), and at one that neither list knows (changed since, or wrong); the rows whose state in BAFA's file is not the state of their postcode (postcodes in two states left out); and the geographic postcodes without any row. `bafa_states` lists those pairs of states: a whole state there would be a spelling, scattered rows wrong postcodes. `bafa_years` counts every row by the year of its application and by the year it went into operation, with a postcode or without, and a blank year for the rows without that date, so that each column sums to the rows. `bafa_status` counts the codes of `STATUS`, and `bafa_persons` the experts, among them those at a geographic postcode without any row of the three technologies, which is unlikely for a residential area.

Next to the counts at the postcode, step 06 adds the heat pumps per building of the expert's district, the NUTS3 region (Max, 2026-11-29): BAFA's rows at the geographic postcodes of the region, by Eurostat's list as for the experts, over the residential buildings (Wohngebäude, Max, 2026-11-29) of the census of 2022 (Zensus 2022, Gebäude- und Wohnungszählung, 15 May 2022; the published regional table in `census/` on the secure drive, sheet `CSV-Gebäude`, column `GEBAEUDEART_SYS_11`; until then the same day all buildings with living space, `GEBAEUDEART_SYS_1`). The census gives each Kreis by its official key (ARS); the BKG's list of districts (VG2500, `KREIS_SHP`) puts each key in its NUTS3 region. That list is of 2026 and has Hanau apart, a kreisfreie Stadt since 2026-01-01, which the census and NUTS 2024 still count in the Main-Kinzig-Kreis (DE719); the census has no row for Hanau, so DE719 keeps the buildings of the whole Kreis. The district avoids the crosswalk between postcodes and municipalities, which do not nest. A building with several dwellings counts once, the buildings are of May 2022 and the heat pumps of the applications of 2021 to 2023, and BAFA's rows include non-residential buildings, which the denominator does not count (Claude's notes; licence of the census: TODO). The sheet `bafa_districts` of the cleaning report summarises it.

The counts are the funded systems, not all installations: the BEG EM funds measures in existing buildings, not in new ones, and a system installed without funding is not in the files. Where much is built, or where fewer owners apply, they can understate the installations more than elsewhere.

## Working with renv

`renv` pins every package to an exact version, so that the pipeline gives the same result on any machine and in a year's time. `renv.lock` is the manifest and is committed; the library is private to the machine and is not. `.Rprofile` activates it whenever R starts in this folder.

| Command | When |
|---|---|
| `renv::status()` | is the lockfile in sync with what I'm using? |
| `renv::snapshot()` | I added a package: record it in the lockfile, and commit `renv.lock` |
| `renv::restore()` | new machine, or I just pulled: install what the lockfile says |
| `renv::update()` | deliberately move to newer versions, in a commit of its own |

`renv` finds dependencies by scanning `.R` files for `library()` calls, and records the R version but does not install R.
