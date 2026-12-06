# The cleaned data

`R/run_cleaning.R` writes three files into `CLEAN_DATA_DIR` (secure). Everything else
starts from them.

## `experts.rds`: one row per person, key `resp_uid`

All columns of `survey_main` (the answers as the respondents gave them, German levels),
plus the columns below. A person who started twice keeps the furthest attempt: completed
before not completed, then the highest page, then the one started first.

| Column | Type | Meaning |
|---|---|---|
| `person`, `n_attempts` | chr, int | token (or `resp_uid` without one); started questionnaires of this invitation |
| `is_complete` | lgl | submitted the questionnaire |
| `expert_group` | factor | `Energy advisers`, `HVAC installers`, `Chimney sweeps`; `NA` if none can be assigned |
| `expert_group_note` | chr | `assigned`, `Q2 not answered`, `no category ticked` |
| `arm` | factor | `fw` (with the district-heating option), `nofw`; `NA` if unknown or answered in both. Use this, not `vig_arm` in `experts`, which holds only the arm that was observed |
| `last_question`, `last_section` | chr | the last question answered and its section, in English; `No question answered` and `NA` if no page was submitted |
| `last_question_position` | int | its position in `QUESTIONNAIRE`, 0 if no page was submitted |
| `price_<fuel>_kwh` | dbl | reported price in cent per kWh after the unit rules (below 1 euro, for oil up to 1.40 euro per litre; oil per litre, pellets per kg; not usable if more than 5 times above or below the median); `NA` if blank or not usable. `<fuel>`: `gas`, `hpelec`, `dh`, `oil`, `pellet` |
| `price_<fuel>_treatment` | chr | `blank`, `as reported`, `euro`, `per litre or kg`, `euro and per litre or kg`, `not usable` |
| `pexp_<fuel>_rise` | dbl | 1 if the expert expects the price to rise, 0 if not, `NA` if blank |
| `own_heating` | chr | answer of Q20, `Keine Angabe` if left blank; `NA` for everyone who stopped before Q20 and did not answer it |
| `own_heating_group` | chr | `own_heating` in four groups (Max, 2026-11-14): `Heat pump`; `Other renewable` (pellets, district heating, hybrid); `Conventional` (gas, oil); `Other or not stated` (`Sonstiges`, `Keine Angabe`, and everyone who stopped before Q20). The paper's models count `Other or not stated` with `Conventional`, their reference (Max, 2026-12-06; `OWN_HEATING_MODEL_GROUP` in `R_paper/functions/regressors.R`) |
| `heat_pump_at_home` | dbl | 1 if a heat pump heats the expert's home, else 0; `NA` for everyone who stopped before Q20 |
| `hp_course` | dbl | 1 if the expert completed a course on heat pumps, or as an electrician for heat pumps, in the last three years (Q24), else 0 (proposed by Claude, agreed by Max, 2026-11-14); a blank counts as no, also for everyone who stopped before Q24 (Max, 2026-11-14) |
| `hp_share_installed`, `hp_share_recommended` | dbl | the heat pumps' share in percent of the expert's own systems of the past year (Max, 2026-11-14): for HVAC installers of those installed in 2025 (`mix25_hp_filled`, Q11b), for energy advisers and chimney sweeps of the recommendations of the last year (`adv_share_hp_filled`, Q10b); `NA` for the other group and where the question was not answered |
| `hdd` | dbl | heating degree days of the expert's NUTS3 region in `HDD_YEAR`; `NA` without `nuts3` |
| `tp_score`, `risk_score` | dbl | staircase score in (0, 1); also `_cell`, `_levels`, `_complete`. z-scores depend on the sample: compute them in the script |
| `dem_birthyear_clean`, `dem_training_year_clean`, `firm_employees_clean`, `adv_households_clean`, `co2_est_low_clean`, `co2_est_high_clean` | dbl | the answer after the outlier rule, over everyone who answered, in this order: an answer outside the valid range is impossible (years 1920 to 2010 and 1930 to 2026; the others below 0); a carbon range whose lower end lies above its upper end loses both ends; the counts and carbon prices lose the 0.5% tails, the years do not; a training completed before the age of 15 (`TRAINING_MIN_AGE`) loses its year (Max, 2026-11-14) |
| `age` | dbl | `SURVEY_YEAR` minus `dem_birthyear_clean` |
| `years_since_training` | dbl | `SURVEY_YEAR` minus `dem_training_year_clean` (Max, 2026-11-14) |
| `interview_minutes` | dbl | LimeSurvey's total time; for a break-off, the time until the break-off. Not trimmed: use medians and quartiles |
| `adv_share_<tech>_filled`, `mix25_<tech>_filled` | dbl | share of Q10b and Q11b for an expert who gave shares, 0 where left blank; `NA` for the others, and for an expert with a share of the question outside 0 to 100. `<tech>`: `hp`, `pellet`, `dh`, `gas`, `oil`, `hybrid`, `other` |
| `is_owner` | dbl | Q0a: 1 if owner or managing director of the firm, 0 if not, `NA` if blank (a research term of the main model, Max, 2026-11-28, as are the next five) |
| `log_employees` | dbl | Q3: log(1 + `firm_employees_clean`); `NA` if blank or removed by the outlier rule, its 0.5% tails included (that it starts from the cleaned answer: Claude's proposal, 2026-11-28, open) |
| `service_area` | chr | Q6 in distance bands: `Up to 20 km`, `Up to 50 km`, `Up to 100 km or nationwide` ("bundesweit" joins up to 100 km, as the soft launch did not offer it); `NA` if blank, "Bietet keine an" or other free text |
| `private_main_customer` | dbl | Q7: 1 if private households are ranked first, 0 if another customer group is, `NA` if blank (the soft launch's "weiß nicht" is `NA`). The paper's models take 1 minus it, blanks filled, as `other_main_customer`, against the private households (Max, 2026-12-06) |
| `heard_carbon_price` | dbl | Q18: 1 if the expert has heard of the carbon price on heating fuels, 0 if not, `NA` if blank |
| `education_group` | chr | Q22 in two groups (Max, 2026-11-29; three from 2026-11-28 to 29): `Vocational training` (no degree, an apprenticeship, a master craftsman or technician) or `University degree`; `NA` if blank or free text that the recode could not map |
| `barriers_renewable`, `barriers_dh`, `barriers_conventional` | dbl | Q19a to c: the number of barriers ticked, without "I see no barriers"; `NA` if the page was submitted without any tick, or not reached (for a reference model; Claude's proposal, 2026-11-28, open) |
| `main_criterion` | chr | Q28: the criterion ranked first, as `Cost` (long-run total cost, investment cost, subsidies), `Technical` (enough heat in cold weather, feasibility, durability, quick installation) or `Future-proof`; `NA` if blank (for a reference model; Claude's proposal, 2026-11-28, open) |
| `bafa_heat_pumps`, `bafa_biomass`, `bafa_solar_thermal` | int | BAFA's funded systems at the expert's postcode, by technology (`BAFA_DIR`, on the secure drive; Max, 2026-11-29): every row of BAFA's proofs of use (applications of 2021 to 2023, whatever the year in operation), one per funded building, at the site's postcode (`STANDORT_PLZ`); only at a geographic postcode (`plz_in_nuts_list`), with 0 there without any row; `NA` at any other postcode, also where BAFA has rows at it, or without a postcode (Claude's proposals, 2026-11-29, open) |
| `bafa_log_heat_pumps` | dbl | log(1 + `bafa_heat_pumps`), the term of the reference model `r2_bafa` (Claude's proposal, 2026-11-28, open) |
| `bafa_district_heat_pumps`, `census_district_buildings`, `bafa_district_heat_pumps_per_building` | int, dbl, dbl | The expert's district, its NUTS3 region (Max, 2026-11-29): BAFA's heat pumps at its geographic postcodes, the residential buildings (Wohngebäude) of the census of 2022 (`CENSUS_FILE`), and their ratio; `NA` without `nuts3`, as for the degree days. In no model |

The answers of `survey_main` by block: `firm_*` (Q0 to Q6a, with `plz`, `bundesland`,
`nuts3`, `firm_radius_recoded`), `resp_*`, `price_<fuel>`, `pexp_<fuel>`, `co2_*`, `mix25_*`,
`brand_top1`, `tp_*`, `risk_*`, `svc_*`, `adv_*`, `barr_<ren|dh|conv>_<option>`,
`cust_rank1..6`, `crit_rank1..8`, `dem_*` (with `dem_education_recoded`), `cpd_*`,
`fb_comment`, `time_*` (response times in seconds), `meta_*` (LimeSurvey), and the flags
`wave`, `target_group`, `versandrunde`, `is_softlaunch`, `reached_vignettes`,
`n_vignettes_answered`, `arm_conflict`.

Routing, and so `NA` by design (the LimeSurvey logic file, checked 2026-11-15): Q0b only if
not the owner; Q8 and Q10a only for firms that ticked energy advice or chimney sweeping in Q2,
so not for offices that ticked only engineering or only "other", which count as energy
advisers; Q10b only if Q10a is at least 1; Q11b only for HVAC firms, Q11c only with a share
above 0 in Q11b; Q18b only if the carbon price is known; Q24a only with other training. So
`hp_share_recommended` is missing for every adviser who is one only through engineering or
"other", and for every adviser or sweep who advised no household on replacing a heating (or
left Q10a blank). Soft-launch caveats: Q6 had no
"bundesweit", Q7 was a different ranking task (`is_softlaunch`).

## `vignettes.rds`: one row per person x vignette, key `resp_uid` x `vig_num`

Six rows per person, also for those who broke off (the design is known either way). Left out:
the further attempts, and the one expert who answered in both arms.

| Column | Meaning |
|---|---|
| `vig_num` | 1 to 6, the position in the questionnaire |
| `vig_arm`, `arm_source` | the arm of this expert; `answered`, `routed from Q6a`, `unknown` |
| `vig_rec` | the recommendation, factor with seven levels in German; `NA`: not answered |
| `vig_rec_other` | free text of `Keine Empfehlung` |
| `vignette_id` | which of the 128 design combinations |
| `att_image`, `att_couple_age`, `att_income`, `att_current_heating`, `att_replacement_timing`, `att_build_year`, `att_heat_demand`, `att_heat_distribution`, `att_renovation` | the attributes, character, exactly as in the data (`DESIGN_LEVELS` in `labels.R`) |
| `vig_time`, `vig_group_time` | seconds |
| `vig_cost`, `vig_cost_source`, `vig_cost_time` | cost question, last vignette only |
| `expert_group`, `is_complete` | as in `experts.rds` |

## `reference_values.rds`: list, aggregates only

Over the completed questionnaires of the three groups in both arms, so that both estimation
scripts can share one reference expert:

- `prices`: one row per fuel: `n`, `median`, `lower`, `upper` (the bounds of the unit rule),
  `mean`, `q25`, `q75`
- `expectations`: one row per fuel: `answered`, `share_rise`
- `own_heating`: named vector, the share of each answer of Q20, `Keine Angabe` included
- `own_heating_group`: named vector, the share of each of the four groups
- `hp_course`: the share with a course on heat pumps
- `covariates`: one list per variable, `age`, `years_since_training`, `hp_share_installed` (over the HVAC installers who answered), `hp_share_recommended` (over the advisers and sweeps who answered), and since 2026-11-28 `log_employees`, `tp_score`, `risk_score`, `barriers_renewable`, `barriers_dh`, `barriers_conventional` and `bafa_log_heat_pumps`: `n`, `mean`, `q25`, `q75`
- `hdd`: list: `year`, `n`, `mean`, `q25`, `q75`
- `availability` (2026-11-28): one row per candidate of the main model x arm, over all completers of the arm: `candidate`, `question`, `variable` (the column that is `NA` where it was left blank), `blank` (what the models do with a blank), `rule` (whether the rule of 95% decides that it enters the main model), `arm`, `completers`, `answered`, `share_answered`, `passes_in_arm`, `passes` (in every arm; a candidate with several columns needs each), `blanks_in_sample` (blanks among the arm's completers with a group, which the estimation scripts fill)
- `availability_share`: 0.95, the share of the rule (Max, 2026-11-28)
- `arm_values` (2026-11-28): by arm, the values that fill a blank: for each variable whose `blank` is the arm's mean or share, its mean over the arm's completers with a group (`fw`, `nofw`, then the variable), or for a categorical one the share of each level among those who answered
- `n_experts`, `date` (`has_bafa`, whether BAFA's data were merged, from 2026-11-28 to 2026-11-29: they are now required)

## The sampling frame: `load_frame()` in `R/functions/frame.R`

One row per contacted person: `frame_id`, `type`, `plz`, `expert_group`, `is_tonline`,
`bundesland`. The e-mail address identifies a contact and does not leave the function. A row
without an e-mail address could not be invited and is left out, and counted (Max, 2026-11-09).
Only `run_summary_statistics()` needs the frame, for the response rates of the full sample.
`load_versand()` gives the dispatch log, one row per wave.

## The cleaning report: `OUTPUT_DIR/cleaning/cleaning_report.xlsx` and `.rds`

One sheet per topic: `overview`, `rules`, `settings`, `waves`, `attempts`, `arms`,
`expert_groups`, `prices`, `expectations`, `own_heating`, `outliers`, `shares`, `preferences`,
`geography`, `availability` and `fill_values` (the rule of 95% and the values that fill a blank,
2026-11-28), `bafa_rows` (BAFA's rows by technology, with how well their postcodes match),
`bafa_years` (every row by year of application and year in operation, with or without a
postcode, a blank year for the rows without that date), `bafa_status`, `bafa_states` (the
rows whose state is not their postcode's, by pair of states), `bafa_dates` (the forms of the
dates in text that could not be read, a digit as 9 and a letter as a) and `bafa_persons` (the experts
they reach; all 2026-11-29, `bafa` the day before), `bafa_districts` (the heat pumps per building
of the districts), `variables`. The raw stage adds `raw_checks`, `harmonisation`, `recodes` and
`data_quality`. `section_cleaning()` reads the `.rds` for the tables of the data appendix.

## Rules for outputs

Aggregates only. The summary statistics, the exhibits of the models, the cleaning report, the
log of `compute_ames()`, the fit of `compare_models()` and `results.xlsx` show every cell,
however few answers, experts or contacts are behind it, and the exhibits and decks may go to
the coauthors and into the paper as they are (Max, 2026-11-24); until then a statistic
rested on at least 10 answers and a response rate on at least 30 contacted persons. A name
taken from free text (the manufacturer of Q11c) is shown only if at least
`MIN_FREE_TEXT_MENTIONS` = 10 experts wrote it (Max, 2026-11-24). The files that come to Claude
(`check_results.txt` of `R/check_results.R` and of `R_paper/check_results.R`,
`check_cleaning.txt` of `R/check_cleaning.R`, the log of `tests/test_paper_equivalence.R`)
print every count and every share as it is, however few experts are behind it (Max,
2026-12-04: the minimum cell is there so that no answer can be assigned to an expert, which a
count does not do; "show the counts and shares everywhere"). The minimum cell `MIN_N` = 10
holds there only for a mean or a quantile: in `R/check_results.R` a probability or an effect
averaged over fewer than 10 observed experts (a state, an answer) prints as "<10" and enters no
comparison, as it is a mean of the model's predictions, which for one expert is that expert's
own prediction; and the cleaning and `R_paper/02_define_sample.R` stop if a reference value
would rest on fewer answers. Until 2026-12-04 a number in
`check_results.txt` and `check_cleaning.txt` rested on at least 10 experts, and in
`check_cleaning.txt` a count of 0 printed as "none" only among 10 experts or more. A count at
the edge of an answer's range (0 employees, a distance above 100 km) may be shown (Max,
2026-12-03). The two counts per fuel in `check_cleaning.txt` of the usable prices below half and
above twice their median are Claude's proposal of 2026-12-03, agreed by Max with the prices on
2026-12-04: a 0 there bounds the smallest or the largest usable price by the median. No table
prints a minimum or maximum as such; the summary statistics may show a single answer where a
cell is that small (Max, 2026-11-24).
