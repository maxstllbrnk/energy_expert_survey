# Meeting of 25 November 2026: decisions and to-dos

Max Stellbrink with coauthor and supervisor. The slides are `meeting.pdf` in the folder
`meeting_261125` of the output, built by `R/meeting_deck_261125.R` from the full runs of
the grouped estimation scripts.

## Decisions

1. **The heat pump share of the past year leaves the model.** This is the share of heat
   pumps among the systems an HVAC installer installed (Q11b), or an energy adviser or
   chimney sweep recommended (Q10b), last year. The reason is an argument of revealed
   against stated preferences: the share is what the expert did, the vignettes are what the
   expert says they would recommend. Instead, the shares serve as a rough check of the
   vignette answers (to-do 2).
2. **The interaction of construction year and heat demand goes to the appendix.** The model
   with it (step 1: a house built in 2000 at 70 kWh/m²) can still be estimated, but it is
   not part of the main specification.

## To-dos

1. **Who took a course on heat pumps** in the last three years (Q24, `hp_course`).
2. **The heat pump shares as a check of the vignettes.** Compare, for example, how often an
   expert recommends a heat pump in the vignettes with the share of heat pumps the expert
   says they recommended or installed last year. As far as the data allow: it is only an
   approximation.
3. **How heterogeneous the experts are, given the attributes.** Go back to model (4), with
   group-specific means of the random constants, and model (6), with group-specific means
   and covariances. In each, compare the probability of recommending a heat pump, or the
   AMEs, with the random constants at their 10th percentile and at their 90th percentile:
   a baseline of how much the experts within a group differ before further variables
   enter. At the end, repeat the exercise with the expert's characteristics in the model,
   to see how much of the heterogeneity is left.
4. **BAFA data:** merge the heating systems installed according to the BAFA data to the
   experts at postcode level.
5. **Rank the vignettes** by their share of heat pump recommendations, to see the
   heterogeneity across vignettes better.
6. **A map of the arms:** where the experts with the district heating option (arm fw) and
   those without it (arm nofw) are, and how else the two arms differ.
7. **Review the metrics of the model-selection rule** (Max): in some cases it is not clear
   what a metric measures. Check each and adapt it where needed.

## Notes for the to-dos

Claude's notes, not discussed in the meeting; open until decided.

- **The main model.** `m4pe_s` is so far (4pe) with steps 1, 2, 6 and 7. The two decisions
  leave (4pe) with steps 2 and 6, the expected change in four categories and the course on
  heat pumps: to confirm. Also open: whether steps 7 and 8 (the share, and the chimney
  sweeps' own slope of it) are still fitted. The main model is set in the four estimation
  scripts; `R/run_output.R`, `R/functions/labels.R`, README, `docs/open_issues.md` and the
  project's R profile name it too.
- **Model (6)** without prices and expert characteristics is not estimated yet. (6pe), with
  them, is, and only in arm fw.
- **The 10th and 90th percentile need a definition.** The heat pump is the reference
  outcome, so its probability depends on all the random constants at once, and they are
  correlated. One option: the percentiles, over the simulated draws of the constants, of
  the probability of recommending a heat pump at the reference vignette. In (4) the
  constants have one covariance matrix for all groups, so only their means differ; (6)
  gives each group its own.
- **The shares cover every technology.** Q10b and Q11b give the share of each technology
  (`adv_share_<tech>_filled`, `mix25_<tech>_filled`), so the check need not stop at the
  heat pump. The shares are missing where Q10b was not asked (`docs/data_contract.md`,
  routing).
- **The vignettes ranked by arm.** District heating is an answer only in arm fw, which can
  lower the heat pump's share there.
- **The map of the arms.** The arm is routed by Q6a, not randomised, so the map and the
  comparison describe who is in which arm. The summary statistics already map, by state,
  the share of experts who answer that district heating is available in their service area
  (`map_district_heating_state_all`); arm fw also includes "not available, planned".
- **BAFA.** `experts.rds` holds the postcode of the firm (`plz`). Where the BAFA data come
  from, where they are stored and under which licence: TODO.
- **The rule was fixed before the results.** A metric changed now is a change to the rule:
  recorded with name and date in README, "How models are compared", and worth stating as
  such in the paper.
