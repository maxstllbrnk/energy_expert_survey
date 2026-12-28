# Robustness checks for the paper

Written on 2 and 3 December 2026 with the plan of the paper (`ToDos/paper_plan.md`, outside git); the three audits behind `ToDos/paper_measures_review.md` (outside git) added items 1.3 (second half), 2.7, 2.8 and 4.7 to 4.10, the review of the plan added 4.11, and the audit of the cleaning 3.9 and 3.10. Every item is Claude's proposal unless it is marked "promised" or names Max's decision. Moved here from `ToDos/` on 7 December 2026, with block 4 of `R_paper/`: it holds no model estimates, only descriptive counts of the data, so it can be tracked. Max's decisions on the items are in `ToDos/paper_decisions_261203.md` (outside git, as it quotes estimates).

**What `R_paper/` holds already (7 December 2026).**

- 1.2: the fits `house_without_yd` and `main_without_yd` behind the two models (`06_estimate_models.R`), and questions 2 and 3 with and without the term (`tab_year_demand_measures`, `09_explained.R`).
- 1.4: the fit `facts`, compared with Model 1 in `09_explained.R`.
- 4.5: share (a), the unadjusted share explained, is shown next to the noise share and the noise-adjusted share explained (`tab_explained_fw`, `tab_explained_nofw`).
- 4.8: the screen of the barely identified 0/1 terms in `09_explained.R`.
- 4.10: the jackknife over experts (CV3) for every fit in both arms (`06_estimate_models.R`), the standard errors of the text and of the research blocks' tests (README, "Changes to the protocol", 2026-12-04).
- 6.3: the fit `main_band` in both arms, a robustness check of the appendix (Max, 2026-12-06 and 2026-12-07); the main model keeps the prices as stated, within the bounds of the cleaning (a factor of 4 around the fuel's median since 2026-12-24, Max; 5 until then).
- 3.3, since 2026-12-24 (Max; README, "Changes to the protocol"): Model 2 fills every blank with the group's mean or share and has no dummy for a blank. Its two checks are fits of `06_estimate_models.R` in both arms: `house_complete` and `main_complete`, Models 1 and 2 on the experts without a blank in any question behind a term of Model 2, and `main_dummies`, Model 2 with a dummy per fuel for a blank price and for a blank expected change, the coding until then. `tab_blank_robustness` (`09_explained.R`, appendix) shows the noise-adjusted share explained under the three treatments; the tests, the parts and the coefficients side by side are in sections 14d and 19b of the check file. The column of the experts without a blank is shown only where Model 2 on them has at least `MIN_EXPERTS_PER_PARAMETER` experts per parameter (`config.R`: 4, Max, 2026-12-25, on Claude's recommendation; README, "Changes to the protocol"); below it the column is empty, the fit with the dummies checks the fill of the prices and the expectations only (the fill of the other characteristics, the revenue among them, has no check of its own there), and the check file still prints the fits, with a flag.
- 5.1, 5.2, 5.5 and 5.6: `fig_position`, `tab_draw` ("do experts stop at particular houses?"), `tab_completers`, and the response by profession in `tab_sample_flow` (since 2026-12-20; until then `tab_response`) with `map_response` (`03_describe_sample.R`, `04_validate_survey.R`). 5.1 shows the recommendations by position, not the attributes' effects.
- Pass 2 of the plan takes 1.7 with the second half of 4.9, 2.6, 2.8 (the figure), 5.3, and the joint test that Models 1 and 2 agree on the attributes (Max, 2026-12-07, decisions 14.14), and the Monte Carlo study of coverage, 9.1 (Max, 2026-12-08).

Apart from these, no item is part of the first pass, which shows the main results only. Three groups stand out:

- **Promised.** The registration or the public protocol of 28 November (README, "How models are compared") promises seven: 1.1, 1.2, 2.1, 2.3, 3.2, 4.1 and 4.6. Max's answers of 4 December promise two more: the complete cases of 3.3, and December's carbon term as a column of the appendix (7.1); Max's answers of 6 December one more, the registered coding of the heating at home (8.1). They are marked "promised" below. Each has to be run on the paper's sample before the paper is submitted; until then December's versions stand in (decision 8.14 of the plan).
- **Fits behind the two models**, built since block 1 (above): 1.2 (decision 8.2) and 1.4 (decision 8.13).
- **Proposed for the second pass of the main pipeline**, because they are cheap and protect a headline (decision 8.11): 1.7 with the second half of 4.9, 2.6, 2.8 (the figure) and 5.3; 4.8 (the screen) is in `09_explained.R` already.

**How their mixed logits are estimated** (Max, 2026-12-08, decisions 31.3). Every mixed logit of a robustness check is estimated as the final run is: with importance sampling, on the number of draws that the pilot settles. Its numbers then stand next to the main model's on one method, and each fit takes about as long as a fit of the final run. Check 1.5 (more draws, other starting values) is in part done by the check of the draws (sections 21, 22 and 22b of the check file) and by the second start of Model 2 in arm fw (decisions 28.3.2 (b)); what is left of it will be said when pass 2 starts (decisions 31.3).

How to read the columns:

- **Why**: the objection a referee would raise, which the check answers.
- **Cost**: "none" means the numbers follow from the saved main models; "minutes" means new code but no new estimation; "run" means new mixed logits in both arms (in arm fw a model of the main model's size took several hours in December, its effects several more).
- **December**: whether the run of December 2026 already holds a version. Those versions rest on the sample of 2,543 experts (before the district was required) and on the old code, so they show what to expect; for the paper each is run again in `R_paper`.

The order inside each block is my order of importance. Priority A: a referee will ask for it, or the registration promises it. Priority B: worth having. Priority C: only if something points to it.

## 1. The choice model

| # | Check | Why | Cost | December | Priority |
|---|---|---|---|---|---|
| 1.1 | Gas and oil as two outcomes (seven alternatives) | The registered choice set. Shows that grouping the two does not drive the answers to any of the three questions | run | scripts exist, results stale | A, promised |
| 1.2 | Without year × demand | The interaction was adopted by a test after results had been seen; the registered model has main effects only. The protocol says that the main model is reported with and without the term | two fits per arm, without effects, if they run behind the main models (decision 8.2 of the plan) | `r1`, `r2` | A, promised |
| 1.3 | Prices with one coefficient per technology (the registered form). A cheaper first step: the main model plus the expert's mean log price in the rows of "no recommendation" only | The main model gives every technology's own log price one coefficient. That restriction also moves "no recommendation", which has no price: the level of all prices an expert states then shifts every technology against that outcome, so the price coefficient is identified partly by whether experts who state high prices decline more often. The share explained for that outcome may depend on it | run | no | A |
| 1.4 | Main model with the facts alone: without the stated prices, the expected price changes and "heard of the carbon price" | Stated prices and beliefs may be coloured by the vignettes or restate the leaning. The share that the facts alone explain is the number of question 3 that nobody can attribute to the order of the questionnaire. It cannot be read off the parts by characteristic, which do not split that share (review, section 4.5) | one fit per arm, without effects, if it runs behind the main models (decision 8.13 of the plan) | no | A |
| 1.5 | More draws (2,000 and 4,000 Halton, or scrambled draws), and other starting values | Simulated ML: a likelihood that still moves with the draws, or a local maximum. In theory a model is the same whatever its reference outcome; with simulated draws its log-likelihood need not be, as an early version of the model showed | run | no | A |
| 1.6 | Another reference outcome (the gas or oil heating) | With a full covariance matrix the model does not depend on the reference; this shows it numerically. The pair measures should not move | run | no | B |
| 1.7 | Multinomial logit without random constants | The benchmark for "is there heterogeneity at all": the gain in the log-likelihood, with the caveat that the test is on a boundary | minutes | no | A (could go into the main fit table) |
| 1.8 | Random constants without covariances | What the correlations add | run | no | C |
| 1.9 | One model over both arms, district heating available only in arm fw | Closer to the registration's single model; uses all experts for the attributes | run, and the likelihood code needs choice sets that differ by expert | no | C |
| 1.10 | Without the answers "no recommendation", or with coded free text set apart | "No recommendation" pools refusals with free text that could not be coded; it is the outcome where the measures behave worst | run | no | B |

## 2. Heterogeneity beyond the leanings

The main models let experts differ only in their leanings (random constants). These checks ask whether experts also differ in how they react to the house.

| # | Check | Why | Cost | December | Priority |
|---|---|---|---|---|---|
| 2.1 | Attributes × profession | Do the three professions read the same house differently? | run | `r2_slopes` | A, promised |
| 2.2 | A random slope on the one or two attributes that matter most (heat demand, urgency of the replacement) | Heterogeneity in the reaction to the house, which the random constants cannot hold. If it is large, "heterogeneity" in the paper needs the qualifier "in levels" | run, larger covariance matrix | no | B |
| 2.3 | Covariances of the constants by profession (assumption A4) | Is the spread the same inside each profession? | run | planned for after the slides | B, promised |
| 2.4 | Error scale by profession or by speed (heteroskedastic logit) | What reads as a different leaning may be a different consistency of answering. A referee from choice modelling would ask for this before most of the list: differences in scale and differences in taste are confounded in a logit | run, new likelihood code | no | B |
| 2.5 | Latent classes instead of the normal distribution, or the normal with a share of experts who never name an option | The normal is an assumption about the shape. Classes ("heat pump always", "depends on the house", "fossil") may describe the experts better. The audit of the measures showed with made-up numbers that three such types and a smooth normal give the same standard deviation of the leanings, and that the odds readings of it then describe neither. Moves to priority A if check 2.6 fails for an option | run (`gmnl`) | no | B |
| 2.6 | Does the normal fit: the number of heat pump recommendations per expert (0 to 6), observed against simulated from the house-only model; the same for the number of different technologies an expert names | The cheapest check of the shape of the heterogeneity, and readable without a formula | minutes | planned, not built | A (proposed for the main pipeline, see the plan) |
| 2.7 | Without a model: do the professions react to the attributes by the same number of percentage points (linear probability model with expert and vignette effects, block M of the old code), with a permutation of the profession labels as the reference distribution and Holm over the options | The companion of 2.1 that needs no mixed logit. The F test of the old code rejects a true null in 13% of samples at a nominal 5% with 600 experts (the audit's simulation on made-up data, 2 and 3 December 2026; its script was not kept), so it is not used as it is | minutes | block M, with the test that over-rejects | B |
| 2.8 | Is the leaning stable, or do experts repeat their last answer: the agreement of an expert's answers by their distance in the questionnaire; if it falls with the distance, a model with the previous answer as a term | Neither the random constants nor the variance of the expert effects can tell a stable leaning from carry-over between consecutive vignettes. The order of the vignettes was random, so the data can | minutes for the figure; a run for the model | no | A for the figure (proposed for the main pipeline, see the plan) |

## 3. The sample

| # | Check | Why | Cost | December | Priority |
|---|---|---|---|---|---|
| 3.1 | Without the district requirement (2,543 experts) | The requirement was introduced after results had been seen | none: these are December's models | `r1_yd`, `r2_yd` | A |
| 3.2 | Without the fastest and the slowest 5% | Registered | run. The fastest and slowest experts, not single vignettes, as registered ("very fast or very slow respondents") and as the paper says (Max, 2026-12-20); `vig_time` is per vignette, so which measure of an expert's speed sets the 5% (the median of their vignette times, say) is open. The house-only model is needed on the trimmed sample too, or no share explained can be computed | `r2_trimmed` (main model only) | A, promised |
| 3.3 | Complete cases, and blanks with their own dummy instead of the arm's mean | Setting a blank to the mean understates the spread of the characteristic and is biased unless blanks are random. Max, 4 December: the main model keeps the fill without dummies, and the fit on the complete cases is its check, promised; the dummies stay a B. Max, 24 December: the fill for every blank, the stated prices and the expected changes included, whose dummies leave Model 2; both checks are reported (built: `house_complete`, `main_complete`, `main_dummies`, `tab_blank_robustness`). A dummy for a blank lets not answering count as explaining why experts differ; the complete cases drop every expert with a blank anywhere (section 1 of the check file prints how many are left, by arm and profession), so their intervals are wider, and Model 1 is fitted on them too, or no share explained could be computed; their column is shown only at or above the bar on the experts per parameter (`MIN_EXPERTS_PER_PARAMETER`, 2026-12-25) | run | no | A, both built |
| 3.4 | Experts who ticked exactly one profession in Q2 | The profession follows a priority rule where several are ticked, and free text counts as adviser | run | no | B |
| 3.5 | Without the two soft-launch waves | Q6 and Q7 differed there | run | no | B |
| 3.6 | Weights that bring the sample to the frame's mix of professions and states | The sample is no probability sample; the mix of the three professions reflects the lists and the response rates, not the market | run with weights, new code | no | B |
| 3.7 | House-only model on everyone who answered all six vignettes, break-offs included | Completers are selected on persistence; the house-only model needs nothing asked after the vignettes | run | no | B |
| 3.8 | Without the experts who gave the same answer six times, as a bound | They may have ignored the vignettes. They are also the clearest case of a strong leaning, so this is a bound, not a correction | run | no | C |
| 3.9 | Without the experts who started the questionnaire more than once | One attempt per person is kept, the completed or the furthest. A person who started twice saw vignettes twice, possibly other houses or the other arm, so the kept answers come after a first exposure (audit of the cleaning) | run; first the count of such experts in the sample, which may be too small to matter | no | B |
| 3.10 | The cleaning rules the audit questions, each switched: the employees without the cut, free text behind "no recommendation" coded where it names a technology, prices in other units converted | Decision 8.15 of the plan settles which version is the main one; the other becomes the check | run, unless the counts show that a rule touches fewer than a handful of experts | no | B |

## 4. Measures and inference

| # | Check | Why | Cost | December | Priority |
|---|---|---|---|---|---|
| 4.1 | The reference models: main model + BAFA's installations, + time and risk preferences, + barriers and customers' criteria | How much more would the characteristics kept out by argument explain? | run | `r2_bafa`, `r2_preferences`, `r2_views` | A, promised |
| 4.2 | Standard errors clustered by district instead of by expert | Experts of one region share a market | minutes (the scores are saved) | no | B |
| 4.3 | A bootstrap over experts for the standard deviations and the shares explained, in arm nofw at least | Krinsky-Robb draws assume a normal estimator; a variance near zero is not | many runs | no | C |
| 4.4 | Effects at other households, averaged over every vignette of the design, and at one reference expert | The reference vignette is one house; the answer to question 1 should not hang on it. The set at a reference expert was for comparing runs | hours (Krinsky-Robb loops) | sets `observed_*`, `answers`, `neutral` | B |
| 4.5 | Shares explained without the correction for estimation error | Shows how much the correction moves | none | in `check_results.txt` | B |
| 4.6 | Cross-validated fit of the house-only and the main model | Does the main model predict better out of sample, or only fit better? The protocol lists it as reported, not deciding | many runs | pass 1 | C, promised: December's values can stand in for the draft |
| 4.7 | The shares explained for a population of experts: the covariance of the characteristics drawn again with the experts (a bootstrap of the experts' rows inside each Krinsky-Robb draw) | The intervals of the shares take the experts' characteristics as given, so they hold for the experts of the sample | minutes | no | C |
| 4.8 | The share explained for each option again without the coefficients that are barely identified (a standard error above about 1.5 or an absolute value above about 4) | A group that almost never names an option gets a coefficient the data cannot pin down; shares (b) and (b') take it squared | none | no | A (built: the screen of `09_explained.R`) |
| 4.9 | A Wald test that the leanings are uncorrelated, and the likelihood-ratio statistic against no heterogeneity | Standard lines a referee expects next to the standard deviations | none; the multinomial logit takes seconds | no | B (the second is proposed for the fit table) |
| 4.10 | A covariance matrix that leaves out one expert at a time, for the main model in the smaller arm | The sandwich clustered by expert is too small for a term that few experts carry: in the audit's stand-in simulation on made-up data (3 December 2026; its script was not kept) the standard error of a dummy with 3% at one level was about 10% too small with 600 experts, and a Wald test of its block rejected a true null in 13 to 18% of samples at a nominal 5%. The remedy was not tested by the audit | minutes to hours (the per-expert Hessians) | no | A for the smaller arm, as the table of the characteristics' tests is a candidate for the main text; B otherwise |
| 4.11 | A placebo: the main model with the experts' characteristics shuffled across experts, a few times, in the smaller arm | Share (a) is an unadjusted $R^2$. Its noise part is computed from the covariance matrix; the placebo measures it directly, as the shuffled characteristics explain nothing by construction | several runs of the main model in arm nofw | no | B |

## 5. The survey

These need no model. Most belong in the appendix on the survey; the plan lists which of them are exhibits already.

| # | Check | Why | Cost | Priority |
|---|---|---|---|---|
| 5.1 | Recommendations and attribute effects by the position of the vignette (1 to 6) | Learning or fatigue | minutes | A |
| 5.2 | Break-off at a vignette against the attributes shown | A break-off that depends on the house would threaten the randomisation among completers | minutes | A |
| 5.3 | Attribute effects from a linear probability model, by profession and by arm | Model-free version of question 1 | minutes | A (proposed for the main pipeline, see the plan) |
| 5.4 | Time per vignette against the answer given and against "no recommendation" | Speeders | minutes | B |
| 5.5 | The sample against break-offs on everything asked before the vignettes (until 2026-12-21 the completers; Max) | Selection into completing | exists | A |
| 5.6 | The sample against the sampling frame by profession and state | Selection into answering | exists | A |

## 6. Added on 3 December 2026, from Max's notes on the plan

What Max moved here on 3 December ("for later", "robustness list"), and the checks that follow from his questions. The decisions and my answers are in `ToDos/paper_decisions_261203.md` (outside git). Item 3.10 changes with them: the main version now takes the employees as answered, without the cut of the tails, so the version with the cut is the check; and the free text behind "no recommendation" is item 6.1.

| # | Check | Why | Cost | Priority |
|---|---|---|---|---|
| 6.1 | The free text of the survey read and coded: the texts behind "no recommendation", the service area (Q6, with the distances that the rule for "nicht mehr" reads as "offers no service"), the degree (Q22), the category of the firm (Q2) | Max, 3 December: free text is not analysed for now, in any question. A text behind "no recommendation" that names a technology is a recommendation the outcome hides; a text of Q6 or Q22 that no rule maps is a blank that is not random. Joins 1.10 | the texts are personal data: Max or a coauthor reads them; then a run | B |
| 6.2 | Without the energy advisers by the text of Q2 alone (84 completers by the cleaning report of 29 November); with 3.4, the experts who ticked exactly one profession | Max asked whether the definition of the three professions holds where categories overlap. The priority rule (HVAC, then chimney sweep, then energy advice) decides for about 170 completers who ticked a trade and energy advice; the 84 are advisers only because they wrote something under "other" | run | B |
| 6.3 | Prices kept only within a factor of 2 of the fuel's median (the cleaning accepted a factor of 5 until 24 December, and accepts a factor of 4 since; Max, 2026-12-24: "4 times the median as the main and the 2 times the median as the robustness"; the counts in the next column are of 4 December, under the factor of 5); the others count as not known | An answer in another unit that the rules did not recognise stays in the log price as it is. The counts of `R/check_cleaning.R`, section 4, run by Max on 4 December on the paper's sample (2,489 experts), usable prices below half / above twice the fuel's median: gas 5 / 93 of 2,017; heat-pump electricity 104 / 3 of 2,052; district heating 17 / 166 of 1,511 (11% above); oil 26 / 46 of 1,791; pellets 5 / 15 of 1,567. Heat-pump electricity below half may be a price per kWh of heat; district heating above twice may in part be genuine, as tariffs differ between networks, so the band would drop true prices too. Raised from B to A on 4 December after these counts and the full run of the paper's models (Claude's proposal, agreed by Max on 4 December) | run | A |
| 6.4 | The stated level of the carbon price (Q18b): the log of the midpoint of the stated range in the rows of the gas or oil heating, one coefficient, with a dummy for no estimate | "Heard of the carbon price" is yes for about 97% of the completers, so its coefficients rest on a handful of experts per option; the stated level varies. It was asked after the vignettes and only if Q18 is yes, which is why it is not a term of the main model by the rule of 28 November | run | B: the carbon price left the main model (Max, 4 December) |
| 6.5 | The vignette answers against BAFA's funded heat pumps at the expert's postcode and district, as a table (`tab_practice_bafa`, block N of the old summary statistics) | Max, 3 December: BAFA enters the main pipeline as a fourth map only; the table is for later | minutes, exists in `R/summary_statistics/section_validation.R` | C |
| 6.6 | The sample against official figures of the three professions (number of firms, employees, regional mix) | Max, 3 December: to check at some point later. How far the sample is from the population of each profession, beyond the sampling frame (5.6) | minutes once the figures are found; the sources are open | B |
| 6.7 | The manufacturers of the heat pumps installed (Q11c) | Max, 3 December: not looked into for now | minutes; a name is shown only if 10 experts or more wrote it | C |

## 7. Added on 4 December 2026

From Max's answers of 4 December (`ToDos/paper_decisions_261203.md`, section 7, outside git).

| # | Check | Why | Cost | Priority |
|---|---|---|---|---|
| 7.1 | The main model with December's term "heard of the carbon price" (Q18), as one column of the appendix | Max, 4 December, from the review of that day: the term left the paper's main model before any of its models was estimated, and the column shows what leaving it out changes. Its coefficients rest on the few experts who have not heard of it, so the jackknife's standard errors matter most there | run | A, promised |

## 8. Added on 6 December 2026

From Max's answers of 6 December (`ToDos/paper_decisions_261203.md`, section 18, outside git; README, "Changes to the protocol", 2026-12-06).

| # | Check | Why | Cost | Priority |
|---|---|---|---|---|
| 8.1 | Model 2 with the registered coding of the heating at home, four groups: "other or not stated" a group of its own, with its own dummy, as one column of the appendix | Max, 6 December: the group joined the reference after the paper's models had been estimated, as it mixes the answer "other" with blanks and two of its cells held fewer than 10 experts in arm nofw. The column shows what the change does; the README promises it. Since 24 December (Max) a heating not stated is a blank in Model 2, at the group's shares of the two dummies, and only the answer "other" stays in the reference group; the check is unchanged | run | A, promised |

## 9. Added on 8 December 2026

From Max's answers of 8 December to the review of the econometrics report (`ToDos/report_review_261208.md`, Q5, outside git).

| # | Check | Why | Cost | Priority |
|---|---|---|---|---|
| 9.1 | A Monte Carlo study of coverage: data sets simulated from Model 1's estimates at the size of arm nofw (its experts, their numbers of answered vignettes, houses drawn as in the survey), each estimated as the final run is, counting how often the 95% intervals from the sandwich and from the jackknife over experts cover the true coefficients, the standard deviations and correlations of the tastes, and share (a). Run on the synthetic data, with fewer draws; Claude can run it | Max, 8 December: is the jackknife valid for a mixed logit, and not only for linear regression? Its form is the one-step jackknife over clusters of the GEE literature (Lipsitz, Laird and Harrington 1990), numerically close to Mancl and DeRouen's (2001) small-sample correction, and with many experts it equals the sandwich; simulations with clustered binary outcomes show the plain sandwich too small with few clusters and the correction at or above 95%. No study covers a mixed logit on simulated draws, or our thin cells; this one does. The report says what is and is not tested until then | about half a day of code and some hours of computing | A |

## 10. Added on 24 December 2026

From Max's decisions of 24 December on how Model 2 treats a blank (README, "Changes to the protocol", 2026-12-24). The two checks he asked for are item 3.3, built. What is left:

| # | Check | Why | Cost | Priority |
|---|---|---|---|---|
| 10.1 | Multiple imputation of the blanks: each blank drawn several times from the answers of similar experts, Model 2 estimated on each completed data set, the results combined | The fill at the group's mean adds no spread for the experts with a blank, so the characteristics explain a little less than they would if every answer were known; the complete cases avoid that at the cost of most of the sample. Imputation lies between the two, but needs a model of each answer and one mixed logit per imputed data set. Not chosen on 24 December (Claude's explanation of the options, Max's choice of the fill with the two checks) | several runs of Model 2 per arm, new code | C |
| 10.2 | The four codings as they were until 24 December, together (the bounds of 5, a blank course as "no course", a heating not stated in the reference group, the dummies for a blank price and expected change) | `main_dummies` changes one of the four only, so it does not show what the four changes do together. The run of 20 to 23 December holds exactly that model | none, as long as the folder of that run is kept: Claude's proposal, open | B |
| 10.3 | Model 2 without the term of the revenue (Q4), the protocol's list of terms | The revenue entered on 24 December, after the results had been read, as a second measure of the firm's size next to the employees. The check shows what the term adds to the share explained and how far it moves the coefficients of the employees | none for the model as it was, as long as the folder of the run of 20 to 23 December is kept (it also holds the four codings as they were, 10.2); one fit per arm for the new codings without the revenue: Claude's proposal, open | B |
| 10.4 | The revenue in groups with dummies in place of the log of the class's middle | Q4 was asked in classes; one term in logs assumes that the advice moves evenly with the log of the revenue, and it sets a value for the open class above €3 million. Max asked about dummies on 24 December and chose the one term | one fit per arm: Claude's proposal, open | C |
