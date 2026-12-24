################################################################################
# model_free.R — the measures of the answers without a model: the variance
#                components of a two-way linear probability model, estimated by
#                the method of moments from the agreement of pairs of answers;
#                the parts that the attributes and the characteristics explain;
#                the bootstrap over experts; the answers per expert without
#                differences between experts
# Inputs : labels.R, regressors.R (code_characteristics())
# Outputs: none
# Checks : no expert answered a vignette twice, on which every estimator rests;
#          one level per attribute and vignette
################################################################################
# A changed copy of R/functions/answer_measures.R (2026-12-04), under a new name,
# as tests/test_paper_equivalence.R (part E) compares the files that have the same
# name in R/functions and R_paper/functions. What changed, after the review of
# the measures (ToDos/paper_measures_review.md, section 5; agreed by Max on
# 2026-12-03):
#   - the baseline agreement, from which the variance of the house effects is
#     measured, is taken over pairs of houses with equal weights, as the
#     agreement at one house is. Before, it weighted every answer equally: on
#     average the same number, as houses are drawn uniformly, but with about half
#     as much noise again for a common option, and a bias had houses been
#     answered unequally often;
#   - no rule hides a share whose variance is near 0 (SHARE_MIN_SE): every
#     number is shown with its interval, and the notes say that the intervals
#     err on the wide side;
#   - the paper's one sample (sample.rds, answers.rds) and its one coding of the
#     characteristics (code_characteristics() in regressors.R), in place of
#     research_terms();
#   - the share of the expert effects that the profession alone explains, next
#     to the share of all characteristics;
#   - the measures within and between the professions and the F test of block M
#     are left out: they are on the robustness list.
#
# The method. The measures rest only on the random draw of the houses, the
# independence of the experts and of an expert's answers given the expert: no
# logit, no normal distribution, no reference option. Per arm. Each answer for
# option j is y = 1 for j and 0 otherwise, split as in a two-way linear
# probability model into the expert effect a (the expert's probability of j over
# the design's houses, less the share of j), the house effect h (the house's
# probability of j over the experts, less the share) and the rest e, so that
# p(1 - p) = Var(h) + Var(a) + Var(e). The variances are estimated by the method
# of moments, from shares of pairs of answers that agree, counting pairs of
# answers of different experts only, so that the noise of a single answer stays
# out:
#   - two experts, the same house: the share of agreeing pairs at each vignette,
#     averaged over the vignettes with equal weights. Its excess over the
#     baseline is Var(h);
#   - the same expert, two different houses: the share of agreeing pairs among
#     each expert's answers, averaged over the experts. Its excess over the
#     baseline of the same expert is Var(a);
#   - the baseline agreement: two experts at two houses, every pair of houses
#     with equal weight, the same house included. Its expectation is the square
#     of the share over the houses, so the agreement at one house less it is the
#     variance of the house effects over the houses;
#   - the baseline of the same expert: two experts at two different houses, each
#     expert counted once, which carries the same -Var(h)/127 of a draw without
#     replacement as the agreement of the same expert.
# Fleiss' kappa is the house's share of the variance, pooled over the options.
#
# Inference: a bootstrap over experts, the vignettes held fixed. A replicate
# draws the experts of the arm with replacement and counts an expert drawn k
# times with weight k. Two copies of one expert never form a pair, as the
# estimate never pairs an expert with themselves (Claude's proposal, agreed by
# Max, 2026-11-30). The interval: the estimate plus or minus 1.96 bootstrap
# standard errors, on the variance for a standard deviation (Claude's proposal,
# agreed by Max, 2026-11-29). For everything but the variance of the expert
# effects these intervals are too wide, as a replicate adds the sampling noise
# of an average of squares a second time (review, section 5.3). A share of the
# variance of the house or the expert effects, which can be near 0, has
# Fieller's interval instead (fieller_interval(); in place of the percentile
# intervals agreed that day, which would have carried the noise that each
# replicate adds again: Claude's recommendation, agreed by Max, 2026-12-04), and
# so does a value that 03_describe_sample.R corrects by a reliability
# (practice_validation()). Each use was checked for coverage at a known truth at
# the size of the smaller arm (tests/test_coverage.R; project profile). The
# noise correction of a variance explained is computed anew in every replicate,
# for the experts the replicate draws, in the house part (house_noise()) as in
# the expert part (expert_noise()), as a bootstrap applies the whole estimator to
# each draw: Claude's proposal for both parts after Max asked on 2026-12-05 that
# the problem of the correction held fixed be fixed ("we should make sure that
# the econometrics always checks out"), agreed by Max the same day. So the
# replicates centre on the estimate, which tests/test_estimators.R, section 10,
# checks (project profile, 2026-12-05). Until 2026-12-05 the house part held its
# correction fixed (agreed by Max, 2026-11-30).

# The bootstrap: replicates, and the seed, set right before the draws (project
# profile). Fewer in a synthetic run, which only tests the code.
AGREEMENT_REPLICATES <- if (USE_SYNTHETIC_DATA) 99 else 999
AGREEMENT_SEED <- 20261128
# qnorm(): the quantile of the standard normal, 1.96 for a 95% interval
INTERVAL_Z <- qnorm(0.975)

#' The levels of the design that are not the reference, one 0/1 column each, as
#' in the models
#'
#' @param data rows with the attribute columns of DESIGN_LEVELS (att_*)
#' @return list: values (matrix, one row per row of data, one column per level,
#'   named level_1, level_2, ...), and dummy_levels (the rows of DESIGN_LEVELS
#'   that are not the reference, with the name of their column)
attribute_dummies <- function(data) {
  dummy_levels <- DESIGN_LEVELS %>%
    filter(!is_reference) %>%
    mutate(column = paste0("level_", row_number()))
  values <- matrix(0, nrow(data), nrow(dummy_levels),
                   dimnames = list(NULL, dummy_levels$column))
  for (k in seq_len(nrow(dummy_levels))) {
    values[, k] <- 1 * (data[[dummy_levels$attribute[k]]] == dummy_levels$level[k])
  }
  list(values = values, dummy_levels = dummy_levels)
}

#' The weights of the experts in each bootstrap replicate: how often a draw with
#' replacement picks each expert, the vignettes held fixed. The seed is set here,
#' right before the draws (project profile).
#'
#' @param n_experts the experts, as many as weights
#' @param rows      the experts drawn from; the others keep a weight of 0
#' @param seed      AGREEMENT_SEED in the scripts; tests/test_coverage.R gives
#'   each simulated data set a seed of its own, so that their replicates differ
#' @return matrix, one row per replicate (AGREEMENT_REPLICATES), one column per
#'   expert
bootstrap_weights <- function(n_experts, rows = seq_len(n_experts),
                              seed = AGREEMENT_SEED) {
  weights <- matrix(0, AGREEMENT_REPLICATES, n_experts)
  set.seed(seed)
  for (r in seq_len(AGREEMENT_REPLICATES)) {
    # sample.int(): the experts drawn with replacement; tabulate(): how often
    # each was drawn, its weight in the replicate
    weights[r, rows] <- tabulate(sample.int(length(rows), length(rows),
                                            replace = TRUE), length(rows))
  }
  weights
}

#' The bootstrap standard error of each measure: the standard deviation over the
#' replicates in which it is defined; a replicate without, say, a pair to count
#' (NaN) leaves the measure out
#'
#' @param replicates matrix, one row per replicate, one named column per measure
#' @return named numeric vector, one standard error per measure
replicate_standard_errors <- function(replicates) {
  replicates[is.nan(replicates)] <- NA
  # apply(..., 2, sd): the standard deviation of each column
  apply(replicates, 2, sd, na.rm = TRUE)
}

#' The columns of code_characteristics() that the expert part regresses on, by
#' characteristic: those of the main model, and each fuel's price and expected
#' change as characteristics of their own, as the expert part regresses the
#' share of each option on them, where the models give an option's own price one
#' coefficient. As in Model 2 since 2026-12-24, a blank price or expected change
#' holds the group's mean or shares and has no dummy (until then price_<fuel>_na
#' and pexp_<fuel>_na were among the columns; Claude's reading of Max's decision
#' for Model 2, 2026-12-24).
#'
#' @param arm_name "fw" or "nofw"
#' @return named list, one vector of columns per characteristic, in the order of
#'   CHARACTERISTIC_LABELS
characteristic_columns <- function(arm_name) {
  fuels <- ARM_FUELS[[arm_name]]
  columns <- CHARACTERISTIC_TERMS
  columns$prices <- paste0("log_price_", fuels)
  columns$expectations <- c(paste0("rise_", fuels), paste0("large_rise_", fuels),
                            paste0("fall_", fuels))
  # A characteristic without a label would drop out of the expert part
  # without a message. setequal(): the same elements, in any order.
  if (!setequal(names(columns), names(CHARACTERISTIC_LABELS))) {
    stop("CHARACTERISTIC_LABELS (labels.R) and the characteristics of ",
         "regressors.R differ")
  }
  columns[names(CHARACTERISTIC_LABELS)]
}

#' The noise that the coefficients of the expert part add to the variance of its
#' fitted values, tr(Sigma V), with V the leave-one-out variance of Kline, Saggio
#' and Sølvsten (2020), for experts weighted as a bootstrap replicate draws them:
#' an expert drawn k times is k experts with one and the same noise, left out as
#' a whole. Each expert's variance is their share, less the weighted mean share,
#' times their residual from the fit without them; an expert alone in a level has
#' no such fit and takes the weighted mean of the others' variances.
#'
#' @param X       the constant and the characteristics of the set, one row per
#'   expert; no column a combination of the others among the experts weighted
#' @param shares  the shares of the options, one row per expert, one column per
#'   option
#' @param weights one number per expert; 0 leaves the expert out
#' @return list: correction, one number per option; by_column, each column's part
#'   of it (a matrix, the columns of X but the constant by the options); n_alone,
#'   the experts alone in a level
expert_noise <- function(X, shares, weights) {
  is_in <- weights > 0
  X <- X[is_in, , drop = FALSE]
  shares <- shares[is_in, , drop = FALSE]
  w <- weights[is_in]
  total <- sum(w)
  # crossprod(A, B): t(A) %*% B, here X'WX; solve(): its inverse. The leverage
  # of each expert, all copies together: w x'(X'WX)^-1 x, 1 for an expert alone
  # in a level.
  inverse <- solve(crossprod(X * w, X))
  leverage <- w * rowSums((X %*% inverse) * X)
  is_alone <- leverage > 1 - 1e-9
  # The covariance of the characteristics over the weighted experts.
  # sweep(): each column less its weighted mean.
  characteristics <- X[, -1, drop = FALSE]
  centred <- sweep(characteristics, 2, colSums(characteristics * w) / total)
  Sigma <- crossprod(centred * w, centred) / total
  correction <- numeric(ncol(shares))
  by_column <- matrix(0, ncol(characteristics), ncol(shares))
  for (j in seq_len(ncol(shares))) {
    y <- shares[, j]
    residual <- as.vector(y - X %*% (inverse %*% crossprod(X * w, y)))
    variance <- (y - sum(w * y) / total) * residual / (1 - leverage)
    variance[is_alone] <- sum((w * variance)[!is_alone]) / sum(w[!is_alone])
    # (X'WX)^-1 X' W D W X (X'WX)^-1, D the experts' variances: the copies of an
    # expert share one noise. Without the constant.
    V <- inverse %*% crossprod(X * (w^2 * variance), X) %*% inverse
    product <- Sigma %*% V[-1, -1, drop = FALSE]
    correction[j] <- sum(diag(product))
    by_column[, j] <- diag(product)
  }
  list(correction = correction, by_column = by_column, n_alone = sum(is_alone))
}

#' The noise that the coefficients of the house part add to the variance of its
#' fitted values, tr(Sigma V), for experts weighted as a bootstrap replicate draws
#' them. The coefficients are those of the vignettes' shares of each option on the
#' dummies of the attributes, each vignette with an answer with equal weight; they
#' are also those of each answer on its vignette's dummies, weighted by the
#' expert's weight over the vignette's weighted answers, the regression whose
#' variance V is. V is clustered by expert, with G/(G - 1), as everywhere in the
#' project. An expert drawn k times is one cluster whose answers count k times,
#' as the copies are one and the same answers, as in expert_noise(). At equal
#' weights V is the variance of fixest::feols() with cluster = ~resp_uid and
#' ssc(K.adj = FALSE), from which the correction was computed until 2026-12-05
#' (tests/test_estimators.R, section 9, checks the two against each other).
#'
#' @param X       the dummies of the attributes, one row per vignette of the arm;
#'   no column a combination of the others among the vignettes with an answer
#' @param Y       the answers, one row per answer, one 0/1 column per option
#' @param answer_expert,answer_vignette the expert and the vignette of each
#'   answer, as positions
#' @param weights one number per expert; 0 leaves the expert out
#' @return list: correction, one number per option; by_column, each column's part
#'   of it (a matrix, the columns of X by the options)
house_noise <- function(X, Y, answer_expert, answer_vignette, weights) {
  answer_weight <- weights[answer_expert]
  # The weighted answers of each vignette (rowsum(): one row per vignette, as
  # every vignette of the arm has an answer at equal weights), the vignettes
  # with an answer among the experts weighted, and each answer's weight in the
  # regression: 0 for an expert left out
  per_vignette <- rowsum(answer_weight, answer_vignette)[, 1]
  has_answer <- per_vignette > 0
  regression_weight <- if_else(answer_weight > 0,
                               answer_weight / per_vignette[answer_vignette], 0)
  # The coefficients, with the constant: the vignettes' shares on the dummies,
  # each vignette with an answer with equal weight. solve(crossprod(A)): the
  # inverse of t(A) %*% A, the bread of the variance.
  X1 <- cbind(1, X)
  X1_answered <- X1[has_answer, , drop = FALSE]
  bread <- solve(crossprod(X1_answered))
  shares <- rowsum(Y * answer_weight, answer_vignette)[has_answer, , drop = FALSE] /
    per_vignette[has_answer]
  coefficients <- bread %*% crossprod(X1_answered, shares)
  # Each answer less the fitted share of its vignette
  residual <- Y - (X1 %*% coefficients)[answer_vignette, , drop = FALSE]
  # The covariance of the dummies over the vignettes with an answer, each with
  # equal weight, as the variance of the fitted values is taken over them.
  # sweep(): each column less its mean.
  centred <- sweep(X1_answered[, -1, drop = FALSE], 2,
                   colMeans(X1_answered[, -1, drop = FALSE]))
  Sigma <- crossprod(centred) / nrow(centred)
  # The clusters: the experts drawn who have an answer
  n_clusters <- sum(weights > 0 & tabulate(answer_expert, length(weights)) > 0)
  X1_answers <- X1[answer_vignette, , drop = FALSE]
  correction <- numeric(ncol(Y))
  by_column <- matrix(0, ncol(X), ncol(Y))
  for (j in seq_len(ncol(Y))) {
    # Each expert's score, the sum over their answers, all copies in one
    # (rowsum(): one row per expert), and the clustered variance
    scores <- rowsum(X1_answers * (regression_weight * residual[, j]), answer_expert)
    V <- n_clusters / (n_clusters - 1) * bread %*% crossprod(scores) %*% bread
    product <- Sigma %*% V[-1, -1, drop = FALSE]
    correction[j] <- sum(diag(product))
    by_column[, j] <- diag(product)
  }
  list(correction = correction, by_column = by_column)
}

#' The answers of one arm, prepared once for answer_measures(): every count and
#' matrix that does not depend on the weights of the experts
#'
#' @param sample           one row per expert of the paper's sample (sample.rds)
#' @param answers          one row per answered vignette of the sample
#'                         (answers.rds), with the option of the models
#' @param arm_code         "fw" or "nofw"
#' @param reference_values the list of 02_define_sample.R, for
#'                         code_characteristics(); only if regressions is TRUE
#' @param regressions      TRUE: also what the parts by attribute and by
#'                         characteristic need
#' @return list; NULL if fewer than two experts answered in the arm
prepare_answers <- function(sample, answers, arm_code, reference_values = NULL,
                            regressions = TRUE) {
  # 1. The answers of the arm --------------------------------------------------
  answered <- answers %>%
    filter(arm == arm_code)
  if (n_distinct(answered$resp_uid) < 2) {
    return(NULL)
  }
  # Every estimator counts pairs of different experts at one house: an expert who
  # answered a house twice would pair with themselves. The draw was without
  # replacement (project profile), so this would be an error of the data.
  repeats <- answered %>%
    count(resp_uid, vignette_id) %>%
    filter(n > 1)
  if (nrow(repeats) > 0) {
    stop(n_distinct(repeats$resp_uid), " experts of arm ", arm_code, " answered ",
         "a vignette twice; the measures without a model pair different experts ",
         "only and cannot be computed")
  }

  # The options of the models in the order of OUTCOME_LABELS, and the seven
  # answers as registered, with the gas and the oil heating apart (Claude's
  # proposal, agreed by Max, 2026-11-29). District heating only where it is an
  # option: 02_define_sample.R stops on an answer outside the arm's options.
  options_of_arm <- names(OUTCOME_LABELS)[names(OUTCOME_LABELS) %in%
                                            ARM_OPTIONS[[arm_code]]]
  is_option <- names(TECHNOLOGY_LABELS) != "Fernwärme" | arm_code == "fw"
  seven <- names(TECHNOLOGY_LABELS)[is_option]
  stopifnot(all(answered$option %in% options_of_arm),
            all(answered$vig_rec %in% seven))

  expert_ids <- sort(unique(answered$resp_uid))
  vignette_ids <- sort(unique(answered$vignette_id))
  answer_expert <- match(answered$resp_uid, expert_ids)
  answer_vignette <- match(answered$vignette_id, vignette_ids)
  n_experts <- length(expert_ids)
  n_vignettes <- length(vignette_ids)
  # One 0/1 column per option. outer(): every answer against every option.
  Y <- 1 * outer(answered$option, options_of_arm, "==")
  colnames(Y) <- OUTCOME_LABELS[options_of_arm]
  Y7 <- 1 * outer(as.character(answered$vig_rec), seven, "==")
  colnames(Y7) <- TECHNOLOGY_LABELS[seven]
  # Per expert: the answers (tabulate(): how often each expert occurs), those of
  # each option (rowsum(): sums by group, one row per expert), and the share of
  # the pairs of the expert's answers that agree on the option
  n_answers <- tabulate(answer_expert, n_experts)
  M <- rowsum(Y, answer_expert)
  M7 <- rowsum(Y7, answer_expert)
  pairs_of_expert <- n_answers * (n_answers - 1)
  Q <- M * (M - 1) / pairs_of_expert
  Q[n_answers < 2, ] <- 0
  Q7 <- M7 * (M7 - 1) / pairs_of_expert
  Q7[n_answers < 2, ] <- 0

  # The ordered pairs of answers of one expert at two different houses, which the
  # baseline agreement leaves out, as it pairs different experts only. Each pair
  # of houses is a cell, numbered (first house - 1) x houses + second house.
  # inner_join(..., relationship = "many-to-many"): every answer of an expert
  # with every other answer of the same expert.
  answer_rows <- tibble(row = seq_along(answer_expert), expert = answer_expert)
  same_expert <- answer_rows %>%
    inner_join(answer_rows, by = "expert", relationship = "many-to-many") %>%
    filter(row.x != row.y)
  pair_cell <- (answer_vignette[same_expert$row.x] - 1) * n_vignettes +
    answer_vignette[same_expert$row.y]
  pair_cells <- sort(unique(pair_cell))

  # 2. The experts: profession, district and state -----------------------------
  info <- tibble(resp_uid = expert_ids) %>%
    left_join(sample %>%
                select(resp_uid, expert_group, nuts3, bundesland),
              by = "resp_uid", relationship = "one-to-one")
  group <- as.character(info$expert_group)
  # The district (NUTS 3) and the state of the firm's postcode, numbered. Every
  # expert of the sample has both.
  regions <- list(district = info$nuts3, state = as.character(info$bundesland))
  stopifnot(!anyNA(regions$district), !anyNA(regions$state))
  region_index <- list()
  answer_cell <- list()
  for (level in names(regions)) {
    index <- match(regions[[level]], sort(unique(regions[[level]])))
    region_index[[level]] <- index
    # The region and the vignette of each answer, as one number
    answer_cell[[level]] <- index[answer_expert] * (n_vignettes + 1) + answer_vignette
  }

  # The levels of each vignette, one per attribute. all_of(): the columns named
  # in the vector.
  design_attributes <- unique(DESIGN_LEVELS$attribute)
  vignette_levels <- answered %>%
    select(vignette_id, all_of(design_attributes)) %>%
    distinct()
  if (anyDuplicated(vignette_levels$vignette_id) > 0) {
    stop("A vignette of the arm ", arm_code, " has two levels of an attribute")
  }
  vignette_levels <- vignette_levels[match(vignette_ids, vignette_levels$vignette_id), ]

  prepared <- list(
    arm = arm_code, expert_ids = expert_ids, vignette_ids = vignette_ids,
    group = group, region = region_index, cell = answer_cell,
    answer_expert = answer_expert, answer_vignette = answer_vignette,
    n_answers = n_answers, Y = Y, Y7 = Y7, M = M, M7 = M7, Q = Q, Q7 = Q7,
    pair_first = same_expert$row.x, pair_second = same_expert$row.y,
    pair_index = match(pair_cell, pair_cells), pair_cells = pair_cells,
    options = options_of_arm, outcomes = colnames(Y),
    vignette_levels = vignette_levels, house = NULL, expert = NULL
  )
  if (!regressions) {
    return(prepared)
  }

  # 3. The house part: the attributes of each vignette -------------------------
  # The noise of the coefficients inflates the variance of the fitted house
  # effects: its expectation exceeds the true one by tr(Sigma V), the covariance
  # of the dummies over the vignettes times the coefficients' variance (Kline,
  # Saggio and Sølvsten 2020). V is clustered by expert, from the regression of
  # each answer on its vignette's dummies weighted by one over the vignette's
  # answers: its coefficients are those of the vignettes' shares regressed with
  # equal weights, as in answer_measures(). The correction is computed in
  # answer_measures(), for the experts of the estimate and anew for those of
  # each bootstrap replicate (house_noise()). Until 2026-12-05 it was computed
  # here once and held fixed in every replicate (agreed by Max, 2026-11-30); the
  # expert part showed that a correction held fixed can make an interval too
  # narrow (section 4), so both parts now compute it anew (Claude's proposal
  # after Max's request of 2026-12-05, agreed by Max; see the header). The
  # estimate does not change: at equal weights house_noise() gives the
  # correction of fixest's clustered variance, which was used here before
  # (tests/test_estimators.R, section 9). The house part keeps that clustered
  # variance where the expert part takes the leave-one-out variance: at the
  # size of the arms the two differ by a few percent of the correction (the
  # r-reviewer's estimate of 2026-12-05, not kept). Kept on Claude's
  # recommendation, agreed by Max, 2026-12-05; the econometrics report will say
  # so (R_paper/README.md, "Still to come").
  dummies <- attribute_dummies(vignette_levels)
  X_v <- dummies$values
  dummy_levels <- dummies$dummy_levels
  is_varying <- logical(ncol(X_v))
  for (k in seq_len(ncol(X_v))) {
    is_varying[k] <- n_distinct(X_v[, k]) > 1
  }
  if (sum(is_varying) > 0 && n_vignettes > sum(is_varying) + 1) {
    # The columns that are no combination of the others among the vignettes, as
    # lm.fit() keeps them (least squares; a coefficient of NA for the others).
    # Which columns it keeps does not depend on the answer, here 0.
    fit <- lm.fit(cbind(1, X_v[, is_varying, drop = FALSE]), rep(0, n_vignettes))
    kept <- colnames(X_v)[is_varying][!is.na(fit$coefficients[-1])]
    attributes <- unique(dummy_levels$attribute)
    prepared$house <- list(
      X = X_v[, kept, drop = FALSE],
      attribute = dummy_levels$attribute[match(kept, dummy_levels$column)],
      attributes = attributes,
      labels = DESIGN_LEVELS$attribute_label[match(attributes,
                                                   DESIGN_LEVELS$attribute)]
    )
  }

  # 4. The expert part: the characteristics ------------------------------------
  # The share of each option among the expert's answers on the characteristics,
  # one row per expert with two answers or more, coded as in the models
  # (code_characteristics(): a blank set to the arm's value). Two sets: all
  # characteristics, and the profession alone. The noise of the coefficients
  # inflates the variance of the fitted values by tr(Sigma V), as for the house.
  # Here V is the leave-one-out variance of Kline, Saggio and Sølvsten (2020):
  # each expert's variance is their share, less the mean share, times their
  # residual from the fit without them. With the share itself, as Kline, Saggio
  # and Sølvsten write it, it is unbiased whatever the variance of each expert;
  # less the mean share, which takes out the noise that the level of the shares
  # adds, it is so exactly where every expert's noise has the same variance, and
  # up to a term of the order of one over the experts otherwise (the
  # r-reviewer's algebra, 2026-12-04). The robust variance of the fit (HC0), on
  # which the correction rested before, comes out too small by about the
  # leverage, the number of terms over the number of experts (the numbers of
  # this comment are of 4 and 5 December 2026, with the 39 terms of the main
  # model before the heating at home lost a group on 6 December): with 39
  # terms and 226 experts, the size of the synthetic arm without district
  # heating, the characteristics appeared to explain 28% of a variance of the
  # expert effects that they did not explain at all; with the leave-one-out
  # variance 2%, within the noise of the simulation (tests/test_estimators.R,
  # section 7; Claude's recommendation after the r-reviewer, agreed by Max,
  # 2026-12-04). An expert
  # alone in a level of a characteristic has no fit without them: their variance
  # is the mean of the others', and they are counted (expert_noise()). As the
  # house's, the correction is computed anew in every bootstrap replicate, for
  # the experts that the replicate draws (answer_measures()). Held fixed, it let
  # a replicate that draws an expert twice add that expert's noise to the
  # explained variance and the expert's effect to Var(a) together: with all 39
  # characteristics, where the correction is about two thirds of the variance
  # they explain, that doubled the bootstrap's covariance of the two (a
  # diagnostic of 2026-12-05 on 300 simulated data sets, not kept) and made
  # Fieller's interval of the share they explain too narrow: it covered a true
  # share of 50% in 89% of the 100 data sets of tests/test_coverage.R as
  # committed in eba168a, run on the code before that commit, at the size of the
  # smaller arm, and in 99% computed anew (Claude's proposal of 2026-12-05,
  # agreed by Max; see the header). The test of 2026-12-05, with 400 data sets
  # that each draw their experts anew, covers that share in 97.8% (98.0% when
  # run again on 6 December, with the heating at home in three groups). The
  # other experts get 0 and no weight.
  in_sample <- n_answers >= 2
  columns_by_term <- characteristic_columns(arm_code)
  states <- sample[match(expert_ids, sample$resp_uid), ]
  coded <- code_characteristics(states, reference_values, arm_code)
  Z_all <- as.matrix(coded[, unlist(columns_by_term)])
  colnames(Z_all) <- unlist(columns_by_term)
  term_of_column <- rep(names(columns_by_term), lengths(columns_by_term))
  Z_all[!in_sample, ] <- 0
  is_varying <- logical(ncol(Z_all))
  for (k in seq_len(ncol(Z_all))) {
    is_varying[k] <- n_distinct(Z_all[in_sample, k]) > 1
  }
  # The blanks that code_characteristics() filled with the arm's value, among
  # these experts, in the characteristics with one answer per expert that every
  # expert was asked; saved in model_free.rds and shown nowhere (in 05's note
  # until 2026-12-09; since then 04's table of the availability covers them,
  # Max, 2026-12-09, as 05's comment on the note says). Since 2026-12-24 the
  # heating at home and the course are among them (Max); the stated prices and
  # the expected changes, with one answer per fuel, are filled too, and
  # sample_flow.rds of 02 counts the experts without any blank. Counted on the
  # answers, before the coding (r-reviewer, agreed by Max, 2026-12-04).
  filled <- c(age = "age", years_since_training = "years_since_training",
              education = "education_group", owner = "is_owner",
              employees = "log_employees", revenue = "log_revenue",
              service_area = "service_area",
              main_customers = "private_main_customer",
              heating_at_home = "own_heating_group", hp_course = "hp_course")
  n_blank <- integer(0)
  for (term in names(filled)) {
    n_blank[term] <- sum(is.na(states[[filled[[term]]]][in_sample]))
  }
  sets <- list(all = colnames(Z_all)[is_varying],
               profession = intersect(columns_by_term$profession,
                                      colnames(Z_all)[is_varying]))
  if (length(sets$all) > 0 && sum(in_sample) > length(sets$all) + 1) {
    shares <- M / n_answers
    term_names <- names(columns_by_term)
    # The experts alone in a level of a characteristic, for the notes, on the
    # columns that are no combination of the others, as lm.fit() keeps them
    # (least squares; a coefficient of NA for the others). The correction itself
    # is computed in answer_measures(), for the experts of the estimate and of
    # each replicate.
    Z_set <- Z_all[in_sample, sets$all, drop = FALSE]
    fit <- lm.fit(cbind(1, Z_set), shares[in_sample, 1])
    kept <- sets$all[!is.na(fit$coefficients[-1])]
    noise <- expert_noise(cbind(1, Z_all[, kept, drop = FALSE]), shares, 1 * in_sample)
    prepared$expert <- list(
      Z = Z_all[, sets$all, drop = FALSE], sets = sets, shares = shares,
      in_sample = 1 * in_sample,
      term = term_of_column[match(sets$all, colnames(Z_all))],
      terms = term_names, labels = unname(CHARACTERISTIC_LABELS[term_names]),
      n_blank = n_blank, n_alone = noise$n_alone
    )
  }
  prepared
}

#' The probabilities of agreement and the variance components of the answers,
#' for experts weighted by `weights`. A weight of k counts an expert k times, as
#' a bootstrap draws them; 0 leaves the expert out. Only pairs of answers of
#' different experts count.
#'
#' @param prepared   from prepare_answers()
#' @param weights    one number per expert of prepared$expert_ids
#' @param registered TRUE: the seven answers as registered; FALSE: the options of
#'                   the models
#' @return list, one number per option: p (the share of the answers), p_houses
#'   (the share over the houses, each with equal weight), house (two experts,
#'   the same house), expert (the same expert, two different houses), baseline
#'   (two experts at two houses, every pair of houses with equal weight),
#'   baseline_expert (two experts at two different houses, each expert once),
#'   var_y, var_h, var_a, var_e; and the counts that the region split and the
#'   house part reuse
agreement_core <- function(prepared, weights, registered = FALSE) {
  Y <- prepared$Y
  M <- prepared$M
  Q <- prepared$Q
  if (registered) {
    Y <- prepared$Y7
    M <- prepared$M7
    Q <- prepared$Q7
  }
  n_vignettes <- length(prepared$vignette_ids)
  answer_weight <- weights[prepared$answer_expert]
  # Per vignette, the weights of its answers and their squares, of all and of
  # each option (rowsum(): one row per vignette). The square of a sum counts
  # every pair of answers twice and every answer with itself; the sum of the
  # squares takes the second out, also for the copies of an expert drawn twice.
  s_v <- rowsum(answer_weight, prepared$answer_vignette)[, 1]
  s_vj <- rowsum(Y * answer_weight, prepared$answer_vignette)
  pairs_v <- s_v^2 - rowsum(answer_weight^2, prepared$answer_vignette)[, 1]
  agree_vj <- s_vj^2 - rowsum(Y * answer_weight^2, prepared$answer_vignette)
  has_pair <- pairs_v > 0
  house <- colMeans(agree_vj[has_pair, , drop = FALSE] / pairs_v[has_pair])
  p_houses <- colMeans(s_vj[has_pair, , drop = FALSE] / s_v[has_pair])

  # The baseline agreement: two different experts at two houses v and w, every
  # pair of houses with equal weight, v = w included. Pairs of answers of one
  # expert at v and w are left out: their number per pair of houses is the sum
  # of the squared weights of the experts who answered both, and of those who
  # named the option at both. matrix(): one row and one column per house; the
  # cells are symmetric, so their order does not matter.
  pair_weight <- weights[prepared$answer_expert[prepared$pair_first]]^2
  same_pairs <- numeric(n_vignettes^2)
  same_pairs[prepared$pair_cells] <- rowsum(pair_weight, prepared$pair_index)[, 1]
  both_named <- Y[prepared$pair_first, , drop = FALSE] *
    Y[prepared$pair_second, , drop = FALSE] * pair_weight
  same_agree <- matrix(0, n_vignettes^2, ncol(Y))
  same_agree[prepared$pair_cells, ] <- rowsum(both_named, prepared$pair_index)
  pairs_houses <- outer(s_v, s_v) - matrix(same_pairs, n_vignettes, n_vignettes)
  diag(pairs_houses) <- pairs_v
  baseline <- numeric(ncol(Y))
  for (j in seq_len(ncol(Y))) {
    agree_houses <- outer(s_vj[, j], s_vj[, j]) -
      matrix(same_agree[, j], n_vignettes, n_vignettes)
    diag(agree_houses) <- agree_vj[, j]
    baseline[j] <- mean(agree_houses[has_pair, has_pair] /
                          pairs_houses[has_pair, has_pair])
  }
  names(baseline) <- colnames(Y)

  # Pairs of answers of different experts to any two houses, and to the same,
  # each answer with equal weight: what the region split compares
  weighted_answers <- weights * prepared$n_answers
  weighted_counts <- M * weights
  all_pairs <- sum(weighted_answers)^2 - sum(weighted_answers^2)
  same_house_pairs <- sum(pairs_v)
  p <- colSums(weighted_counts) / sum(weighted_answers)

  # The same expert, two different houses: the experts with two answers or more,
  # each counted once
  weight_two <- weights * (prepared$n_answers >= 2)
  expert <- colSums(Q * weight_two) / sum(weight_two)
  # Its baseline: two of these experts at two different houses, each expert
  # counted once as well, every answer weighted by one over the expert's answers.
  # Pairs of answers would count an expert with more answers more, and where
  # experts with fewer answers lean otherwise, the two averages would differ by a
  # term in the share times that lean (Claude's correction, found by r-reviewer,
  # agreed by Max, 2026-11-30). pmax(): 1 where an expert has no answer.
  per_answer <- weight_two / pmax(prepared$n_answers, 1)
  counts_once <- M * per_answer
  answer_once <- per_answer[prepared$answer_expert]
  pairs_once <- sum(weight_two)^2 - sum(weight_two^2)
  agree_once <- colSums(counts_once)^2 - colSums(counts_once^2)
  house_pairs_once <- sum(rowsum(answer_once, prepared$answer_vignette)^2 -
                            rowsum(answer_once^2, prepared$answer_vignette))
  house_agree_once <- colSums(rowsum(Y * answer_once, prepared$answer_vignette)^2 -
                                rowsum(Y * answer_once^2, prepared$answer_vignette))
  baseline_expert <- (agree_once - house_agree_once) / (pairs_once - house_pairs_once)

  # The variance of the answers over the design, each house with equal weight,
  # and its components. var_y - var_h = p_houses - house, so the baseline drops
  # out of the rest.
  var_y <- p_houses - baseline
  var_h <- house - baseline
  var_a <- expert - baseline_expert
  list(p = p, p_houses = p_houses, house = house, expert = expert,
       baseline = baseline, baseline_expert = baseline_expert, var_y = var_y,
       var_h = var_h, var_a = var_a, var_e = var_y - var_h - var_a,
       n_vignettes_paired = sum(has_pair), all_pairs = all_pairs,
       same_house_pairs = same_house_pairs, s_v = s_v, s_vj = s_vj)
}

#' Every measure of the answers of one arm, for experts weighted by `weights`:
#' once with weights of 1 for the estimate, and once per bootstrap replicate
#'
#' @param prepared from prepare_answers()
#' @param weights  one number per expert of prepared$expert_ids
#' @return named numeric vector, the same names whatever the weights; NA or NaN
#'   where a measure is not defined
answer_measures <- function(prepared, weights) {
  out <- list()
  outcomes <- prepared$outcomes

  # 1. All experts -------------------------------------------------------------
  core <- agreement_core(prepared, weights)
  out$p <- core$p
  out$var_y <- core$var_y
  out$var_h <- core$var_h
  out$var_a <- core$var_a
  out$share_h <- core$var_h / core$var_y
  out$share_a <- core$var_a / core$var_y
  out$share_e <- core$var_e / core$var_y
  out$agreement <- c(
    house = sum(core$house), expert = sum(core$expert),
    baseline = sum(core$baseline), baseline_expert = sum(core$baseline_expert),
    variance = sum(core$var_y),
    kappa_house = sum(core$var_h) / sum(core$var_y),
    kappa_expert = sum(core$var_a) / sum(core$var_y),
    kappa_rest = sum(core$var_e) / sum(core$var_y)
  )
  registered <- agreement_core(prepared, weights, registered = TRUE)
  out$registered <- c(
    house = sum(registered$house), expert = sum(registered$expert),
    baseline = sum(registered$baseline),
    kappa_house = sum(registered$var_h) / sum(registered$var_y),
    kappa_expert = sum(registered$var_a) / sum(registered$var_y)
  )

  # 2. Region and person -------------------------------------------------------
  # Two different experts of one region at two different houses share the
  # region's part b of the expert effect. With each answer taken as its
  # deviation from the arm's share, the mean product of such pairs in region r
  # is b_r squared plus the covariance of two different houses; the mean product
  # of any two experts at two different houses is that covariance alone, as the
  # deviations of all experts sum to 0. Averaged over the regions with each
  # expert counted once, the difference is the variance of b over the experts,
  # Var(b), and Var(b) over Var(a) of the same experts is the region's part of
  # the expert effect (Max, 2026-11-30). Only experts in a region with two
  # experts or more, as a region of one expert has no pair. The answers are
  # centred at the share of the answers, each answer with equal weight, so that
  # their deviations sum to 0 (Claude's correction, agreed by Max, 2026-11-30).
  for (level in names(prepared$region)) {
    region <- prepared$region[[level]]
    # The regions with two different experts drawn (rowsum(): per region)
    drawn_per_region <- rowsum(1 * (weights > 0), region)[, 1]
    two_or_more <- as.numeric(names(drawn_per_region))[drawn_per_region >= 2]
    weights_r <- weights * (region %in% two_or_more)
    core_r <- agreement_core(prepared, weights_r)
    # Each answer, and each expert's count of each option, as its deviation
    # from the arm's shares among these experts. matrix(byrow = TRUE): the
    # shares repeated in every row; outer(): answers times shares.
    centred <- prepared$Y - matrix(core_r$p, nrow = nrow(prepared$Y),
                                   ncol = length(core_r$p), byrow = TRUE)
    centred_counts <- (prepared$M - outer(prepared$n_answers, core_r$p)) * weights_r
    answer_weight <- weights_r[prepared$answer_expert]
    centred_answers <- centred * answer_weight
    centred_squares <- centred^2 * answer_weight^2
    # Sums of products over pairs of different experts, as in agreement_core():
    # the square of a sum less the sum of the squares. All experts, and one
    # house ...
    all_products <- colSums(centred_counts)^2 - colSums(centred_counts^2)
    house_products <- colSums(rowsum(centred_answers, prepared$answer_vignette)^2 -
                                rowsum(centred_squares, prepared$answer_vignette))
    any_two <- (all_products - house_products) /
      (core_r$all_pairs - core_r$same_house_pairs)
    # ... and per region, all its pairs less those at one house. A cell is a
    # region at a house, numbered region x (houses + 1) + house, so %/% gives
    # its region back. One row per region, in the order of the region numbers.
    weighted_answers <- weights_r * prepared$n_answers
    region_products <- rowsum(centred_counts, region)^2 -
      rowsum(centred_counts^2, region)
    region_pairs <- rowsum(weighted_answers, region)^2 -
      rowsum(weighted_answers^2, region)
    cell <- prepared$cell[[level]]
    cell_region <- sort(unique(cell)) %/% (length(prepared$vignette_ids) + 1)
    cell_products <- rowsum(rowsum(centred_answers, cell)^2 -
                              rowsum(centred_squares, cell), cell_region)
    cell_pairs <- rowsum(rowsum(answer_weight, cell)^2 -
                           rowsum(answer_weight^2, cell), cell_region)
    row_of <- match(rownames(region_products), rownames(cell_products))
    same_pairs <- region_pairs[, 1] - cell_pairs[row_of, 1]
    same_products <- region_products - cell_products[row_of, , drop = FALSE]
    experts_in <- rowsum(weights_r, region)[, 1]
    is_used <- rownames(region_products) %in% two_or_more & same_pairs > 0
    region_mean <- same_products[is_used, , drop = FALSE] / same_pairs[is_used]
    var_b <- colSums(region_mean * experts_in[is_used]) / sum(experts_in[is_used]) -
      any_two
    out[[paste0("share_b_", level)]] <- var_b / core_r$var_a
    out[[paste0("pooled_b_", level)]] <- sum(var_b) / sum(core_r$var_a)
    # The numerators and denominators of these shares, for their intervals
    # (fieller_interval())
    out[[paste0("var_b_", level)]] <- var_b
    out[[paste0("var_a_", level)]] <- core_r$var_a
    out[[paste0("pooled_var_b_", level)]] <- sum(var_b)
    out[[paste0("pooled_var_a_", level)]] <- sum(core_r$var_a)
  }

  # 3. The house part by attribute ---------------------------------------------
  # The vignettes' shares of each option on the attributes' main effects, with
  # equal weights. The variance of the fitted values over the vignettes, less its
  # noise, is the part of Var(h) that the main effects explain; the rest is
  # interactions and the curvature of probabilities. The attributes are
  # correlated by the design, so each attribute's share is its Shapley value:
  # its covariance with the fitted values.
  house <- prepared$house
  if (!is.null(house)) {
    has_answer <- core$s_v > 0
    shares <- core$s_vj[has_answer, , drop = FALSE] / core$s_v[has_answer]
    X <- house$X[has_answer, , drop = FALSE]
    # lm.fit(): least squares of every column of shares on X, coefficients only;
    # NA for a dummy that does not vary in the replicate, which then adds nothing
    slopes <- lm.fit(cbind(1, X), shares)$coefficients[-1, , drop = FALSE]
    is_kept <- !is.na(slopes[, 1])
    slopes[is.na(slopes)] <- 0
    fitted <- X %*% slopes
    # The noise of the coefficients for these experts (prepare_answers(),
    # section 3), and each attribute's part of it, for its Shapley value
    noise <- house_noise(house$X[, is_kept, drop = FALSE], prepared$Y,
                         prepared$answer_expert, prepared$answer_vignette, weights)
    attribute_noise <- matrix(0, length(house$attributes), length(outcomes))
    for (a in seq_along(house$attributes)) {
      is_attribute <- house$attribute[is_kept] == house$attributes[a]
      attribute_noise[a, ] <- colSums(noise$by_column[is_attribute, , drop = FALSE])
    }
    for (j in seq_along(outcomes)) {
      centred <- fitted[, j] - mean(fitted[, j])
      shapley <- numeric(length(house$attributes))
      for (a in seq_along(house$attributes)) {
        is_attribute <- house$attribute == house$attributes[a]
        # An attribute that does not vary in the sample explains nothing
        if (!any(is_attribute)) {
          next
        }
        part <- X[, is_attribute, drop = FALSE] %*% slopes[is_attribute, j]
        shapley[a] <- mean((part - mean(part)) * centred) - attribute_noise[a, j]
      }
      explained_variance <- mean(centred^2) - noise$correction[j]
      explained <- explained_variance / core$var_h[j]
      parts <- c(explained, 1 - explained, shapley / core$var_h[j])
      names(parts) <- c("all", "rest", house$labels)
      out[[paste0("house_part.", outcomes[j])]] <- parts
      # The same in units of a variance: the variance of the house effects, which
      # the shares divide by, and the numerators of the shares, for the
      # standard deviations and the intervals of the shares
      variances <- c(core$var_h[j], explained_variance,
                     core$var_h[j] - explained_variance, shapley)
      names(variances) <- c("variance", "all", "rest", house$labels)
      out[[paste0("house_explained.", outcomes[j])]] <- variances
    }
  }

  # 4. The expert part by characteristic ---------------------------------------
  # The share of each option among an expert's answers on the characteristics,
  # one row per expert, so that, as the houses are drawn at random, the
  # coefficients describe how the expert effect varies with the
  # characteristics. One weight per expert, as Var(a) averages over experts. As
  # for the house: the variance of the fitted values less its noise, over Var(a)
  # of the same experts; for all characteristics also each one's Shapley value.
  expert <- prepared$expert
  if (!is.null(expert)) {
    weights_g <- weights * expert$in_sample
    core_g <- agreement_core(prepared, weights_g)
    total <- sum(weights_g)
    for (j in seq_along(outcomes)) {
      parts <- rep(NA_real_, length(expert$terms) + 3)
      names(parts) <- c("all", "profession", "rest", expert$labels)
      out[[paste0("expert_part.", outcomes[j])]] <- parts
      variances <- rep(NA_real_, length(expert$terms) + 4)
      names(variances) <- c("variance", "all", "profession", "rest", expert$labels)
      out[[paste0("expert_explained.", outcomes[j])]] <- variances
    }
    if (sum(weights_g > 0) > ncol(expert$Z) + 1) {
      explained_variance <- list()
      fitted <- list()
      for (set_name in names(expert$sets)) {
        explained_variance[[set_name]] <- rep(NA_real_, length(outcomes))
        if (length(expert$sets[[set_name]]) == 0) {
          next
        }
        Z_set <- expert$Z[, expert$sets[[set_name]], drop = FALSE]
        # lm.wfit(): weighted least squares, a weight of 0 leaves the expert out;
        # a coefficient of NA for a column that is a combination of the others
        # among these experts
        slopes <- lm.wfit(cbind(1, Z_set), expert$shares, weights_g)$coefficients
        slopes <- slopes[-1, , drop = FALSE]
        is_kept <- !is.na(slopes[, 1])
        slopes[is.na(slopes)] <- 0
        fitted[[set_name]] <- Z_set %*% slopes
        # The noise of the coefficients for these experts (prepare_answers(),
        # section 4)
        noise <- expert_noise(cbind(1, Z_set[, is_kept, drop = FALSE]), expert$shares,
                              weights_g)
        for (j in seq_along(outcomes)) {
          centred <- fitted[[set_name]][, j] -
            sum(weights_g * fitted[[set_name]][, j]) / total
          explained_variance[[set_name]][j] <- sum(weights_g * centred^2) / total -
            noise$correction[j]
        }
        if (set_name == "all") {
          all_slopes <- slopes
          # Each characteristic's part of the noise, for its Shapley value
          term_noise <- matrix(0, length(expert$terms), length(outcomes))
          term_of_kept <- expert$term[is_kept]
          for (t in seq_along(expert$terms)) {
            is_term <- term_of_kept == expert$terms[t]
            term_noise[t, ] <- colSums(noise$by_column[is_term, , drop = FALSE])
          }
        }
      }
      for (j in seq_along(outcomes)) {
        centred <- fitted$all[, j] - sum(weights_g * fitted$all[, j]) / total
        shapley <- numeric(length(expert$terms))
        for (t in seq_along(expert$terms)) {
          is_term <- expert$term == expert$terms[t]
          # A characteristic that does not vary in the sample explains nothing
          if (!any(is_term)) {
            next
          }
          part <- expert$Z[, is_term, drop = FALSE] %*% all_slopes[is_term, j]
          part <- part - sum(weights_g * part) / total
          shapley[t] <- sum(weights_g * part * centred) / total - term_noise[t, j]
        }
        # In units of a variance: the variance of the expert effects of these
        # experts, which the shares divide by, and the numerators of the shares
        variances <- c(core_g$var_a[j], explained_variance$all[j],
                       explained_variance$profession[j],
                       core_g$var_a[j] - explained_variance$all[j], shapley)
        names(variances) <- c("variance", "all", "profession", "rest", expert$labels)
        out[[paste0("expert_explained.", outcomes[j])]] <- variances
        parts <- variances[-1] / core_g$var_a[j]
        out[[paste0("expert_part.", outcomes[j])]] <- parts
      }
    }
  }
  unlist(out)
}

#' Fieller's 95% interval of a ratio of two estimates: the ratios that a test at
#' 5% does not reject, from the variances of the numerator and the denominator
#' and their covariance over the bootstrap replicates (Fieller 1954; with
#' bootstrap variances as in Willan and O'Brien 1996). Unlike the estimate plus
#' or minus 1.96 standard errors of the ratio, it holds where the denominator is
#' near 0: where the denominator cannot be told from 0 at 5%, the set of ratios
#' is unbounded. Only the variances and the covariance of the replicates enter,
#' not their location, which a noise correction held fixed would move. The
#' covariance must be right, though: a replicate that moves the numerator's
#' noise together with the denominator narrows the interval, which is why both
#' parts compute their noise correction anew in each replicate.
#'
#' @param numerator,denominator the two estimates
#' @param numerator_replicates,denominator_replicates their values in the
#'   replicates; a replicate where either is not defined is left out
#' @return c(low, high); c(-Inf, Inf) where the set is unbounded; NA where the
#'   ratio is not defined
fieller_interval <- function(numerator, denominator, numerator_replicates,
                             denominator_replicates) {
  is_defined <- is.finite(numerator_replicates) & is.finite(denominator_replicates)
  if (!is.finite(numerator) || !is.finite(denominator) || denominator == 0 ||
      sum(is_defined) < 2) {
    return(c(NA_real_, NA_real_))
  }
  # var(), cov(): the variance and the covariance over the replicates
  v_nn <- var(numerator_replicates[is_defined])
  v_dd <- var(denominator_replicates[is_defined])
  v_nd <- cov(numerator_replicates[is_defined], denominator_replicates[is_defined])
  # The ratios r with (numerator - r denominator)^2 at most 1.96^2 times its
  # variance: a r^2 - 2 b r + c <= 0
  z2 <- INTERVAL_Z^2
  quad_a <- denominator^2 - z2 * v_dd
  quad_b <- numerator * denominator - z2 * v_nd
  quad_c <- numerator^2 - z2 * v_nn
  if (quad_a <= 0) {
    return(c(-Inf, Inf))
  }
  # The estimate itself is never rejected, so the two roots exist; max()
  # guards against a rounding error below 0
  root <- sqrt(max(quad_b^2 - quad_a * quad_c, 0))
  c((quad_b - root) / quad_a, (quad_b + root) / quad_a)
}

#' The estimate of every measure of one arm, its bootstrap standard errors and
#' the replicates, which the intervals of the shares need (fieller_interval())
#'
#' @param prepared from prepare_answers()
#' @param seed     of the bootstrap's draws (bootstrap_weights())
#' @return list: prepared; estimate and se, named numeric vectors with the names
#'   of answer_measures(), NA where a measure is not defined; replicates, a
#'   matrix with one row per replicate and these names as columns
bootstrap_measures <- function(prepared, seed = AGREEMENT_SEED) {
  n_experts <- length(prepared$expert_ids)
  estimate <- answer_measures(prepared, rep(1, n_experts))
  weights <- bootstrap_weights(n_experts, seed = seed)
  replicates <- matrix(NA_real_, nrow(weights), length(estimate),
                       dimnames = list(NULL, names(estimate)))
  for (r in seq_len(nrow(weights))) {
    replicates[r, ] <- answer_measures(prepared, weights[r, ])
  }
  estimate[is.nan(estimate)] <- NA
  list(prepared = prepared, estimate = estimate,
       se = replicate_standard_errors(replicates), replicates = replicates)
}

#' How many of the experts who answered all six vignettes name each option 0 to 6
#' times, observed and without differences between experts. Without such
#' differences each answer would be an independent draw with its vignette's
#' probability, here the vignette's share among the other experts' answers: an
#' expert's count is then a sum of six independent draws, whose distribution
#' follows exactly, one step per vignette. Two answers of one expert covary by
#' Var(a), so the observed counts vary more than these by 6 x 5 x Var(a).
#'
#' @param prepared from prepare_answers()
#' @return tibble, one row per option and count: option, outcome, n_experts (who
#'   answered all six), count (0 to 6), observed and expected (shares of these
#'   experts)
count_distributions <- function(prepared) {
  is_six <- prepared$n_answers == N_VIGNETTES
  n_vignettes <- length(prepared$vignette_ids)
  answers_per_vignette <- tabulate(prepared$answer_vignette, n_vignettes)
  counts_per_vignette <- rowsum(prepared$Y, prepared$answer_vignette)
  # The answers of the experts with six, in the order of the experts
  answer_rows <- which(is_six[prepared$answer_expert])
  answer_rows <- answer_rows[order(prepared$answer_expert[answer_rows])]
  vignette_of_answer <- prepared$answer_vignette[answer_rows]
  distributions <- tibble()
  for (j in seq_along(prepared$outcomes)) {
    own <- prepared$Y[answer_rows, j]
    probability <- (counts_per_vignette[vignette_of_answer, j] - own) /
      (answers_per_vignette[vignette_of_answer] - 1)
    # A vignette that only this expert answered: the share of the arm
    probability[!is.finite(probability)] <- mean(prepared$Y[, j])
    # One row per expert, one column per vignette
    probability <- matrix(probability, ncol = N_VIGNETTES, byrow = TRUE)
    # Column k + 1: the probability of k answers with the option so far
    distribution <- matrix(0, nrow(probability), N_VIGNETTES + 1)
    distribution[, 1] <- 1
    for (t in seq_len(N_VIGNETTES)) {
      step <- distribution * (1 - probability[, t])
      step[, -1] <- step[, -1] + distribution[, -(N_VIGNETTES + 1)] * probability[, t]
      distribution <- step
    }
    counts <- prepared$M[is_six, j]
    distributions <- bind_rows(distributions, tibble(
      option = prepared$options[j], outcome = prepared$outcomes[j],
      n_experts = sum(is_six), count = 0:N_VIGNETTES,
      observed = tabulate(counts + 1, N_VIGNETTES + 1) / sum(is_six),
      expected = colMeans(distribution)
    ))
  }
  distributions
}

#' The measures of the vignettes against the experts' own practice
#' (03_describe_sample.R) for one arm and question, for experts weighted as in
#' agreement_core(): per technology, the mean own and vignette shares, the slope
#' of the own share on the vignette share (both in percentage points), the
#' reliability and its root (0 where the reliability is not positive), the
#' corrected slope, the correlation and the corrected one
#'
#' @param prepared from prepare_answers()
#' @param own      the own shares in percent, one row per expert of
#'   prepared$expert_ids, one column per technology, named by its label
#' @param weights  one number per expert
#' @return named numeric vector, "<technology>.<measure>"
validation_measures <- function(prepared, own, weights) {
  core <- agreement_core(prepared, weights)
  vignette_share <- 100 * prepared$M / prepared$n_answers
  total <- sum(weights)
  out <- list()
  for (outcome_label in colnames(own)) {
    x <- vignette_share[, outcome_label]
    y <- own[, outcome_label]
    x_centred <- x - sum(weights * x) / total
    y_centred <- y - sum(weights * y) / total
    variance_x <- sum(weights * x_centred^2) / total
    variance_y <- sum(weights * y_centred^2) / total
    covariance <- sum(weights * x_centred * y_centred) / total
    slope <- covariance / variance_x
    correlation <- covariance / sqrt(variance_x * variance_y)
    # Var(a) in shares, the vignette share in percentage points. A reliability
    # of 0 or less: no expert effect the data can detect, so no corrected value;
    # the reliability itself stays, as the replicates of Fieller's interval need
    # it as it is.
    reliability <- 10000 * core$var_a[[outcome_label]] / variance_x
    root_reliability <- sqrt(max(reliability, 0))
    corrected_slope <- NA_real_
    corrected_correlation <- NA_real_
    if (is.finite(reliability) && reliability > 0) {
      corrected_slope <- slope / reliability
      corrected_correlation <- correlation / root_reliability
    }
    out[[outcome_label]] <- c(
      own = sum(weights * y) / total, vignette = sum(weights * x) / total,
      slope = slope, reliability = reliability,
      root_reliability = root_reliability, corrected_slope = corrected_slope,
      correlation = correlation, corrected_correlation = corrected_correlation
    )
  }
  unlist(out)
}

#' The vignettes against the experts' own practice for one arm and question: the
#' measures of validation_measures() over the experts of in_question, the
#' bootstrap standard error of the slope, and Fieller's intervals of the
#' corrected slope and correlation, from the replicates of the slope and the
#' reliability, or of the correlation and the root of the reliability. The
#' interval of the corrected correlation is unbounded wherever that of the
#' corrected slope is, as both divide by the same reliability, and the root, 0 in
#' a replicate where the reliability is not positive, would narrow it just where
#' the reliability is small (Claude's recommendation after the r-reviewer, agreed
#' by Max, 2026-12-04). Before, a replicate whose reliability was not positive
#' was left out of the standard error.
#'
#' @param prepared    from prepare_answers()
#' @param own         as for validation_measures(); the rows outside in_question
#'   are not read
#' @param in_question TRUE for each expert the comparison holds, FALSE otherwise
#' @param seed        of the bootstrap's draws (bootstrap_weights())
#' @return tibble, one row per technology: outcome, n, own, vignette, slope,
#'   slope_se, reliability (NA where it is not positive), corrected_slope,
#'   corrected_slope_low and _high, correlation, corrected_correlation,
#'   corrected_correlation_low and _high (NA where there is no corrected value,
#'   -Inf and Inf where unbounded)
practice_validation <- function(prepared, own, in_question, seed = AGREEMENT_SEED) {
  # A weight of 0 leaves an expert out; their own shares are set to 0 so that a
  # blank among them does not turn the sums into NA
  own[!in_question, ] <- 0
  weights <- 1 * in_question
  estimate <- validation_measures(prepared, own, weights)
  # The bootstrap over these experts, as for the measures without a model
  draws <- bootstrap_weights(length(weights), rows = which(in_question), seed = seed)
  replicates <- matrix(NA_real_, nrow(draws), length(estimate),
                       dimnames = list(NULL, names(estimate)))
  for (r in seq_len(nrow(draws))) {
    replicates[r, ] <- validation_measures(prepared, own, draws[r, ])
  }
  standard_error <- replicate_standard_errors(replicates)
  out <- tibble()
  for (outcome_label in colnames(own)) {
    prefix <- paste0(outcome_label, ".")
    # Fieller's intervals of the corrected values; none where the estimate of
    # the reliability is not positive, as then there is no corrected value
    slope_bounds <- c(NA_real_, NA_real_)
    correlation_bounds <- c(NA_real_, NA_real_)
    if (!is.na(estimate[[paste0(prefix, "corrected_slope")]])) {
      slope_bounds <- fieller_interval(
        estimate[[paste0(prefix, "slope")]], estimate[[paste0(prefix, "reliability")]],
        replicates[, paste0(prefix, "slope")], replicates[, paste0(prefix, "reliability")]
      )
      correlation_bounds <- fieller_interval(
        estimate[[paste0(prefix, "correlation")]],
        estimate[[paste0(prefix, "root_reliability")]],
        replicates[, paste0(prefix, "correlation")],
        replicates[, paste0(prefix, "root_reliability")]
      )
      if (any(is.infinite(slope_bounds))) {
        correlation_bounds <- c(-Inf, Inf)
      }
    }
    reliability <- estimate[[paste0(prefix, "reliability")]]
    out <- bind_rows(out, tibble(
      outcome = outcome_label, n = sum(in_question),
      own = estimate[[paste0(prefix, "own")]],
      vignette = estimate[[paste0(prefix, "vignette")]],
      slope = estimate[[paste0(prefix, "slope")]],
      slope_se = standard_error[[paste0(prefix, "slope")]],
      reliability = if_else(reliability > 0, reliability, NA_real_),
      corrected_slope = estimate[[paste0(prefix, "corrected_slope")]],
      corrected_slope_low = slope_bounds[1], corrected_slope_high = slope_bounds[2],
      correlation = estimate[[paste0(prefix, "correlation")]],
      corrected_correlation = estimate[[paste0(prefix, "corrected_correlation")]],
      corrected_correlation_low = correlation_bounds[1],
      corrected_correlation_high = correlation_bounds[2]
    ))
  }
  out
}
