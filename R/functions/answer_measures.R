################################################################################
# answer_measures.R — the measures of the answers without a model, which the
#                     blocks K to N of the summary statistics share: the dummies
#                     of the design, the probabilities of agreement and the parts
#                     of the variance (heterogeneity note, section 8), the
#                     bootstrap over experts, and the cluster-robust F test
# Inputs : labels.R, research_terms.R
# Outputs: none
# Checks : no expert answered a vignette twice, on which every estimator rests
#          (an arm with such an expert has no measures, and says so); one level
#          per attribute and vignette
################################################################################
# The measures rest only on the random draw of the houses (A1), the independence
# of the experts (A6) and of an expert's answers given the expert (A8): no logit,
# no normal, no scale, no reference outcome. Per arm (A10). Each recommendation of
# a technology j is y = 1 for j, 0 otherwise, split into the expert effect a (the
# expert's probability of j over the design's houses, less the share of j), the
# house effect h (the house's probability of j over the experts, less the share)
# and the rest e, so that p(1 - p) = Var(h) + Var(a) + Var(e) (note 8.2).
#
# Every probability of agreement counts pairs of answers of different experts
# only, so that the noise of a single answer stays out (note 8.4, the idea of
# leave-out estimators):
#   - two experts, the same house: the share of agreeing pairs at each vignette,
#     averaged over the vignettes with equal weights. Its excess over chance is
#     Var(h);
#   - the same expert, two different houses: the share of agreeing pairs among
#     each expert's answers, averaged over the experts. Its excess over chance is
#     Var(a);
#   - chance: the share of agreeing pairs among all pairs of answers of
#     different experts, whose houses are independent draws; and, as the
#     benchmark of the same expert, among those to two different houses, which
#     carries the same -Var(h)/127 of the draw without replacement (note 8.3).
# Fleiss' kappa is the house's share of the variance, pooled over the outcomes
# (note 8.5), with chance agreement counted from pairs of different experts, so
# that it differs from the textbook formula only by the noise of the shares.
#
# Inference: a bootstrap over experts, the vignettes held fixed (note, section
# 0). A replicate draws the experts of the arm with replacement and counts an
# expert drawn k times with weight k. Two copies of one expert never form a pair,
# as the estimate never pairs an expert with themselves; a bootstrap that
# treated the copies as two experts would pair them and inflate agreement
# (Claude's proposal, agreed by Max, 2026-11-30). The interval: the estimate
# plus or minus 1.96 bootstrap standard errors, on the variance for a standard
# deviation (Claude's proposal, agreed by Max, 2026-11-29; r-reviewer had
# suggested percentile intervals).

# The bootstrap: replicates, and the seed, set right before each draw of the
# replicates (project profile). Fewer in a synthetic run, which only tests the
# code.
AGREEMENT_REPLICATES <- if (USE_SYNTHETIC_DATA) 99 else 999
AGREEMENT_SEED <- 20261128
# The outcome of the main run that holds the gas and the oil heating
GAS_OR_OIL <- "Gas- oder Ölheizung"
# qnorm(): the quantile of the standard normal, 1.96 for a 95% interval
INTERVAL_Z <- qnorm(0.975)
# The tables show a share of a variance of effects (the house part, the expert
# part, the region's part) only where that variance is at least SHARE_MIN_SE of
# its standard errors above 0. Nearer 0, a bootstrap replicate can put the
# variance close to 0, where a share of it has no bound, and one such replicate
# makes the standard error, and so the interval, of the share meaningless. Of 999
# replicates the lowest lies about 3.1 standard errors below the estimate, so at
# 4 every replicate keeps about a fifth of the variance (Max, 2026-11-30: a share
# of a variance too close to 0 is shown as "--"). The threshold is Claude's
# proposal, open: 3 still let a synthetic case at 3.2 through with an interval of
# thousands of percent.
SHARE_MIN_SE <- 4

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
#' replacement picks each expert, the vignettes held fixed (heterogeneity note,
#' section 0). The seed is set here, right before the draws (project profile).
#'
#' @param n_experts the experts, as many as weights
#' @param rows      the experts drawn from; the others keep a weight of 0
#' @return matrix, one row per replicate (AGREEMENT_REPLICATES), one column per
#'   expert
bootstrap_weights <- function(n_experts, rows = seq_len(n_experts)) {
  weights <- matrix(0, AGREEMENT_REPLICATES, n_experts)
  set.seed(AGREEMENT_SEED)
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

#' The answers of one arm, prepared once for answer_measures(): every count and
#' matrix that does not depend on the weights of the experts
#'
#' @param experts     one row per expert of the sample, as in experts.rds
#' @param vignettes   one row per expert x vignette of the sample
#' @param arm_code    "fw" or "nofw"
#' @param regressions TRUE: also what the parts by attribute and by
#'                    characteristic need, with their noise corrections
#' @return list; NULL if fewer than two experts answered in the arm, or if an
#'   expert answered a vignette twice
prepare_answers <- function(experts, vignettes, arm_code, regressions = TRUE) {
  # 1. The answers of the arm --------------------------------------------------
  # Every answered vignette of the sample, also of an expert who stopped later
  # (Claude's proposal, agreed by Max, 2026-11-29); the expert part takes the
  # completers with a group and two answers or more, blanks of the terms set to
  # their mean (Max, 2026-11-30; see section 4)
  answered <- vignettes %>%
    filter(!is.na(vig_rec), vig_arm == arm_code)
  if (n_distinct(answered$resp_uid) < 2) {
    return(NULL)
  }
  # Every estimator counts pairs of different experts at one house: an expert who
  # answered a house twice would pair with themselves (block K reports it)
  repeats <- answered %>%
    count(resp_uid, vignette_id) %>%
    filter(n > 1)
  if (nrow(repeats) > 0) {
    message("No measures of the answers in the arm ", arm_code, ": ",
            n_distinct(repeats$resp_uid), " experts answered a vignette twice ",
            "(see block K, the check of the draw)")
    return(NULL)
  }
  # Stops on a recommendation without a label
  label_of(answered$vig_rec, TECHNOLOGY_LABELS, "recommendation")

  # The outcomes: those of the main run, with the gas and the oil heating as one,
  # and the seven answers as registered, in the agreement table only (Claude's
  # proposal, agreed by Max, 2026-11-29). District heating where it is an option,
  # or where an answer has it.
  answer <- as.character(answered$vig_rec)
  is_option <- names(TECHNOLOGY_LABELS) != "Fernwärme" | arm_code == "fw"
  seven <- names(TECHNOLOGY_LABELS)[is_option | names(TECHNOLOGY_LABELS) %in% answer]
  grouped <- setdiff(names(OUTCOME_LABELS), c("Gasheizung", "Ölheizung"))
  grouped <- grouped[grouped %in% c(seven, GAS_OR_OIL)]
  outcome <- if_else(answer %in% c("Gasheizung", "Ölheizung"), GAS_OR_OIL, answer)

  expert_ids <- sort(unique(answered$resp_uid))
  vignette_ids <- sort(unique(answered$vignette_id))
  answer_expert <- match(answered$resp_uid, expert_ids)
  answer_vignette <- match(answered$vignette_id, vignette_ids)
  n_experts <- length(expert_ids)
  n_vignettes <- length(vignette_ids)
  # One 0/1 column per outcome. outer(): every answer against every outcome
  Y <- 1 * outer(outcome, grouped, "==")
  colnames(Y) <- OUTCOME_LABELS[grouped]
  Y7 <- 1 * outer(answer, seven, "==")
  colnames(Y7) <- TECHNOLOGY_LABELS[seven]
  # Per expert: the answers (tabulate(): how often each expert occurs), those of
  # each outcome (rowsum(): sums by group, one row per expert), and the share of
  # the pairs of the expert's answers that agree on the outcome (note 8.4)
  n_answers <- tabulate(answer_expert, n_experts)
  M <- rowsum(Y, answer_expert)
  M7 <- rowsum(Y7, answer_expert)
  pairs_of_expert <- n_answers * (n_answers - 1)
  Q <- M * (M - 1) / pairs_of_expert
  Q[n_answers < 2, ] <- 0
  Q7 <- M7 * (M7 - 1) / pairs_of_expert
  Q7[n_answers < 2, ] <- 0

  # 2. The experts: group, district and state ----------------------------------
  # The district (NUTS 3) and the state of the firm's postcode, numbered; 0
  # without one. any_of(): the columns the sample has.
  info <- tibble(resp_uid = expert_ids) %>%
    left_join(experts %>%
                select(resp_uid, any_of(c("expert_group", "nuts3", "bundesland",
                                          "is_complete"))),
              by = "resp_uid", relationship = "one-to-one")
  group <- rep(NA_character_, n_experts)
  if ("expert_group" %in% names(info)) {
    group <- as.character(info$expert_group)
  }
  regions <- list(district = rep(NA_character_, n_experts),
                  state = rep(NA_character_, n_experts))
  if ("nuts3" %in% names(info)) {
    regions$district <- info$nuts3
  }
  if ("bundesland" %in% names(info)) {
    regions$state <- as.character(info$bundesland)
  }
  region_index <- list()
  answer_cell <- list()
  for (level in names(regions)) {
    index <- match(regions[[level]], sort(unique(regions[[level]])))
    index[is.na(index)] <- 0
    region_index[[level]] <- index
    # The region and the vignette of each answer, as one number
    answer_cell[[level]] <- index[answer_expert] * (n_vignettes + 1) + answer_vignette
  }

  # The levels of each vignette, one per attribute. all_of(): the columns named
  # in the vector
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
    outcomes = colnames(Y), vignette_levels = vignette_levels,
    house = NULL, expert = NULL
  )
  if (!regressions) {
    return(prepared)
  }

  # 3. The house part: the attributes of each vignette -------------------------
  # The noise of the coefficients inflates the variance of the fitted house
  # effects: its expectation exceeds the true one by tr(Sigma V), the covariance
  # of the dummies over the vignettes times the coefficients' variance (note,
  # section 0; Kline, Saggio and Sølvsten 2020). V is clustered by expert, from
  # the regression of each answer on its vignette's dummies weighted by one over
  # the vignette's answers: its coefficients are those of the vignettes' shares
  # regressed with equal weights, as in answer_measures(). The correction is
  # computed here once and held fixed in every bootstrap replicate, which leaves
  # out its own sampling error, a second-order term (Claude's proposal, agreed
  # by Max, 2026-11-30).
  dummies <- attribute_dummies(vignette_levels)
  X_v <- dummies$values
  dummy_levels <- dummies$dummy_levels
  is_varying <- logical(ncol(X_v))
  for (k in seq_len(ncol(X_v))) {
    is_varying[k] <- n_distinct(X_v[, k]) > 1
  }
  if (sum(is_varying) > 0 && n_vignettes > sum(is_varying) + 1) {
    house_data <- as_tibble(X_v[answer_vignette, is_varying, drop = FALSE])
    house_data$resp_uid <- answered$resp_uid
    house_data$weight <- 1 / tabulate(answer_vignette, n_vignettes)[answer_vignette]
    # reformulate(): the formula y ~ the dummies
    house_formula <- reformulate(colnames(X_v)[is_varying], response = "y")
    attributes <- unique(dummy_levels$attribute)
    correction <- numeric(ncol(Y))
    attribute_correction <- matrix(0, length(attributes), ncol(Y))
    kept <- character(0)
    for (j in seq_len(ncol(Y))) {
      # An outcome that nobody, or everybody, chose has no noise to correct
      if (n_distinct(Y[, j]) < 2) {
        next
      }
      house_data$y <- Y[, j]
      # The standard errors as everywhere in the project: clustered by expert,
      # with G/(G-1) only (ssc(K.adj = FALSE))
      model <- fixest::feols(house_formula, data = house_data, weights = ~weight,
                             cluster = ~resp_uid, ssc = fixest::ssc(K.adj = FALSE))
      kept <- intersect(names(coef(model)), colnames(X_v))
      # cov() divides by n - 1: the covariance over the vignettes, with equal
      # weights, divides by n
      Sigma <- cov(X_v[, kept, drop = FALSE]) * (n_vignettes - 1) / n_vignettes
      product <- Sigma %*% vcov(model)[kept, kept, drop = FALSE]
      correction[j] <- sum(diag(product))
      for (a in seq_along(attributes)) {
        is_attribute <- kept %in% dummy_levels$column[dummy_levels$attribute ==
                                                        attributes[a]]
        attribute_correction[a, j] <- sum(diag(product)[is_attribute])
      }
    }
    if (length(kept) > 0) {
      prepared$house <- list(
        X = X_v[, kept, drop = FALSE],
        attribute = dummy_levels$attribute[match(kept, dummy_levels$column)],
        attributes = attributes,
        labels = DESIGN_LEVELS$attribute_label[match(attributes,
                                                     DESIGN_LEVELS$attribute)],
        correction = correction, attribute_correction = attribute_correction
      )
    }
  }

  # 4. The expert part: the research terms -------------------------------------
  # The share of each outcome among the expert's answers on the research terms,
  # one row per completer with a group and two answers or more. Completers only
  # (Max, 2026-11-30; from 2026-11-29 every expert who answered two vignettes): a
  # break-off has every question after the vignettes blank, and the models'
  # coding of a blank (a price or an expectation not reported, no course, the
  # heating at home not stated) would flag that the expert stopped. Its noise
  # correction as for the house, the variance of the coefficients clustered by
  # expert, which is one row each here. The terms of these experts only, so that
  # a blank is set to their mean and counted among them; 0 for the other
  # experts, who have no weight there. Without is_complete (a sample built by
  # hand), every expert counts as a completer.
  is_completer <- rep(TRUE, n_experts)
  if ("is_complete" %in% names(info)) {
    is_completer <- coalesce(info$is_complete, FALSE)
  }
  in_sample <- !is.na(group) & n_answers >= 2 & is_completer
  terms <- research_terms(experts %>%
                            filter(resp_uid %in% expert_ids[in_sample]), arm_code)
  if (!is.null(terms) && sum(in_sample) > 2) {
    Z <- as.matrix(terms$values[match(expert_ids, terms$values$resp_uid),
                                terms$columns$column])
    Z[!in_sample, ] <- 0
    is_varying <- logical(ncol(Z))
    for (k in seq_len(ncol(Z))) {
      is_varying[k] <- n_distinct(Z[in_sample, k]) > 1
    }
    if (sum(is_varying) > 0 && sum(in_sample) > sum(is_varying) + 1) {
      shares <- M / n_answers
      expert_data <- as_tibble(Z[in_sample, is_varying, drop = FALSE])
      expert_data$resp_uid <- expert_ids[in_sample]
      expert_formula <- reformulate(colnames(Z)[is_varying], response = "y")
      term_names <- unique(terms$columns$term)
      correction <- numeric(ncol(Y))
      term_correction <- matrix(0, length(term_names), ncol(Y))
      kept <- character(0)
      for (j in seq_len(ncol(Y))) {
        # An outcome with the same share for every expert has no noise to correct
        if (n_distinct(shares[in_sample, j]) < 2) {
          next
        }
        expert_data$y <- shares[in_sample, j]
        model <- fixest::feols(expert_formula, data = expert_data,
                               cluster = ~resp_uid,
                               ssc = fixest::ssc(K.adj = FALSE))
        kept <- intersect(names(coef(model)), colnames(Z))
        Sigma <- cov(Z[in_sample, kept, drop = FALSE]) *
          (sum(in_sample) - 1) / sum(in_sample)
        product <- Sigma %*% vcov(model)[kept, kept, drop = FALSE]
        correction[j] <- sum(diag(product))
        for (t in seq_along(term_names)) {
          is_term <- kept %in% terms$columns$column[terms$columns$term ==
                                                       term_names[t]]
          term_correction[t, j] <- sum(diag(product)[is_term])
        }
      }
      if (length(kept) > 0) {
        prepared$expert <- list(
          Z = Z[, kept, drop = FALSE], shares = shares, in_sample = 1 * in_sample,
          term = terms$columns$term[match(kept, terms$columns$column)],
          terms = term_names, labels = unname(RESEARCH_TERM_LABELS[term_names]),
          correction = correction, term_correction = term_correction,
          n_blank = terms$n_blank
        )
      }
    }
  }
  prepared
}

#' The probabilities of agreement and the parts of the variance of the answers,
#' for experts weighted by `weights` (note 8.3 and 8.4). A weight of k counts an
#' expert k times, as a bootstrap draws them; 0 leaves the expert out. Only pairs
#' of answers of different experts count.
#'
#' @param prepared   from prepare_answers()
#' @param weights    one number per expert of prepared$expert_ids
#' @param registered TRUE: the seven answers as registered; FALSE: the outcomes
#'                   of the main run
#' @return list, one number per outcome: p (the share of the answers), house
#'   (two experts, the same house, both the outcome), expert (the same expert,
#'   two different houses), chance (two experts, houses drawn independently),
#'   chance_houses (two experts, two different houses), var_y, var_h, var_a,
#'   var_e; and the counts that the region split and the house part reuse
agreement_core <- function(prepared, weights, registered = FALSE) {
  Y <- prepared$Y
  M <- prepared$M
  Q <- prepared$Q
  if (registered) {
    Y <- prepared$Y7
    M <- prepared$M7
    Q <- prepared$Q7
  }
  answer_weight <- weights[prepared$answer_expert]
  # Per vignette, the weights of its answers and their squares, of all and of
  # each outcome (rowsum(): one row per vignette). The square of a sum counts
  # every pair of answers twice and every answer with itself; the sum of the
  # squares takes the second out, also for the copies of an expert drawn twice.
  s_v <- rowsum(answer_weight, prepared$answer_vignette)[, 1]
  s_vj <- rowsum(Y * answer_weight, prepared$answer_vignette)
  pairs_v <- s_v^2 - rowsum(answer_weight^2, prepared$answer_vignette)[, 1]
  agree_vj <- s_vj^2 - rowsum(Y * answer_weight^2, prepared$answer_vignette)
  has_pair <- pairs_v > 0
  house <- colMeans(agree_vj[has_pair, , drop = FALSE] / pairs_v[has_pair])

  # Pairs of answers of different experts, to any two houses, and to the same
  weighted_answers <- weights * prepared$n_answers
  weighted_counts <- M * weights
  all_pairs <- sum(weighted_answers)^2 - sum(weighted_answers^2)
  all_agree <- colSums(weighted_counts)^2 - colSums(weighted_counts^2)
  same_house_pairs <- sum(pairs_v)
  same_house_agree <- colSums(agree_vj)
  chance <- all_agree / all_pairs
  p <- colSums(weighted_counts) / sum(weighted_answers)

  # The same expert, two different houses: the experts with two answers or more,
  # each counted once
  weight_two <- weights * (prepared$n_answers >= 2)
  expert <- colSums(Q * weight_two) / sum(weight_two)
  # Its benchmark: two of these experts at two different houses, each expert
  # counted once as well, every answer weighted by one over the expert's answers.
  # Pairs of answers would count an expert with more answers more, and where
  # experts with fewer answers (break-offs) lean otherwise, the two averages
  # would differ by a term in the share times that lean (Claude's correction,
  # found by r-reviewer, agreed by Max, 2026-11-30). pmax(): 1 where an expert
  # has no answer.
  per_answer <- weight_two / pmax(prepared$n_answers, 1)
  counts_once <- M * per_answer
  answer_once <- per_answer[prepared$answer_expert]
  pairs_once <- sum(weight_two)^2 - sum(weight_two^2)
  agree_once <- colSums(counts_once)^2 - colSums(counts_once^2)
  house_pairs_once <- sum(rowsum(answer_once, prepared$answer_vignette)^2 -
                            rowsum(answer_once^2, prepared$answer_vignette))
  house_agree_once <- colSums(rowsum(Y * answer_once, prepared$answer_vignette)^2 -
                                rowsum(Y * answer_once^2, prepared$answer_vignette))
  chance_houses <- (agree_once - house_agree_once) / (pairs_once - house_pairs_once)

  var_y <- p - chance
  var_h <- house - chance
  var_a <- expert - chance_houses
  list(p = p, house = house, expert = expert, chance = chance,
       chance_houses = chance_houses, var_y = var_y, var_h = var_h, var_a = var_a,
       var_e = var_y - var_h - var_a, n_vignettes_paired = sum(has_pair),
       all_pairs = all_pairs, all_agree = all_agree,
       same_house_pairs = same_house_pairs, same_house_agree = same_house_agree,
       s_v = s_v, s_vj = s_vj)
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

  # 1. All experts ---------------------------------------------------------------
  core <- agreement_core(prepared, weights)
  out$p <- core$p
  out$var_y <- core$var_y
  out$var_h <- core$var_h
  out$var_a <- core$var_a
  out$share_h <- core$var_h / core$var_y
  out$share_a <- core$var_a / core$var_y
  out$share_e <- core$var_e / core$var_y
  out$agreement <- c(
    house = sum(core$house), expert = sum(core$expert), chance = sum(core$chance),
    chance_houses = sum(core$chance_houses), variance = sum(core$var_y),
    kappa_house = sum(core$var_h) / sum(core$var_y),
    kappa_expert = sum(core$var_a) / sum(core$var_y),
    kappa_rest = sum(core$var_e) / sum(core$var_y)
  )
  registered <- agreement_core(prepared, weights, registered = TRUE)
  out$registered <- c(
    house = sum(registered$house), expert = sum(registered$expert),
    chance = sum(registered$chance),
    kappa_house = sum(registered$var_h) / sum(registered$var_y),
    kappa_expert = sum(registered$var_a) / sum(registered$var_y)
  )

  # 2. Each group, and two groups at one house ---------------------------------
  group_weights <- list()
  for (g in EXPERT_GROUPS) {
    group_weights[[g]] <- weights * (prepared$group %in% g)
    core_g <- agreement_core(prepared, group_weights[[g]])
    out[[paste0("group.", g)]] <- c(
      house = sum(core_g$house), chance = sum(core_g$chance),
      above_house = sum(core_g$var_h), expert = sum(core_g$expert),
      chance_houses = sum(core_g$chance_houses), above_expert = sum(core_g$var_a)
    )
    out[[paste0("group_var_h.", g)]] <- core_g$var_h
    out[[paste0("group_var_a.", g)]] <- core_g$var_a
  }
  # Two experts of two groups at one house, against two of them at houses drawn
  # independently: the excess is how alike the two groups react to the houses.
  # combn(): every pair of groups, one per column
  group_pairs <- combn(EXPERT_GROUPS, 2)
  for (k in seq_len(ncol(group_pairs))) {
    weights_1 <- group_weights[[group_pairs[1, k]]]
    weights_2 <- group_weights[[group_pairs[2, k]]]
    answer_1 <- weights_1[prepared$answer_expert]
    answer_2 <- weights_2[prepared$answer_expert]
    pairs_v <- rowsum(answer_1, prepared$answer_vignette)[, 1] *
      rowsum(answer_2, prepared$answer_vignette)[, 1]
    agree_v <- rowSums(rowsum(prepared$Y * answer_1, prepared$answer_vignette) *
                         rowsum(prepared$Y * answer_2, prepared$answer_vignette))
    has_pair <- pairs_v > 0
    house_pair <- mean(agree_v[has_pair] / pairs_v[has_pair])
    chance_pair <- sum(colSums(prepared$M * weights_1) *
                         colSums(prepared$M * weights_2)) /
      (sum(weights_1 * prepared$n_answers) * sum(weights_2 * prepared$n_answers))
    out[[paste0("pair.", group_pairs[1, k], " & ", group_pairs[2, k])]] <-
      c(house = house_pair, chance = chance_pair,
        above_house = house_pair - chance_pair)
  }

  # 3. Region and person (note 8.6) --------------------------------------------
  # Two different experts of one region at two different houses share the
  # region's part b of the expert effect. With each answer taken as its
  # deviation from the arm's share, the mean product of such pairs in region r
  # is b_r squared plus the covariance of two different houses; the mean product
  # of any two experts at two different houses is that covariance alone, as the
  # deviations of all experts sum to 0. Averaged over the regions with each
  # expert counted once, the difference is the variance of b over the experts,
  # Var(b), and Var(b) over Var(a) of the same experts is the region's part of
  # the expert effect (Max, 2026-11-30). Only experts in a region with two
  # experts or more, as a region of one expert has no pair. This departs from
  # note 8.6, which takes two experts of different regions as the benchmark, and
  # from the code until 2026-11-30, which did so without centring the answers:
  # pairs within a region weight it by its pairs of experts, pairs of two
  # regions by the product of their experts, so a large region whose share
  # differs from the arm's moved the two benchmarks apart by twice the share
  # times its deviation, which could make the part negative, or larger for the
  # states than for the districts (Claude's correction, agreed by Max,
  # 2026-11-30).
  for (level in names(prepared$region)) {
    region <- prepared$region[[level]]
    # The regions with two different experts drawn (rowsum(): per region)
    drawn_per_region <- rowsum(1 * (weights > 0 & region > 0), region)[, 1]
    two_or_more <- as.numeric(names(drawn_per_region))[drawn_per_region >= 2 &
                                                         names(drawn_per_region) != "0"]
    weights_r <- weights * (region %in% two_or_more)
    core_r <- agreement_core(prepared, weights_r)
    # Each answer, and each expert's count of each outcome, as its deviation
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
    out[[paste0("var_b_", level)]] <- var_b
    out[[paste0("share_b_", level)]] <- var_b / core_r$var_a
    out[[paste0("pooled_b_", level)]] <- sum(var_b) / sum(core_r$var_a)
    # What the shares divide by, for the tables' rule (SHARE_MIN_SE)
    out[[paste0("region_var_a_", level)]] <- core_r$var_a
    out[[paste0("region_var_a_pooled_", level)]] <- sum(core_r$var_a)
  }

  # 4. The house part by attribute (note 8.6) ----------------------------------
  # The vignettes' shares of each outcome on the attributes' main effects, with
  # equal weights. The variance of the fitted values over the vignettes, less its
  # noise, is the part of Var(h) that the main effects explain; the rest is
  # interactions and the curvature of probabilities. The attributes are
  # correlated by the design (A2), so each attribute's share is its Shapley value
  # (note, section 5): its covariance with the fitted values.
  house <- prepared$house
  if (!is.null(house)) {
    has_answer <- core$s_v > 0
    shares <- core$s_vj[has_answer, , drop = FALSE] / core$s_v[has_answer]
    X <- house$X[has_answer, , drop = FALSE]
    # lm.fit(): least squares of every column of shares on X, coefficients only;
    # NA for a dummy that does not vary in the replicate, which then adds nothing
    slopes <- lm.fit(cbind(1, X), shares)$coefficients[-1, , drop = FALSE]
    slopes[is.na(slopes)] <- 0
    fitted <- X %*% slopes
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
        shapley[a] <- mean((part - mean(part)) * centred) -
          house$attribute_correction[a, j]
      }
      explained <- (mean(centred^2) - house$correction[j]) / core$var_h[j]
      parts <- c(explained, 1 - explained, shapley / core$var_h[j])
      names(parts) <- c("all", "rest", house$labels)
      out[[paste0("house_part.", outcomes[j])]] <- parts
    }
  }

  # 5. The expert part by characteristic (note 8.6) ----------------------------
  # The share of each outcome among an expert's answers on the research terms,
  # one row per expert, so that by A1 the coefficients describe how the expert
  # effect varies with the terms. One weight per expert, as Var(a) averages over
  # experts (the note's regression of each answer would weight an expert by the
  # answers). As for the house: the variance of the fitted values less its noise,
  # over Var(a) of the same experts, and each term's Shapley value (A3).
  expert <- prepared$expert
  if (!is.null(expert)) {
    weights_g <- weights * expert$in_sample
    core_g <- agreement_core(prepared, weights_g)
    # What the shares divide by, for the tables' rule (SHARE_MIN_SE)
    out$expert_part_var_a <- core_g$var_a
    total <- sum(weights_g)
    for (j in seq_along(outcomes)) {
      parts <- rep(NA_real_, length(expert$terms) + 2)
      names(parts) <- c("all", "rest", expert$labels)
      out[[paste0("expert_part.", outcomes[j])]] <- parts
    }
    if (sum(weights_g > 0) > ncol(expert$Z) + 1) {
      # lm.wfit(): weighted least squares, a weight of 0 leaves the expert out
      slopes <- lm.wfit(cbind(1, expert$Z), expert$shares, weights_g)$coefficients
      slopes <- slopes[-1, , drop = FALSE]
      slopes[is.na(slopes)] <- 0
      fitted <- expert$Z %*% slopes
      for (j in seq_along(outcomes)) {
        centred <- fitted[, j] - sum(weights_g * fitted[, j]) / total
        shapley <- numeric(length(expert$terms))
        for (t in seq_along(expert$terms)) {
          is_term <- expert$term == expert$terms[t]
          # A term that does not vary in the sample explains nothing
          if (!any(is_term)) {
            next
          }
          part <- expert$Z[, is_term, drop = FALSE] %*% slopes[is_term, j]
          part <- part - sum(weights_g * part) / total
          shapley[t] <- sum(weights_g * part * centred) / total -
            expert$term_correction[t, j]
        }
        explained <- (sum(weights_g * centred^2) / total - expert$correction[j]) /
          core_g$var_a[j]
        parts <- c(explained, 1 - explained, shapley / core_g$var_a[j])
        names(parts) <- c("all", "rest", expert$labels)
        out[[paste0("expert_part.", outcomes[j])]] <- parts
      }
    }
  }
  unlist(out)
}

#' The cluster-robust F test that a set of coefficients is 0: the Wald
#' statistic over the number of restrictions, with G - 1 degrees of freedom of
#' the denominator (heterogeneity note, section 10)
#'
#' @param model   a fixest model with clustered standard errors
#' @param columns the regressors tested; those fixest dropped as collinear are
#'                left out
#' @return list: f, df1, df2, p
joint_test <- function(model, columns) {
  tested <- intersect(columns, names(coef(model)))
  theta <- coef(model)[tested]
  V <- vcov(model)[tested, tested, drop = FALSE]
  # solve(): the inverse of the covariance of the coefficients
  wald <- as.numeric(t(theta) %*% solve(V) %*% theta)
  # degrees_freedom(, "t"): fixest's degrees of freedom of the t test, G - 1
  # with standard errors clustered in one dimension
  df2 <- fixest::degrees_freedom(model, "t")
  f <- wald / length(tested)
  # pf(): the probability of a larger value of the F distribution
  list(f = f, df1 = length(tested), df2 = df2,
       p = pf(f, length(tested), df2, lower.tail = FALSE))
}
