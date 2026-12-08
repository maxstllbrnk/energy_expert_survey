################################################################################
# test_likelihood_chunks.R — does simulated_likelihood(), with the draws added up
#                            in chunks, still reproduce mlogit's likelihood, and
#                            does the chunking keep the memory down?
# Inputs : simulated decisions, drawn here
# Outputs: one line per check in the log; no files. Stops at the end if a check
#          failed.
# Checks : since 2026-12-07 simulated_likelihood() takes the draws in chunks of
#          chunk_draws (decisions of 3 December, 26.5), so that 5,000 draws fit
#          in memory. On 300 experts with six decisions and five outcomes, with
#          one set of random constants and with constants by group, at
#          parameters drawn at random:
#          - against mlogit on 50 draws, in chunks of 7 (seven of 7 and one of
#            1): the log-likelihood, per expert and in total, and the scores per
#            expert, within 1e-8, as December's test of the copy in R/ asked;
#          - the same in one chunk and in chunks of 7, also without scores;
#          - on 5,000 draws (the draws made as prepare_likelihood() makes them,
#            without mlogit, which would need several GB), chunks of 500,
#            the function's default since the night of the final run,
#            against one chunk: the same numbers, and a peak of the memory below
#            half of that of one chunk.
#          Since 8 December prepare_likelihood() makes mlogit's draws itself,
#          in less memory (mlogit_draws(), halton_points(); decisions 33):
#          - the same numbers as mlogit:::halton() and make.random.nb(), bit
#            for bit, where mlogit's sequence grows to the next power of its
#            prime, with primes of its own, pseudo-random draws and skip;
#          - in the case of arm fw on 12,000 draws, the prime 11 at 1,887 x
#            12,000 points: less than half of the memory of mlogit's.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1 (about a minute; it
# needs about 4 GB free for mlogit's sequence in section 5):
#   Rscript R_paper/tests/test_likelihood_chunks.R

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_likelihood_chunks.R runs on synthetic data only")
}
failures <- character(0)
check <- function(label, passed) {
  cat(if (passed) "PASS" else "FAIL", "|", label, "\n")
  if (!passed) {
    failures <<- c(failures, label)
  }
}

# 1. Simulated decisions: 300 experts, 6 vignettes, 5 outcomes -------------------
# As in tests/test_simulated_likelihood.R, December's test of the copy in R/
set.seed(20261110)
n_experts <- 300
outcomes <- c("A", "B", "C", "D", "E")
technologies <- c("A", "B", "D", "E")
reference <- "C"
experts <- tibble(
  resp_uid = sprintf("e%04d", seq_len(n_experts)),
  group = sample(c("g1", "g2", "g3"), n_experts, replace = TRUE),
  is_g1 = as.numeric(group == "g1"),
  is_g2 = as.numeric(group == "g2"),
  is_g3 = as.numeric(group == "g3")
)
choice_long <- experts %>%
  cross_join(tibble(vig_num = 1:6)) %>%
  mutate(x1 = rbinom(n(), 1, 0.5), x2 = rnorm(n()), chid = row_number()) %>%
  cross_join(tibble(alternative = factor(outcomes, levels = outcomes))) %>%
  mutate(price = rnorm(n()), utility = 0.5 * x1 * (alternative == "A") - 0.3 * price +
           rnorm(n_experts, 0, 1)[match(resp_uid, experts$resp_uid)] * (alternative == "B") -
           log(-log(runif(n())))) %>%
  group_by(chid) %>%
  mutate(chosen = utility == max(utility)) %>%
  ungroup() %>%
  arrange(chid, alternative)
choice_data <- dfidx(choice_long, idx = list(c("chid", "resp_uid"), "alternative"),
                     choice = "chosen", shape = "long")

# The largest difference between two evaluations, in the log-likelihood per
# expert and in total, and in the scores
largest_difference <- function(a, b) {
  differences <- c(abs(a$log_likelihood - b$log_likelihood),
                   abs(a$log_likelihood_expert - b$log_likelihood_expert))
  if (!is.null(a$scores)) {
    differences <- c(differences, abs(a$scores - b$scores))
  }
  max(differences)
}

# Against mlogit at theta, in chunks of 7 draws, and against one chunk
compare_chunks <- function(model, theta, label) {
  prepared <- prepare_likelihood(model)
  in_chunks <- simulated_likelihood(theta, prepared, chunk_draws = 7)
  expert_of_decision <- prepared$expert_idx
  first_decision <- !duplicated(expert_of_decision)
  # mlogit's gradient has one row per decision and the opposite sign
  scores_mlogit <- rowsum(-model$gradient[, names(theta), drop = FALSE],
                          expert_of_decision, reorder = FALSE)
  from_mlogit <- list(
    log_likelihood = as.numeric(logLik(model)),
    log_likelihood_expert = log(as.numeric(fitted(model)))[first_decision],
    scores = scores_mlogit
  )
  difference <- largest_difference(in_chunks, from_mlogit)
  check(paste0(label, ", ", prepared$n_draws, " draws in chunks of 7, against mlogit: ",
               formatC(difference, format = "e", digits = 2)), difference < 1e-8)

  in_one_chunk <- simulated_likelihood(theta, prepared)
  difference <- largest_difference(in_chunks, in_one_chunk)
  check(paste0(label, ", in chunks of 7 against one chunk: ", formatC(difference, format = "e", digits = 2)),
        difference < 1e-10)

  without_scores <- simulated_likelihood(theta, prepared, want_scores = FALSE,
                                         chunk_draws = 7)
  difference <- largest_difference(without_scores, in_one_chunk[c("log_likelihood",
                                                                  "log_likelihood_expert")])
  check(paste0(label, ", without scores in chunks of 7 against one chunk: ",
               formatC(difference, format = "e", digits = 2)), difference < 1e-10)
}

# 2. One set of constants for all experts ------------------------------------------
formula_common <- chosen ~ price | 1 + x1 + x2
rpar_common <- setNames(rep("n", 4), paste0("(Intercept):", technologies))
names_common <- names(coef(mlogit(formula_common, data = choice_data, reflevel = reference,
                                  rpar = rpar_common, panel = TRUE, R = 10, halton = NA,
                                  correlation = TRUE, iterlim = 0, print.level = 0)))
theta_common <- setNames(rnorm(length(names_common), 0, 0.3), names_common)
model_common <- mlogit(formula_common, data = choice_data, reflevel = reference,
                       rpar = rpar_common, panel = TRUE, R = 50, halton = NA,
                       correlation = TRUE, start = theta_common, iterlim = 0, print.level = 0)
compare_chunks(model_common, theta_common, "One set of constants")

# 3. Constants by group, with the elements of L between groups fixed at 0 ----------
# Called through do.call(), as mlogit() looks up constPar in the global environment
formula_group <- chosen ~ price | 0 + is_g1 + is_g2 + is_g3 + x1 + x2
groups <- c("is_g1", "is_g2", "is_g3")
random_names <- character(0)
for (group in groups) {
  random_names <- c(random_names, paste0(group, ":", technologies))
}
rpar_group <- setNames(rep("n", length(random_names)), random_names)
names_group <- names(coef(mlogit(formula_group, data = choice_data, reflevel = reference,
                                 rpar = rpar_group, panel = TRUE, R = 10, halton = NA,
                                 correlation = TRUE, iterlim = 0, print.level = 0)))
fixed_names <- character(0)
for (i in seq_along(random_names)) {
  for (j in seq_len(i - 1)) {
    if (str_replace(random_names[i], ":.*$", "") != str_replace(random_names[j], ":.*$", "")) {
      fixed_names <- c(fixed_names, paste0("chol.", random_names[j], ":", random_names[i]))
    }
  }
}
start_group <- setNames(rnorm(length(names_group), 0, 0.3), names_group)
start_group[fixed_names] <- 0
fixed_parameters <- setNames(rep(0, length(fixed_names)), fixed_names)
model_group <- do.call("mlogit", list(
  formula = formula_group, data = quote(choice_data), reflevel = reference,
  rpar = rpar_group, panel = TRUE, R = 50,
  halton = list(prime = rep(c(2, 3, 5, 7), times = 3)),
  correlation = TRUE, start = start_group, iterlim = 0, print.level = 0,
  constPar = fixed_parameters
))
theta_group <- start_group[names(coef(model_group))]
compare_chunks(model_group, theta_group, "Constants by group")

# 4. 5,000 draws: chunks of 500 against one chunk, and the memory -----------------
# prepare_likelihood() makes the draws from the call's R, without running mlogit
model_common$call$R <- 5000
prepared <- prepare_likelihood(model_common)
check(paste0("5,000 draws prepared: ", prepared$n_draws), prepared$n_draws == 5000)
# The peak of R's memory during one evaluation with scores, less what was in use
# before it, in MB. gc(reset = TRUE) sets the peak to what is in use; the last
# column of gc() is the peak since then.
peak_of_evaluation <- function(chunk_draws) {
  before <- gc(reset = TRUE)
  evaluated <- simulated_likelihood(theta_common, prepared, chunk_draws = chunk_draws)
  after <- gc()
  list(evaluated = evaluated,
       peak_mb = sum(after[, ncol(after)]) - sum(before[, 2]))
}
in_chunks <- peak_of_evaluation(500)
in_one_chunk <- peak_of_evaluation(5000)
difference <- largest_difference(in_chunks$evaluated, in_one_chunk$evaluated)
check(paste0("5,000 draws, in chunks of 500 against one chunk: ", formatC(difference, format = "e", digits = 2)),
      difference < 1e-10)
cat("Peak of the memory of one evaluation: in chunks of 500",
    round(in_chunks$peak_mb), "MB | in one chunk", round(in_one_chunk$peak_mb), "MB\n")
check("in chunks of 500, the peak of the memory is below half of that of one chunk",
      in_chunks$peak_mb < in_one_chunk$peak_mb / 2)

# 5. The draws: mlogit_draws() and halton_points() against mlogit ------------------
# Since 8 December prepare_likelihood() makes mlogit's draws itself (decisions
# of 3 December, 32): the same numbers bit for bit, identical(), not only close.
# (a) halton_points() against mlogit:::halton() for each prime of
# HALTON_PRIMES: points that end just below, at and just above a power of the
# prime (where mlogit's sequence grows to the next power), points that span
# several of halton_points()' blocks, and others, with and without points
# passed over first
cases <- 0
differing <- character(0)
for (prime in HALTON_PRIMES) {
  power <- prime^ceiling(log(2e4, base = prime))
  for (length in c(1, 999, 123457, power - 101, power - 100, power - 99)) {
    for (drop in c(0, 100, 1234)) {
      cases <- cases + 1
      if (!identical(halton_points(prime, length, drop), mlogit:::halton(prime, length, drop))) {
        differing <- c(differing, paste0("prime ", prime, ", length ", length, ", drop ", drop))
      }
    }
  }
}
check(paste0("halton_points() is mlogit:::halton() in ", cases, " cases",
             if (length(differing) > 0) paste0("; differs: ", paste(differing, collapse = "; "))),
      length(differing) == 0)
check("halton_points() is mlogit:::halton() across 12 of its blocks of the prime 2",
      identical(halton_points(2, 3e6, 777), mlogit:::halton(2, 3e6, 777)))
# (b) mlogit_draws() against mlogit:::make.random.nb(): mlogit's primes
# (halton = NA, as every fit of the paper), primes of its own (those of
# section 3), pseudo-random draws from the same seed, and with skip, the rows
# after the first ones
check("mlogit_draws() with halton = NA, 5 random constants",
      identical(mlogit_draws(30011, 5, NA), mlogit:::make.random.nb(30011, 5, NA)))
primes_group <- list(prime = rep(c(2, 3, 5, 7), times = 3))
check("mlogit_draws() with primes of its own, 12 random constants",
      identical(mlogit_draws(20000, 12, primes_group),
                mlogit:::make.random.nb(20000, 12, primes_group)))
set.seed(5)
pseudo_ours <- mlogit_draws(1000, 3, NULL)
set.seed(5)
check("mlogit_draws() with pseudo-random draws",
      identical(pseudo_ours, mlogit:::make.random.nb(1000, 3, NULL)))
check("mlogit_draws() with skip: the rows after the first 30,000",
      identical(mlogit_draws(2000, 5, NA, skip = 30000),
                mlogit:::make.random.nb(32000, 5, NA)[30000 + seq_len(2000), ]))
set.seed(9)
pseudo_ours <- mlogit_draws(200, 2, NULL, skip = 3000)
set.seed(9)
check("mlogit_draws() with skip and pseudo-random draws",
      identical(pseudo_ours, mlogit:::make.random.nb(3200, 2, NULL)[3000 + seq_len(200), ]))
stopped <- tryCatch({
  mlogit_draws(200, 3, list(prime = c(5, 7, 11), drop = 10))
  ""
}, error = function(e) conditionMessage(e))
check("mlogit_draws() stops at a list that also gives the points to drop",
      startsWith(stopped, "halton must be NA, NULL or list(prime = )"))
# (c) The case that made the change: arm fw on 12,000 draws per expert, the
# prime 11 at 1,887 x 12,000 points, where mlogit's sequence passes 11^7 and
# is built up to 11^8. The peak of R's memory of each, in MB, as in section 4
# (about 4 GB for mlogit's, so the test needs that much free).
peak_of <- function(make) {
  before <- gc(reset = TRUE)
  points <- make()
  after <- gc()
  list(points = points, peak_mb = sum(after[, ncol(after)]) - sum(before[, 2]))
}
ours <- peak_of(function() halton_points(11, 1887 * 12000, 100))
theirs <- peak_of(function() mlogit:::halton(11, 1887 * 12000, 100))
check("the prime 11 at 1,887 x 12,000 points: the same numbers",
      identical(ours$points, theirs$points))
cat("Peak of the memory, the prime 11 at 1,887 x 12,000 points: halton_points()",
    round(ours$peak_mb), "MB | mlogit:::halton()", round(theirs$peak_mb), "MB\n")
check("the prime 11 at 1,887 x 12,000 points: halton_points() needs less than half the memory",
      ours$peak_mb < theirs$peak_mb / 2)
rm(ours, theirs)

# 6. Verdict ------------------------------------------------------------------------
if (length(failures) > 0) {
  stop(length(failures), " check(s) failed:\n", paste(failures, collapse = "\n"))
}
cat("All checks passed\n")
