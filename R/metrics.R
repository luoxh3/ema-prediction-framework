# Metrics for comparing and evaluating the predictions
#
# RMSE at the sample and the person level, relative RMSE, the mixed-effects
# advantage with its bootstrap interval, and the within-person evaluation
# (relative RMSE, correlation, hit rate and false-alarm ratio).

library(data.table)

cut_points <- c(60, 65, 70, 75, 80)
min_person_occasions <- 5
n_bootstrap <- 2000
bootstrap_seed <- 20261013


# Root mean squared error
#
# Arguments
#   observed   Numeric vector with the observed outcome.
#   predicted  Numeric vector with the predictions.
#
# Returns
#   A single number.
rmse <- function(observed, predicted) {
  sqrt(mean((observed - predicted)^2))
}


# Squared errors per person, model and test window
#
# Assigns every row of a prediction file in predictions/analysis1/ to its test
# windows and sums the squared errors per person. In scenarios A and C a
# window is a cut point, in N1 and N2 it is an outer fold. In B and D there is
# one chain of predictions per person, which is scored on the occasions after
# each of the five cut points, so a row can belong to several windows.
#
# Arguments
#   predictions    Data table read from predictions/analysis1/.
#   cut_occasions  Numeric vector with the five cut points in occasions
#                  (column cut_occasion of persons.csv).
#   columns        Character vector with the model and baseline columns to
#                  score.
#
# Returns
#   Data table with one row per scenario, model, window and person, with the
#   number of test occasions (n) and the sum of squared errors (sse).
#   person_index gives the order of the persons in the file.
sum_squared_errors <- function(predictions, cut_occasions, columns) {
  columns <- intersect(columns, names(predictions))
  result <- list()
  for (s in unique(predictions$scenario)) {
    rows <- predictions[scenario == s]
    rows[, person_index := match(person_id, unique(person_id))]
    if (s %in% c("B", "D")) {
      rows <- rbindlist(lapply(seq_along(cut_occasions), function(k) {
        window_rows <- rows[occasion > cut_occasions[k]]
        window_rows[, window := k]
        window_rows
      }))
    } else if (s %in% c("A", "C")) {
      rows[, window := match(split, cut_points)]
    } else {
      rows[, window := split]
    }
    long <- melt(
      rows,
      id.vars = c("person_id", "person_index", "window", "y_obs"),
      measure.vars = columns, variable.name = "model", value.name = "predicted",
      na.rm = TRUE, variable.factor = FALSE
    )
    sums <- long[, .(n = .N, sse = sum((y_obs - predicted)^2)),
                 by = .(model, window, person_id, person_index)]
    sums[, scenario := s]
    result[[s]] <- sums
  }
  rbindlist(result)
}


# RMSE at the sample level
#
# The RMSE is computed over all persons and occasions of a test window
# together, and then averaged over the windows.
#
# Arguments
#   sums  Output of sum_squared_errors().
#
# Returns
#   Data table with one row per scenario and model.
sample_rmse <- function(sums) {
  per_window <- sums[, .(rmse = sqrt(sum(sse) / sum(n))),
                     by = .(scenario, model, window)]
  per_window[, .(n_windows = .N, rmse = mean(rmse)), by = .(scenario, model)]
}


# RMSE at the person level
#
# The RMSE of a person is computed in every test window in which the person
# has at least min_occasions test occasions, and averaged over these windows.
#
# Arguments
#   sums           Output of sum_squared_errors().
#   min_occasions  Minimum number of test occasions of a person in a window.
#
# Returns
#   Data table with one row per scenario, model and person.
person_rmse <- function(sums, min_occasions = min_person_occasions) {
  sums[n >= min_occasions,
       .(n_windows = .N, rmse = mean(sqrt(sse / n))),
       by = .(scenario, model, person_id)]
}


# Relative RMSE
#
# Divides the RMSE by the lowest RMSE among the compared models in the same
# group, so that 1 marks the best model. Baselines are also expressed relative
# to the best model.
#
# Arguments
#   table     Data table with the columns model and rmse.
#   compared  Character vector with the models that enter the comparison.
#   by        Character vector with the grouping columns.
#
# Returns
#   The input table with the added column relative_rmse.
add_relative_rmse <- function(table, compared, by) {
  table <- copy(table)
  table[, best_rmse := if (any(model %in% compared)) min(rmse[model %in% compared]) else NA_real_,
        by = by]
  table[, relative_rmse := rmse / best_rmse]
  table[, best_rmse := NULL]
  table[]
}


# Bootstrap replicates of the sample-level RMSE of one model
#
# Persons are resampled with replacement and all their occasions are kept
# together. The weights say how often each person is drawn in each replicate.
#
# Arguments
#   sums_model  Rows of sum_squared_errors() for one scenario and one model.
#   weights     Matrix with one row per replicate and one column per person,
#               in the order of person_index.
#
# Returns
#   Numeric vector with one RMSE per replicate.
bootstrap_rmse <- function(sums_model, weights) {
  n_persons <- ncol(weights)
  per_window <- sapply(sort(unique(sums_model$window)), function(k) {
    rows <- sums_model[window == k]
    sse <- numeric(n_persons)
    n <- numeric(n_persons)
    sse[rows$person_index] <- rows$sse
    n[rows$person_index] <- rows$n
    sqrt(as.numeric(weights %*% sse) / pmax(as.numeric(weights %*% n), 1))
  })
  rowMeans(per_window)
}


# Mixed-effects advantage in one scenario of one dataset
#
# Compares the best mixed-effects model with the best non-mixed model and with
# the baseline of the scenario. The advantage is the RMSE of the comparator
# divided by the RMSE of the best mixed-effects model, minus 1, in percent.
# The 95% interval comes from a bootstrap that resamples persons. At the
# person level, the function gives the share of persons for whom the mixed-
# effects model has the lower RMSE and two one-sided Wilcoxon signed-rank
# tests on the persons' log RMSE ratios. A person for whom both models have
# the same RMSE counts as half. This matters when the two models give the same
# predictions, for example a linear mixed model with a random-intercept
# variance of zero and the linear model.
#
# Arguments
#   sums            Output of sum_squared_errors() for one scenario.
#   sample_table    Output of sample_rmse() for the same scenario.
#   person_table    Output of person_rmse() for the same scenario.
#   mixed, nonmixed Character vectors with the models of the two groups.
#   baseline        Name of the baseline column of the scenario.
#   seed            Seed of the bootstrap.
#   n_boot          Number of bootstrap replicates.
#
# Returns
#   Data table with one row per comparison.
mixed_effects_advantage <- function(sums, sample_table, person_table,
                                    mixed, nonmixed, baseline, seed,
                                    n_boot = n_bootstrap) {
  best_of <- function(candidates) {
    rows <- sample_table[model %in% candidates]
    rows$model[which.min(rows$rmse)]
  }
  best_mixed <- best_of(mixed)
  comparators <- c(best_nonmixed = best_of(nonmixed), baseline = baseline)

  n_persons <- max(sums$person_index)
  set.seed(seed)
  weights <- t(stats::rmultinom(n_boot, n_persons, rep(1 / n_persons, n_persons)))
  boot_mixed <- bootstrap_rmse(sums[model == best_mixed], weights)
  rmse_mixed <- sample_table[model == best_mixed]$rmse
  person_mixed <- person_table[model == best_mixed, .(person_id, rmse_mixed = rmse)]

  rbindlist(lapply(names(comparators), function(comparison) {
    other <- comparators[[comparison]]
    rmse_other <- sample_table[model == other]$rmse
    boot_advantage <- 100 * (bootstrap_rmse(sums[model == other], weights) / boot_mixed - 1)
    paired <- merge(person_mixed,
                    person_table[model == other, .(person_id, rmse_other = rmse)],
                    by = "person_id")
    log_ratio <- log(paired$rmse_other / paired$rmse_mixed)
    data.table(
      comparison = comparison,
      mixed_model = best_mixed,
      comparator = other,
      rmse_mixed = rmse_mixed,
      rmse_comparator = rmse_other,
      advantage_pct = 100 * (rmse_other / rmse_mixed - 1),
      ci_lower = unname(stats::quantile(boot_advantage, 0.025)),
      ci_upper = unname(stats::quantile(boot_advantage, 0.975)),
      n_persons = nrow(paired),
      share_persons_mixed_better = mean(log_ratio > 0) + 0.5 * mean(log_ratio == 0),
      p_mixed_better = suppressWarnings(
        stats::wilcox.test(log_ratio, mu = 0, alternative = "greater")$p.value
      ),
      p_comparator_better = suppressWarnings(
        stats::wilcox.test(log_ratio, mu = 0, alternative = "less")$p.value
      )
    )
  }))
}


# Within-person evaluation of one person's predictions
#
# Covers the three aspects of the evaluation. The relative RMSE compares the
# predictions with a baseline, the correlation shows whether they follow the
# person's ups and downs, and the hits and alarms show whether they reach the
# occasions above a threshold. An occasion is high-risk when the observed
# outcome exceeds the high threshold. A prediction above a threshold counts
# as an alarm, and as a hit when the occasion is high-risk.
#
# Arguments
#   observed        Numeric vector with the observed outcome.
#   predicted       Numeric vector with the predictions.
#   baseline        Numeric vector with the baseline predictions.
#   threshold_high  Person's training-period mean plus one SD.
#   threshold_low   Person's training-period mean plus half an SD.
#
# Returns
#   A one-row list with the number of occasions, the RMSE of the predictions
#   and the baseline, the relative RMSE, the correlation (NA with fewer than
#   10 occasions or without variance), the number of high-risk occasions, and
#   the alarms and hits at both thresholds.
evaluate_within_person <- function(observed, predicted, baseline,
                                   threshold_high, threshold_low) {
  rmse_model <- rmse(observed, predicted)
  rmse_baseline <- rmse(observed, baseline)
  has_variance <- stats::sd(observed) > 0 && stats::sd(predicted) > 0
  high_risk <- observed > threshold_high
  list(
    n = length(observed),
    rmse = rmse_model,
    rmse_baseline = rmse_baseline,
    relative_rmse = rmse_model / rmse_baseline,
    r = if (length(observed) >= 10 && has_variance) stats::cor(observed, predicted) else NA_real_,
    n_high_risk = sum(high_risk),
    alarms_high = sum(predicted > threshold_high),
    hits_high = sum(predicted > threshold_high & high_risk),
    alarms_low = sum(predicted > threshold_low),
    hits_low = sum(predicted > threshold_low & high_risk)
  )
}
