# Data preparation
#
# Places the data on the study schedule, screens persons, carries missing
# predictor values forward, builds the window features and marks the
# prediction targets. prepare_data() runs all steps and also sets up the cut
# points and the person folds used for validation.


# Data on the study schedule
#
# Returns one row per person and scheduled occasion. Missed prompts become
# rows with missing values, so that the occasion index follows the study
# schedule. If a person has several responses at one occasion, the first one
# with any observed value is kept.
#
# Arguments
#   data         Data frame in long format.
#   person       Name of the column with the person identifier.
#   occasion     Name of the column with the scheduled occasion (1, 2, ...).
#   outcome      Name of the outcome column.
#   predictors   Character vector with the names of the predictors.
#   n_occasions  Number of scheduled occasions per person.
#
# Returns
#   Data frame with the columns person_id, occasion, outcome and the
#   predictors, sorted by person and occasion.
place_on_schedule <- function(data, person, occasion, outcome, predictors, n_occasions) {
  data <- as.data.frame(data)[, c(person, occasion, outcome, predictors)]
  names(data) <- c("person_id", "occasion", "outcome", predictors)
  data$occasion <- as.integer(data$occasion)

  has_values <- rowSums(!is.na(data[, c("outcome", predictors), drop = FALSE])) > 0
  data <- data[order(data$person_id, data$occasion, -has_values), ]
  data <- data[!duplicated(data[, c("person_id", "occasion")]), ]

  schedule <- expand.grid(
    occasion = seq_len(n_occasions),
    person_id = sort(unique(data$person_id)),
    KEEP.OUT.ATTRS = FALSE
  )[, c("person_id", "occasion")]
  data <- merge(schedule, data, by = c("person_id", "occasion"), all.x = TRUE, sort = TRUE)
  data <- data[order(data$person_id, data$occasion), ]
  rownames(data) <- NULL
  data
}


# Screening on the share of observed outcomes
#
# Keeps the persons whose outcome was observed at a minimum share of their
# scheduled occasions.
#
# Arguments
#   data       Output of place_on_schedule().
#   min_share  Minimum share of scheduled occasions with an observed outcome.
#
# Returns
#   The data of the retained persons.
screen_compliance <- function(data, min_share = 0.5) {
  share <- tapply(!is.na(data$outcome), data$person_id, mean)
  keep <- names(share)[share >= min_share]
  data[as.character(data$person_id) %in% keep, ]
}


# Carry the last observed value forward in one series
#
# Fills gaps of at most max_gap occasions with the last observed value. Longer
# gaps stay missing. Missing values before the first observation are filled
# with that first value.
#
# Arguments
#   x        Numeric vector with one person's series of one variable.
#   max_gap  Longest gap in occasions that is filled.
#
# Returns
#   The series with the short gaps filled.
carry_forward <- function(x, max_gap) {
  if (all(is.na(x))) {
    return(x)
  }
  first_observed <- which(!is.na(x))[1]
  if (first_observed > 1) {
    x[seq_len(first_observed - 1)] <- x[first_observed]
  }
  runs <- rle(is.na(x))
  run_end <- cumsum(runs$lengths)
  run_start <- run_end - runs$lengths + 1
  for (j in seq_along(runs$values)) {
    if (runs$values[j] && runs$lengths[j] <= max_gap) {
      x[run_start[j]:run_end[j]] <- x[run_start[j] - 1]
    }
  }
  x
}


# Carry missing values forward in several columns
#
# Applies carry_forward() to every listed column, separately for each person.
#
# Arguments
#   data     Data frame sorted by person and occasion.
#   columns  Character vector with the columns to fill.
#   max_gap  Longest gap in occasions that is filled.
#
# Returns
#   The data frame with the filled columns.
carry_forward_columns <- function(data, columns, max_gap) {
  data <- data[order(data$person_id, data$occasion), ]
  for (column in columns) {
    filled <- tapply(data[[column]], data$person_id, carry_forward, max_gap = max_gap)
    data[[column]] <- as.numeric(unlist(filled, use.names = FALSE))
  }
  data
}


# Prediction targets
#
# An occasion is a prediction target when the outcome was observed and all
# features could be computed. The first possible target is the occasion after
# the first complete window.
#
# Arguments
#   features       Data frame with the outcome and the features.
#   feature_names  Character vector with the feature columns.
#   window_length  Window length K in occasions.
#   horizon        Forecast horizon in occasions.
#
# Returns
#   Logical vector with one entry per row.
flag_targets <- function(features, feature_names, window_length, horizon = 1) {
  complete <- stats::complete.cases(features[, feature_names])
  features$occasion >= (window_length + horizon) & !is.na(features$outcome) & complete
}


# Screening on the number of targets and on a varying outcome
#
# Keeps the persons with a minimum number of prediction targets and an outcome
# that is not constant across these targets.
#
# Arguments
#   features     Data frame with the column target.
#   min_targets  Minimum number of prediction targets per person.
#
# Returns
#   The data of the retained persons.
screen_targets <- function(features, min_targets = 15) {
  n_targets <- tapply(features$target, features$person_id, sum)
  keep <- names(n_targets)[n_targets >= min_targets]
  features <- features[as.character(features$person_id) %in% keep, ]

  outcome_sd <- tapply(
    features$outcome[features$target], features$person_id[features$target],
    function(x) stats::sd(x, na.rm = TRUE)
  )
  keep <- names(outcome_sd)[!is.na(outcome_sd) & outcome_sd > 0]
  features[as.character(features$person_id) %in% keep, ]
}


# Prepare a dataset for prediction modeling
#
# Runs the preparation steps in order. With outcome_history = TRUE, the latest
# value, the window mean and the window SD of the outcome are added to the
# features. For these features, missing outcome values are carried forward in
# the same way as the predictors. The outcome as a prediction target is never
# filled in.
#
# Arguments
#   data             Data frame in long format.
#   person           Name of the column with the person identifier.
#   occasion         Name of the column with the scheduled occasion.
#   outcome          Name of the outcome column.
#   predictors       Character vector with the names of the predictors.
#   n_occasions      Number of scheduled occasions per person.
#   prompts_per_day  Number of prompts per day, used for the window length.
#   outcome_history  Add the outcome history to the features.
#   label            Label of the dataset. It enters the random seeds.
#   min_compliance   Minimum share of occasions with an observed outcome.
#   min_targets      Minimum number of prediction targets per person.
#
# Returns
#   List with
#     data           one row per retained person and scheduled occasion, with
#                    the outcome, the features, the target flag and the outer
#                    fold of the person
#     feature_names  names of the feature columns
#     window_length  window length K
#     cut_occasions  the five cut points in occasions
#     person_folds   outer fold of each person
#     inner_folds    inner folds of the training persons of each outer fold
#     screening      number of persons after each screening step
#     n_occasions, prompts_per_day, label, outcome_history  as given
prepare_data <- function(data, person, occasion, outcome, predictors, n_occasions,
                         prompts_per_day, outcome_history = FALSE, label,
                         min_compliance = 0.5, min_targets = 15) {
  K <- window_length(prompts_per_day)
  scheduled <- place_on_schedule(data, person, occasion, outcome, predictors, n_occasions)
  n_in_file <- length(unique(scheduled$person_id))
  retained <- screen_compliance(scheduled, min_compliance)
  n_compliance <- length(unique(retained$person_id))

  if (outcome_history) {
    retained$outcome_history <- retained$outcome
    predictors <- c(predictors, "outcome_history")
  }
  filled <- carry_forward_columns(retained, predictors, max_gap = K)

  built <- make_window_features(filled, predictors, K, n_occasions)
  features <- built$data
  features$target <- flag_targets(features, built$feature_names, K)

  n_enough <- sum(tapply(features$target, features$person_id, sum) >= min_targets)
  features <- screen_targets(features, min_targets)

  folds <- make_person_folds(features, label)
  features$fold <- folds$fold[match(as.character(features$person_id), folds$person_id)]
  features$row_id <- seq_len(nrow(features))
  rownames(features) <- NULL

  list(
    data = features,
    feature_names = built$feature_names,
    window_length = K,
    n_occasions = n_occasions,
    prompts_per_day = prompts_per_day,
    cut_occasions = make_cut_occasions(n_occasions),
    person_folds = folds,
    inner_folds = make_inner_folds(folds, label),
    screening = data.frame(
      step = c("in file", "compliance", "enough targets", "varying outcome"),
      persons = c(n_in_file, n_compliance, n_enough, length(unique(features$person_id)))
    ),
    label = label,
    outcome_history = outcome_history
  )
}


# Intraclass correlation of the outcome
#
# Share of the outcome variance that lies between persons, from a one-way
# analysis of variance that allows for unequal numbers of occasions.
#
# Arguments
#   outcome    Numeric vector with the outcome.
#   person_id  Vector with the person identifier of each value.
#
# Returns
#   A single number.
intraclass_correlation <- function(outcome, person_id) {
  person <- factor(person_id)
  n <- tapply(outcome, person, length)
  person_means <- tapply(outcome, person, mean)
  n_persons <- nlevels(person)
  n_total <- sum(n)
  between <- sum(n * (person_means - mean(outcome))^2) / (n_persons - 1)
  within <- sum((outcome - person_means[person])^2) / (n_total - n_persons)
  n_average <- (n_total - sum(n^2) / n_total) / (n_persons - 1)
  (between - within) / (between + (n_average - 1) * within)
}


# Description of a prepared dataset
#
# Gives the values that Table 1 of the article reports for a dataset. The
# intraclass correlation uses the outcome at the prediction targets. The share
# of missing values is the share of scheduled occasions without an observed
# outcome among the retained persons.
#
# Arguments
#   prepared  Output of prepare_data().
#
# Returns
#   Data frame with one row.
describe_prepared_data <- function(prepared) {
  data <- prepared$data
  targets <- data[data$target, ]
  n_predictors <- (length(prepared$feature_names) - 1) / 3 - prepared$outcome_history
  data.frame(
    persons = length(unique(data$person_id)),
    occasions_per_person = prepared$n_occasions,
    prompts_per_day = prepared$prompts_per_day,
    usable_targets = nrow(targets),
    predictors = n_predictors,
    icc = round(intraclass_correlation(targets$outcome, targets$person_id), 2),
    missing_percent = round(100 * mean(is.na(data$outcome)), 1),
    window_length = prepared$window_length
  )
}
