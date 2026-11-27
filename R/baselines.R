# Baselines
#
# Simple predictions from the outcome alone that use the same outcome
# information as the models of a training scenario. Each function returns one
# baseline prediction for every row of a table of targets, so the result can
# be added to a prediction table as a column.


# Training-period mean (scenario A)
#
# The person's mean of the observed outcome up to the cut point. All occasions
# with an observed outcome count, including the first K occasions, which
# cannot be prediction targets.
#
# Arguments
#   prepared  Output of prepare_data().
#   targets   Data frame with the columns person_id and split (cut point in
#             percent).
#
# Returns
#   Numeric vector with one prediction per row of targets.
baseline_train_mean <- function(prepared, targets) {
  data <- prepared$data[!is.na(prepared$data$outcome), ]
  predicted <- rep(NA_real_, nrow(targets))
  for (k in seq_along(cut_proportions)) {
    in_training <- data$occasion <= prepared$cut_occasions[k]
    means <- tapply(data$outcome[in_training], data$person_id[in_training], mean)
    rows <- which(targets$split == 100 * cut_proportions[k])
    predicted[rows] <- means[as.character(targets$person_id[rows])]
  }
  predicted
}


# Window mean (scenarios B, C, D and N2)
#
# The mean of the person's outcome over the K occasions before the target.
# This is the window mean among the outcome history features, so the data have
# to be prepared with outcome_history = TRUE.
#
# Arguments
#   prepared  Output of prepare_data() with outcome_history = TRUE.
#   targets   Data frame with the columns person_id and occasion.
#
# Returns
#   Numeric vector with one prediction per row of targets.
baseline_window_mean <- function(prepared, targets) {
  rows <- match(
    paste(targets$person_id, targets$occasion),
    paste(prepared$data$person_id, prepared$data$occasion)
  )
  prepared$data$outcome_history_mean[rows]
}


# Grand mean (scenario N1)
#
# The mean of the outcome over all targets of the training persons of the
# fold. It is the best constant prediction for a person without own data.
#
# Arguments
#   prepared  Output of prepare_data().
#   targets   Data frame with the column split (outer fold).
#
# Returns
#   Numeric vector with one prediction per row of targets.
baseline_grand_mean <- function(prepared, targets) {
  data <- prepared$data[prepared$data$target, ]
  means <- vapply(seq_len(n_folds), function(fold) {
    mean(data$outcome[data$fold != fold])
  }, numeric(1))
  means[targets$split]
}
