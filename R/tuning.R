# Tuning
#
# Selection of the tuned settings of a model. For the same persons, the
# candidates are compared on a validation block at the end of the training
# window. For new persons, they are compared with a person-blocked
# cross-validation among the training persons.

validation_share <- 0.20
min_validation_targets <- 3
n_inner_folds <- 5


# RMSE over the rows with a prediction
#
# Arguments
#   observed   Numeric vector with the observed outcome.
#   predicted  Numeric vector with the predictions, possibly with missing
#              values.
#
# Returns
#   A single number, or NA if no prediction is available.
validation_rmse <- function(observed, predicted) {
  available <- is.finite(observed) & is.finite(predicted)
  if (!any(available)) {
    return(NA_real_)
  }
  sqrt(mean((observed[available] - predicted[available])^2))
}


# Row of the tuning grid with the lowest validation RMSE
#
# Arguments
#   grid   Tuning grid of the model.
#   rmses  Numeric vector with the validation RMSE of every row.
#
# Returns
#   Row number. Ties go to the first row. If no row could be scored, the
#   default row of the grid is returned.
best_row <- function(grid, rmses) {
  if (all(is.na(rmses))) attr(grid, "default_row") else which.min(rmses)
}


# Tuning on a validation block
#
# Every row of the tuning grid is fitted on the first part of the training
# window and scored on the validation block, which is the last 20% of the
# window in scheduled occasions. The settings are tuned only if the validation
# block has enough targets. Otherwise the default row of the grid is used.
#
# The frozen and the updated scenarios were run with separate scripts. The
# first used one seed for all candidate fits, the second a separate seed for
# every candidate. Both are kept here so that the stored predictions can be
# reproduced.
#
# Arguments
#   learner           Name of the learner.
#   grid              Tuning grid of the model.
#   tuning_train      Training rows before the validation block.
#   validation        Rows of the validation block.
#   feature_names     Character vector with the feature columns.
#   random_intercept  Passed to the mixed-effects models.
#   seed              Random seed of the training window and model.
#   seed_per_setting  TRUE gives every row of the grid its own seed.
#   min_validation    Minimum number of validation targets for tuning.
#
# Returns
#   The selected row of the tuning grid.
tune_on_validation_block <- function(learner, grid, tuning_train, validation,
                                     feature_names, random_intercept, seed,
                                     seed_per_setting, min_validation = 1) {
  rmses <- rep(NA_real_, nrow(grid))
  if (nrow(validation) >= min_validation && nrow(tuning_train) >= 2) {
    for (i in seq_len(nrow(grid))) {
      predicted <- fit_and_predict(
        learner, tuning_train, validation, feature_names,
        settings = grid[i, , drop = FALSE], random_intercept = random_intercept,
        seed = if (seed_per_setting) make_seed(seed, "cfg", i) else seed
      )
      rmses[i] <- validation_rmse(validation$outcome, predicted)
    }
  }
  grid[best_row(grid, rmses), , drop = FALSE]
}


# Tuning with a person-blocked cross-validation
#
# Used for new persons. The training persons are divided into inner folds.
# Every row of the tuning grid is fitted on four folds and predicts the
# persons of the fifth, who are new to the model. Mixed-effects models
# therefore predict with the fixed part only, as they will for the test
# persons. The row with the lowest RMSE over all inner predictions is
# selected.
#
# Arguments
#   learner        Name of the learner.
#   grid           Tuning grid of the model.
#   train          Training rows (all targets of the training persons).
#   inner_folds    Data frame with the columns person_id and inner_fold for
#                  the training persons.
#   feature_names  Character vector with the feature columns.
#   seed           Random seed of the outer fold and model.
#
# Returns
#   The selected row of the tuning grid.
tune_with_inner_folds <- function(learner, grid, train, inner_folds, feature_names, seed) {
  rmses <- rep(NA_real_, nrow(grid))
  for (i in seq_len(nrow(grid))) {
    predicted <- rep(NA_real_, nrow(train))
    for (fold in seq_len(n_inner_folds)) {
      validation_persons <- inner_folds$person_id[inner_folds$inner_fold == fold]
      in_validation <- as.character(train$person_id) %in% as.character(validation_persons)
      predicted[in_validation] <- fit_and_predict(
        learner, train[!in_validation, ], train[in_validation, ], feature_names,
        settings = grid[i, , drop = FALSE], random_intercept = FALSE, seed = seed
      )
    }
    rmses[i] <- validation_rmse(train$outcome, predicted)
  }
  grid[best_row(grid, rmses), , drop = FALSE]
}
