# Validation
#
# Random seeds, cut points and person folds, and the three validation
# approaches of the framework.
#   repeated_holdout()   same persons, frozen model (scenarios A and C)
#   rolling_forward()    same persons, updated model (scenarios B and D), and
#                        the longer forecast horizons and lower update
#                        frequencies
#   person_blocked_cv()  new persons (scenarios N1 and N2)
# Whether the outcome history is among the predictors is decided when the data
# are prepared (see prepare_data()).

master_seed <- 20260822L
cut_proportions <- c(0.60, 0.65, 0.70, 0.75, 0.80)
n_folds <- 5


# Random seed from a set of labels
#
# Every fit has its own seed, which is computed from the master seed and the
# labels that identify the fit (dataset, validation approach, cut point or
# fold, model, and person for the idiographic models). The results therefore
# do not depend on the order in which the fits are run.
#
# Arguments
#   ...  Labels, converted to character.
#
# Returns
#   An integer seed.
make_seed <- function(...) {
  labels <- vapply(list(master_seed, ...), as.character, character(1))
  hash <- 0
  for (code in utf8ToInt(paste(labels, collapse = "|"))) {
    hash <- (hash * 131 + code) %% 2147483647
  }
  as.integer(max(1, hash))
}


# Cut points in occasions
#
# The cut points lie at 60%, 65%, 70%, 75% and 80% of the scheduled occasions
# and are the same for all persons. If a short series does not give five
# different occasions, the five occasions up to the 80% position are used.
#
# Arguments
#   n_occasions  Number of scheduled occasions per person.
#
# Returns
#   Integer vector with five cut points.
make_cut_occasions <- function(n_occasions) {
  cuts <- floor(cut_proportions * n_occasions)
  if (length(unique(cuts)) < length(cut_proportions)) {
    last <- floor(0.80 * n_occasions)
    cuts <- seq(last - length(cut_proportions) + 1, last)
  }
  as.integer(cuts)
}


# Person folds for the prediction of new persons
#
# Every person belongs to one of five folds. The folds are balanced on the
# level of the outcome. Persons are grouped by the quartiles of their mean
# outcome, shuffled within each group and dealt to the folds in turn.
#
# Arguments
#   data   Data frame with the columns person_id and outcome.
#   label  Label of the dataset, which enters the random seed.
#
# Returns
#   Data frame with one row per person and the columns person_id,
#   outcome_mean, stratum and fold.
make_person_folds <- function(data, label) {
  outcome_mean <- tapply(data$outcome, data$person_id, function(x) mean(x, na.rm = TRUE))
  persons <- data.frame(
    person_id = names(outcome_mean), outcome_mean = as.numeric(outcome_mean),
    stringsAsFactors = FALSE
  )
  quartiles <- stats::quantile(persons$outcome_mean, probs = seq(0, 1, length.out = 5))
  persons$stratum <- cut(persons$outcome_mean, breaks = unique(quartiles),
                         include.lowest = TRUE, labels = FALSE)

  set.seed(make_seed(label, "between_outer_folds"))
  persons$fold <- NA_integer_
  for (stratum in sort(unique(persons$stratum))) {
    members <- which(persons$stratum == stratum)
    members <- members[sample.int(length(members))]
    persons$fold[members] <- rep_len(seq_len(n_folds), length(members))
  }
  persons
}


# Inner folds for tuning
#
# For every outer fold, the training persons are shuffled and dealt to five
# inner folds.
#
# Arguments
#   person_folds  Output of make_person_folds().
#   label         Label of the dataset, which enters the random seed.
#
# Returns
#   Data frame with the columns person_id, outer_fold and inner_fold. A person
#   has one row for every outer fold in which the person is a training person.
make_inner_folds <- function(person_folds, label) {
  inner <- NULL
  for (fold in seq_len(n_folds)) {
    training_persons <- person_folds$person_id[person_folds$fold != fold]
    set.seed(make_seed(label, "between_inner_folds", fold))
    training_persons <- training_persons[sample.int(length(training_persons))]
    inner <- rbind(inner, data.frame(
      person_id = training_persons, outer_fold = fold,
      inner_fold = rep_len(seq_len(n_inner_folds), length(training_persons)),
      stringsAsFactors = FALSE
    ))
  }
  inner
}


# Tune, train and predict for one training window
#
# Nomothetic and mixed-effects models are trained on the rows of all persons
# together. Idiographic models are tuned and trained separately for every
# person who has test rows, with a seed of their own.
#
# Arguments
#   model             Name of the model.
#   train             Training rows.
#   test              Rows to predict.
#   tuning_train      Training rows before the validation block.
#   validation        Rows of the validation block.
#   feature_names     Character vector with the feature columns.
#   seed              Random seed of the training window and model.
#   seed_per_setting  Passed to tune_on_validation_block().
#
# Returns
#   Data frame with the columns person_id, occasion, y_obs, predicted and
#   error (NA, or the message of a fit that failed).
train_and_predict <- function(model, train, test, tuning_train, validation,
                              feature_names, seed, seed_per_setting) {
  info <- model_table[model_table$model == model, ]
  grid <- tuning_grid(model, length(feature_names))
  collect <- function(rows, predicted) {
    error <- attr(predicted, "error")
    data.frame(
      person_id = rows$person_id, occasion = rows$occasion, y_obs = rows$outcome,
      predicted = as.numeric(predicted),
      error = rep(if (is.null(error)) NA_character_ else error, nrow(rows)),
      stringsAsFactors = FALSE
    )
  }

  if (info$family != "idiographic") {
    random_intercept <- info$family == "mixed-effects"
    settings <- NULL
    if (info$tuned) {
      settings <- tune_on_validation_block(
        info$learner, grid, tuning_train, validation, feature_names,
        random_intercept, seed, seed_per_setting
      )
    }
    predicted <- fit_and_predict(
      info$learner, train, test, feature_names, settings, random_intercept, seed
    )
    return(collect(test, predicted))
  }

  per_person <- lapply(sort(unique(test$person_id)), function(person) {
    person_train <- train[train$person_id == person, ]
    person_test <- test[test$person_id == person, ]
    person_seed <- make_seed(seed, "person", person)
    settings <- NULL
    if (info$tuned) {
      settings <- tune_on_validation_block(
        info$learner, grid,
        tuning_train[tuning_train$person_id == person, ],
        validation[validation$person_id == person, ],
        feature_names, FALSE, person_seed, seed_per_setting,
        min_validation = min_validation_targets
      )
    }
    if (nrow(person_train) < 2) {
      predicted <- structure(rep(NA_real_, nrow(person_test)), error = "Fewer than two training rows.")
    } else {
      predicted <- fit_and_predict(
        info$learner, person_train, person_test, feature_names, settings, FALSE, person_seed
      )
    }
    collect(person_test, predicted)
  })
  do.call(rbind, per_person)
}


# Run a set of fits, on several cores if requested
#
# Arguments
#   units     List with one element per fit.
#   run_unit  Function that runs one element.
#   cores     Number of cores. More than one core uses forking, which is not
#             available on Windows. The results do not depend on this number.
#
# Returns
#   Data frame with the predictions of all units. Fits that failed are listed
#   in the attribute failures.
run_units <- function(units, run_unit, cores) {
  if (cores > 1) {
    results <- parallel::mclapply(units, run_unit, mc.cores = cores, mc.preschedule = FALSE)
  } else {
    results <- lapply(units, run_unit)
  }
  stopped <- vapply(results, inherits, logical(1), what = "try-error")
  if (any(stopped)) {
    stop("A fit stopped with an error: ", as.character(results[[which(stopped)[1]]]))
  }
  predictions <- do.call(rbind, results)
  rownames(predictions) <- NULL
  failed <- !is.na(predictions$error)
  failures <- unique(predictions[failed, c("model", "split", "person_id", "error")])
  predictions$error <- NULL
  attr(predictions, "failures") <- failures
  predictions
}


# Repeated holdout for the same persons with a frozen model
#
# At every cut point, the model is trained on the targets up to the cut point
# and predicts all later targets of the same persons without being refitted.
# This is the validation of scenario A (prepared data without the outcome
# history) and scenario C (with the outcome history).
#
# Arguments
#   prepared  Output of prepare_data().
#   models    Character vector with the names of the models to run.
#   cuts      Which of the five cut points to run (1 to 5).
#   cores     Number of cores (see run_units()).
#
# Returns
#   Data frame with one row per model, cut point and test target, with the
#   columns model, split (cut point in percent), person_id, occasion, y_obs
#   and predicted.
repeated_holdout <- function(prepared, models, cuts = 1:5, cores = 1) {
  data <- prepared$data
  units <- split(expand.grid(model = models, cut = cuts, stringsAsFactors = FALSE),
                 seq_len(length(models) * length(cuts)))

  run_unit <- function(unit) {
    cut_occasion <- prepared$cut_occasions[unit$cut]
    validation_start <- floor((1 - validation_share) * cut_occasion) + 1
    train <- data[data$target & data$occasion <= cut_occasion, ]
    seed_label <- model_table$seed_label[model_table$model == unit$model]
    result <- train_and_predict(
      unit$model,
      train = train,
      test = data[data$target & data$occasion > cut_occasion, ],
      tuning_train = train[train$occasion < validation_start, ],
      validation = train[train$occasion >= validation_start, ],
      feature_names = prepared$feature_names,
      seed = make_seed(prepared$label, "within", unit$cut, seed_label),
      seed_per_setting = FALSE
    )
    cbind(model = unit$model, split = 100 * cut_proportions[unit$cut], result,
          stringsAsFactors = FALSE)
  }
  run_units(units, run_unit, cores)
}


# Rolling forward with an expanding window for the same persons
#
# Starting at the 60% cut point, the model is trained on all targets up to an
# origin and predicts the targets until the next origin. The training window
# then grows to the next origin, the settings are tuned again and the model is
# refitted. With an update at every occasion and a forecast for the next
# occasion, this is the validation of scenario B (prepared data without the
# outcome history) and scenario D (with the outcome history).
#
# The other update frequencies and forecast horizons belong to the second
# analysis. A forecast h occasions ahead uses the features that are available
# h occasions before the target (see set_forecast_horizon()). With
# update_frequency = "none" the model is trained once at the 60% cut point,
# which gives a frozen model at a longer horizon.
#
# Arguments
#   prepared          Output of prepare_data().
#   models            Character vector with the names of the models to run.
#   update_frequency  "every_occasion", "daily", "weekly" or "none".
#   horizon           "next_occasion", "next_day" or "three_days".
#   cores             Number of cores (see run_units()).
#
# Returns
#   Data frame with one row per model and test target, with the columns model,
#   split (60), person_id, occasion, y_obs and predicted.
rolling_forward <- function(prepared, models,
                            update_frequency = "every_occasion",
                            horizon = "next_occasion", cores = 1) {
  per_day <- prepared$prompts_per_day
  horizon_occasions <- switch(
    horizon,
    next_occasion = 1L,
    next_day = max(1L, as.integer(round(per_day))),
    three_days = max(1L, as.integer(round(3 * per_day)))
  )
  step <- switch(
    update_frequency,
    every_occasion = 1L,
    daily = max(1L, as.integer(round(per_day))),
    weekly = max(1L, as.integer(round(7 * per_day))),
    none = NA_integer_
  )
  first_origin <- prepared$cut_occasions[1]
  last_occasion <- prepared$n_occasions
  if (is.na(step)) {
    origins <- first_origin
  } else {
    origins <- seq(first_origin, last_occasion - horizon_occasions, by = step)
  }
  next_origins <- c(origins[-1], last_occasion + 1L)

  data <- set_forecast_horizon(prepared, horizon_occasions)$data
  feature_set <- if (prepared$outcome_history) "S4" else "main"
  units <- split(
    expand.grid(model = models, origin = origins, stringsAsFactors = FALSE),
    seq_len(length(models) * length(origins))
  )

  # The labels in the seeds are those of the runs that produced the reported
  # results. The next-occasion forecasts with an update at every occasion were
  # run separately from the other combinations.
  unit_seed <- function(origin, seed_label) {
    if (horizon_occasions == 1L && identical(step, 1L)) {
      return(make_seed(prepared$label, "rolling_retune", feature_set, origin, seed_label))
    }
    update_label <- c(every_occasion = "every occasion", daily = "daily",
                      weekly = "weekly", none = "never")[[update_frequency]]
    make_seed(prepared$label, "horizon", feature_set, horizon_occasions, update_label,
              origin, seed_label)
  }

  run_unit <- function(unit) {
    next_origin <- next_origins[match(unit$origin, origins)]
    validation_start <- floor((1 - validation_share) * unit$origin) + 1
    train <- data[data$target & data$occasion <= unit$origin, ]
    test <- data[data$target & data$occasion >= unit$origin + horizon_occasions &
                   data$occasion < next_origin + horizon_occasions, ]
    if (nrow(test) == 0) {
      return(NULL)
    }
    seed_label <- model_table$seed_label[model_table$model == unit$model]
    result <- train_and_predict(
      unit$model,
      train = train,
      test = test,
      tuning_train = train[train$occasion < validation_start, ],
      validation = train[train$occasion >= validation_start, ],
      feature_names = prepared$feature_names,
      seed = unit_seed(unit$origin, seed_label),
      seed_per_setting = TRUE
    )
    cbind(model = unit$model, split = 100 * cut_proportions[1], result,
          stringsAsFactors = FALSE)
  }
  run_units(units, run_unit, cores)
}


# Person-blocked cross-validation for new persons
#
# The persons are divided into five folds. The model is trained on the persons
# of four folds and predicts all targets of the persons in the fifth, so no
# person is in the training and the test data at the same time. The settings
# are tuned inside the training persons (see tune_with_inner_folds()).
# Mixed-effects models predict new persons with the fixed part only.
# Idiographic models need data of the person and cannot be used here. This is
# the validation of scenario N1 (prepared data without the outcome history)
# and scenario N2 (with the outcome history).
#
# Arguments
#   prepared  Output of prepare_data().
#   models    Character vector with the names of nomothetic and mixed-effects
#             models.
#   folds     Which of the five outer folds to run (1 to 5).
#   cores     Number of cores (see run_units()).
#
# Returns
#   Data frame with one row per model and target, with the columns model,
#   split (outer fold), person_id, occasion, y_obs and predicted.
person_blocked_cv <- function(prepared, models, folds = 1:5, cores = 1) {
  families <- model_table$family[match(models, model_table$model)]
  if (any(families == "idiographic")) {
    stop("Idiographic models cannot predict new persons.")
  }
  data <- prepared$data[prepared$data$target, ]
  units <- split(expand.grid(model = models, fold = folds, stringsAsFactors = FALSE),
                 seq_len(length(models) * length(folds)))

  run_unit <- function(unit) {
    info <- model_table[model_table$model == unit$model, ]
    train <- data[data$fold != unit$fold, ]
    test <- data[data$fold == unit$fold, ]
    seed <- make_seed(prepared$label, "between", unit$fold, info$seed_label)
    settings <- NULL
    if (info$tuned) {
      settings <- tune_with_inner_folds(
        info$learner, tuning_grid(unit$model, length(prepared$feature_names)), train,
        prepared$inner_folds[prepared$inner_folds$outer_fold == unit$fold, ],
        prepared$feature_names, seed
      )
    }
    predicted <- fit_and_predict(
      info$learner, train, test, prepared$feature_names, settings,
      random_intercept = FALSE, seed = seed
    )
    error <- attr(predicted, "error")
    data.frame(
      model = unit$model, split = unit$fold,
      person_id = test$person_id, occasion = test$occasion, y_obs = test$outcome,
      predicted = as.numeric(predicted),
      error = rep(if (is.null(error)) NA_character_ else error, nrow(test)),
      stringsAsFactors = FALSE
    )
  }
  run_units(units, run_unit, cores)
}


# Predictions in the layout of the prediction files
#
# Puts the predictions of several models side by side, one row per target and
# one column per model, with the identifying columns of the files in
# predictions/.
#
# Arguments
#   predictions       Output of repeated_holdout(), rolling_forward() or
#                     person_blocked_cv().
#   dataset           Label of the dataset.
#   scenario          Training scenario, A, B, C, D, N1 or N2.
#   horizon           Forecast horizon.
#   update_frequency  Update frequency.
#
# Returns
#   Data table sorted by person, split and occasion.
as_prediction_table <- function(predictions, dataset, scenario,
                                horizon = "next_occasion", update_frequency = "none") {
  wide <- data.table::dcast(
    data.table::as.data.table(predictions),
    person_id + occasion + split + y_obs ~ model, value.var = "predicted"
  )
  data.table::setorder(wide, person_id, split, occasion)
  models <- intersect(model_table$model, names(wide))
  identifiers <- data.table::data.table(
    dataset = dataset, person_id = wide$person_id, occasion = wide$occasion,
    scenario = scenario, horizon = horizon, update_frequency = update_frequency,
    split = wide$split, y_obs = wide$y_obs
  )
  cbind(identifiers, wide[, models, with = FALSE])
}
