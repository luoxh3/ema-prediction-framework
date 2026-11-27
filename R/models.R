# Prediction models
#
# The 13 prediction models that enter the comparisons of the article, their
# tuning grids and one fitting function per learner. All fitting functions
# take the training rows and the rows to predict and return the predictions.
# The mixed-effects models have a random intercept per person. Settings that
# are not tuned are kept at the values listed in Table S4 of the supplementary
# material.

library(randomForest)
library(xgboost)
library(dbarts)
library(lme4)
library(mgcv)
library(LongituRF)
library(stan4bart)
library(rpart)

source("R/boostmert.R")


# The models. seed_label is the name under which a model enters the random
# seeds. It is the name the model had when the reported results were produced,
# so changing it changes the seeds.
model_table <- data.frame(
  model = c(
    "idio_rf", "idio_gtb", "idio_bart",
    "nomo_lm", "nomo_gam", "nomo_rf", "nomo_gtb", "nomo_bart",
    "lmm", "gamm", "merf", "boostmert", "ml_bart"
  ),
  family = c(rep("idiographic", 3), rep("nomothetic", 5), rep("mixed-effects", 5)),
  learner = c(
    "rf", "gtb", "bart",
    "lm", "gam", "rf", "gtb", "bart",
    "lmm", "gamm", "merf", "boostmert", "ml_bart"
  ),
  tuned = c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE),
  seed_label = c(
    "idio_rf", "idio_xgb", "idio_bart",
    "nomo_lm", "nomo_gam", "nomo_rf", "nomo_xgb", "nomo_bart",
    "mix_lmm", "mix_gamm", "mix_merf", "mix_gtb", "mix_bart"
  ),
  stringsAsFactors = FALSE
)


# Tuning grid of a model
#
# Every tree ensemble has two tuned settings with two values each. The linear
# and the additive models are not tuned. The attribute default_row marks the
# row that is used when the settings cannot be tuned, for example for a person
# with fewer than three targets in the validation block.
#
# Arguments
#   model       Name of the model (column model of model_table).
#   n_features  Number of features.
#
# Returns
#   Data frame with one row per combination of settings, or NULL for a model
#   that is not tuned.
tuning_grid <- function(model, n_features) {
  learner <- model_table$learner[model_table$model == model]
  if (learner %in% c("rf", "merf")) {
    mtry_values <- unique(c(max(1L, floor(sqrt(n_features))), max(1L, floor(n_features / 3))))
    grid <- unique(expand.grid(ntree = c(500L, 1000L), mtry = mtry_values))
    default <- which(grid$ntree == 500L & grid$mtry == max(1L, floor(n_features / 3)))[1]
  } else if (learner == "gtb") {
    grid <- expand.grid(rounds = c(25L, 100L), learning_rate = c(0.05, 0.1))
    default <- which(grid$rounds == 25L & grid$learning_rate == 0.1)[1]
  } else if (learner == "boostmert") {
    grid <- expand.grid(rounds = c(100L, 500L), learning_rate = c(0.05, 0.1))
    default <- which(grid$rounds == 100L & grid$learning_rate == 0.1)[1]
  } else if (learner %in% c("bart", "ml_bart")) {
    grid <- expand.grid(ntree = c(50L, 200L), k = c(2, 3))
    default <- which(grid$ntree == 200L & grid$k == 2)[1]
  } else {
    return(NULL)
  }
  attr(grid, "default_row") <- default
  grid
}


# Linear model
#
# Arguments
#   train          Data frame with the training rows (outcome and features).
#   test           Data frame with the rows to predict.
#   feature_names  Character vector with the feature columns.
#   ...            Not used.
#
# Returns
#   Numeric vector with the predictions for test.
fit_lm <- function(train, test, feature_names, ...) {
  fit <- stats::lm(outcome ~ ., data = train[, c("outcome", feature_names)])
  suppressWarnings(as.numeric(stats::predict(fit, newdata = test)))
}


# Random forest
#
# Arguments
#   train          Data frame with the training rows (outcome and features).
#   test           Data frame with the rows to predict.
#   feature_names  Character vector with the feature columns.
#   settings       One row of the tuning grid (ntree, mtry).
#   ...            Not used.
#
# Returns
#   Numeric vector with the predictions for test.
fit_rf <- function(train, test, feature_names, settings, ...) {
  fit <- randomForest::randomForest(
    x = train[, feature_names], y = train$outcome,
    ntree = settings$ntree, mtry = min(settings$mtry, length(feature_names)),
    nodesize = 5, replace = TRUE
  )
  as.numeric(stats::predict(fit, test[, feature_names]))
}


# Gradient tree boosting
#
# Shallow trees with at least five observations per leaf and subsampling of
# rows and columns, because the idiographic models have small training sets.
#
# Arguments
#   train          Data frame with the training rows (outcome and features).
#   test           Data frame with the rows to predict.
#   feature_names  Character vector with the feature columns.
#   settings       One row of the tuning grid (rounds, learning_rate).
#   seed           Random seed.
#   ...            Not used.
#
# Returns
#   Numeric vector with the predictions for test.
fit_gtb <- function(train, test, feature_names, settings, seed, ...) {
  train_matrix <- xgboost::xgb.DMatrix(
    as.matrix(train[, feature_names]), label = train$outcome, nthread = 1
  )
  fit <- xgboost::xgb.train(
    params = list(
      objective = "reg:squarederror", eta = settings$learning_rate,
      nthread = 1, seed = seed %% 2147483647L,
      max_depth = 2, min_child_weight = 5, subsample = 0.8, colsample_bytree = 0.8
    ),
    data = train_matrix, nrounds = settings$rounds, verbose = 0
  )
  test_matrix <- xgboost::xgb.DMatrix(as.matrix(test[, feature_names]), nthread = 1)
  as.numeric(stats::predict(fit, test_matrix))
}


# Bayesian additive regression trees
#
# The predictions are posterior means. dbarts starts from an estimate of the
# residual SD that it takes from a linear model. With few training rows this
# estimate can be unavailable. The model is then fitted once more with the SD
# of the outcome as the starting value.
#
# Arguments
#   train          Data frame with the training rows (outcome and features).
#   test           Data frame with the rows to predict.
#   feature_names  Character vector with the feature columns.
#   settings       One row of the tuning grid (ntree, k).
#   ...            Not used.
#
# Returns
#   Numeric vector with the predictions for test.
fit_bart <- function(train, test, feature_names, settings, ...) {
  arguments <- list(
    x.train = train[, feature_names], y.train = train$outcome,
    x.test = test[, feature_names],
    ntree = settings$ntree, k = settings$k,
    power = 2, base = 0.95, verbose = FALSE, keeptrees = FALSE
  )
  thread_argument <- intersect(c("nthread", "n.threads"), names(formals(dbarts::bart)))
  if (length(thread_argument) == 1) {
    arguments[[thread_argument]] <- 1L
  }
  is_valid <- function(fit) {
    !inherits(fit, "error") && is.numeric(fit$yhat.test.mean) &&
      length(fit$yhat.test.mean) == nrow(test)
  }

  fit <- tryCatch(do.call(dbarts::bart, arguments), error = function(e) e)
  if (is_valid(fit)) {
    return(as.numeric(fit$yhat.test.mean))
  }
  outcome_sd <- stats::sd(train$outcome)
  if (is.finite(outcome_sd) && outcome_sd > 0) {
    arguments$sigest <- outcome_sd
    second_fit <- tryCatch(do.call(dbarts::bart, arguments), error = function(e) e)
    if (is_valid(second_fit)) {
      return(as.numeric(second_fit$yhat.test.mean))
    }
  }
  stop(if (inherits(fit, "error")) conditionMessage(fit) else "BART returned no predictions")
}


# Linear mixed model
#
# Fitted with REML. If the optimizer stops with an error, the model is fitted
# once more with the bobyqa optimizer.
#
# Arguments
#   train             Data frame with the training rows (person_id, outcome
#                     and features).
#   test              Data frame with the rows to predict.
#   feature_names     Character vector with the feature columns.
#   random_intercept  TRUE adds the person's predicted random intercept.
#                     FALSE gives the fixed part only, as for new persons.
#   ...               Not used.
#
# Returns
#   Numeric vector with the predictions for test.
fit_lmm <- function(train, test, feature_names, random_intercept, ...) {
  formula <- stats::reformulate(c(feature_names, "(1 | person_id)"), response = "outcome")
  fit <- tryCatch(
    suppressMessages(suppressWarnings(lme4::lmer(formula, data = train))),
    error = function(e) {
      suppressMessages(suppressWarnings(lme4::lmer(
        formula, data = train,
        control = lme4::lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
      )))
    }
  )
  random_part <- if (random_intercept) NULL else ~0
  suppressWarnings(as.numeric(stats::predict(
    fit, newdata = test, re.form = random_part, allow.new.levels = TRUE
  )))
}


# Terms of the additive models
#
# One smooth per feature with a basis dimension of at most five and no
# interactions. A feature with too few distinct values enters linearly. The
# time covariate also enters linearly, because the test occasions lie after
# the training occasions and a smooth would have to extrapolate.
#
# Arguments
#   train          Data frame with the training rows.
#   feature_names  Character vector with the feature columns.
#
# Returns
#   Character vector with one formula term per feature.
additive_terms <- function(train, feature_names) {
  vapply(feature_names, function(feature) {
    if (feature == "time_in_study") {
      return(feature)
    }
    n_values <- length(unique(train[[feature]][!is.na(train[[feature]])]))
    basis_dimension <- min(5L, n_values - 1L)
    if (basis_dimension >= 3) sprintf("s(%s, k = %d)", feature, basis_dimension) else feature
  }, character(1))
}


# Generalized additive model
#
# The smoothness is estimated with REML, so the model has no tuned settings.
#
# Arguments
#   train          Data frame with the training rows (outcome and features).
#   test           Data frame with the rows to predict.
#   feature_names  Character vector with the feature columns.
#   ...            Not used.
#
# Returns
#   Numeric vector with the predictions for test.
fit_gam <- function(train, test, feature_names, ...) {
  formula <- stats::as.formula(paste(
    "outcome ~", paste(additive_terms(train, feature_names), collapse = " + ")
  ))
  fit <- mgcv::gam(formula, data = train, method = "REML")
  as.numeric(mgcv::predict.gam(fit, newdata = test))
}


# Generalized additive mixed model
#
# The additive model with a random intercept per person, fitted with bam().
# If bam() fails, the same model is fitted with gam(). Persons who are not in
# the training data are predicted without the random intercept.
#
# Arguments
#   train             Data frame with the training rows (person_id, outcome
#                     and features).
#   test              Data frame with the rows to predict.
#   feature_names     Character vector with the feature columns.
#   random_intercept  TRUE adds the person's predicted random intercept.
#                     FALSE gives the fixed part only, as for new persons.
#   ...               Not used.
#
# Returns
#   Numeric vector with the predictions for test.
fit_gamm <- function(train, test, feature_names, random_intercept, ...) {
  train$person_factor <- factor(train$person_id)
  formula <- stats::as.formula(paste(
    "outcome ~",
    paste(c(additive_terms(train, feature_names), 's(person_factor, bs = "re")'), collapse = " + ")
  ))
  fit <- tryCatch(
    mgcv::bam(formula, data = train, method = "fREML", discrete = TRUE, nthreads = 1),
    error = function(e) NULL
  )
  if (is.null(fit)) {
    fit <- mgcv::gam(formula, data = train, method = "REML")
  }

  test$person_factor <- factor(as.character(test$person_id), levels = levels(train$person_factor))
  predicted <- rep(NA_real_, nrow(test))
  known <- random_intercept & !is.na(test$person_factor)
  if (any(known)) {
    predicted[known] <- as.numeric(stats::predict(fit, newdata = test[known, , drop = FALSE]))
  }
  if (any(!known)) {
    unknown <- test[!known, , drop = FALSE]
    unknown$person_factor <- factor(
      levels(train$person_factor)[1], levels = levels(train$person_factor)
    )
    predicted[!known] <- as.numeric(stats::predict(
      fit, newdata = unknown, exclude = "s(person_factor)"
    ))
  }
  predicted
}


# Mixed-effects random forest
#
# MERF of the LongituRF package with a random intercept and no stochastic
# process, with up to 100 iterations. The convergence check of the package can
# overflow when the outcome has a wide scale and the series are long. The
# model is then fitted once more on the outcome divided by its SD, and the
# predictions are transformed back.
#
# Arguments
#   train             Data frame with the training rows (person_id, occasion,
#                     outcome and features).
#   test              Data frame with the rows to predict.
#   feature_names     Character vector with the feature columns.
#   settings          One row of the tuning grid (ntree, mtry).
#   random_intercept  TRUE adds the person's predicted random intercept.
#                     FALSE gives the fixed part only, as for new persons.
#   seed              Random seed, set again before the second fit.
#   ...               Not used.
#
# Returns
#   Numeric vector with the predictions for test.
fit_merf <- function(train, test, feature_names, settings, random_intercept, seed, ...) {
  fit_once <- function(outcome) {
    fit <- NULL
    invisible(utils::capture.output(
      fit <- LongituRF::MERF(
        X = train[, feature_names], Y = outcome, id = train$person_id,
        Z = matrix(1, nrow(train), 1), time = train$occasion, sto = "none",
        iter = 100L, mtry = min(settings$mtry, length(feature_names)),
        ntree = settings$ntree
      )
    ))
    fit
  }
  predict_from <- function(fit, scale) {
    predicted <- as.numeric(stats::predict(fit$forest, test[, feature_names])) * scale
    if (!random_intercept) {
      return(predicted)
    }
    intercepts <- as.numeric(fit$random_effects)[match(test$person_id, fit$id_btilde)] * scale
    intercepts[is.na(intercepts)] <- 0
    predicted + intercepts
  }

  fit <- tryCatch(fit_once(train$outcome), error = function(e) e)
  if (!inherits(fit, "error")) {
    return(predict_from(fit, 1))
  }
  outcome_sd <- stats::sd(train$outcome)
  if (!is.finite(outcome_sd) || outcome_sd <= 0) {
    stop(conditionMessage(fit))
  }
  set.seed(seed)
  second_fit <- tryCatch(fit_once(train$outcome / outcome_sd), error = function(e) e)
  if (inherits(second_fit, "error")) {
    stop(paste(conditionMessage(fit), "| second fit:", conditionMessage(second_fit)))
  }
  predict_from(second_fit, outcome_sd)
}


# Mixed-effects gradient tree boosting (BoostMERT)
#
# Uses the functions of Salditt, Humberg and Nestler (2023) in R/boostmert.R.
#
# Arguments
#   train             Data frame with the training rows (person_id, outcome
#                     and features).
#   test              Data frame with the rows to predict.
#   feature_names     Character vector with the feature columns.
#   settings          One row of the tuning grid (rounds, learning_rate).
#   random_intercept  TRUE adds the person's predicted random intercept.
#                     FALSE gives the fixed part only, as for new persons.
#   seed              Random seed.
#   ...               Not used.
#
# Returns
#   Numeric vector with the predictions for test.
fit_boostmert <- function(train, test, feature_names, settings, random_intercept, seed, ...) {
  formula <- stats::reformulate(feature_names, response = "outcome")
  fit <- mem_boost_mert(
    formula,
    data = as.data.frame(train[, c("outcome", feature_names, "person_id")]),
    random = ~ (1 | person_id), loss = "L2",
    n.trees = settings$rounds, shrinkage = settings$learning_rate,
    interaction.depth = 1, bag.fraction = 0.5, minsplit = 20, cp = 0.01,
    maxIter_memboost = 100L, minIter_memboost = 0,
    conv_memboost = 0.001, verbose_memboost = FALSE, seed = seed
  )
  predicted <- as.numeric(predict.gtb(
    fit$boosting_ensemble, as.data.frame(test[, feature_names])
  ))
  if (!random_intercept) {
    return(predicted)
  }
  intercepts <- as.numeric(fit$raneffs[, 1])[match(test$person_id, unique(train$person_id))]
  intercepts[is.na(intercepts)] <- 0
  predicted + intercepts
}


# Multilevel BART
#
# stan4bart with a random intercept per person and the default MCMC settings
# of the package. stan4bart reads its formula from the call as it is written,
# so the formula is built as an expression and inserted into the call. The
# prediction is the posterior mean of the BART part plus the posterior mean of
# the person's random intercept.
#
# Arguments
#   train             Data frame with the training rows (person_id, outcome
#                     and features).
#   test              Data frame with the rows to predict.
#   feature_names     Character vector with the feature columns.
#   settings          One row of the tuning grid (ntree, k).
#   random_intercept  TRUE adds the person's predicted random intercept.
#                     FALSE gives the fixed part only, as for new persons.
#   seed              Random seed.
#   ...               Not used.
#
# Returns
#   Numeric vector with the predictions for test.
fit_ml_bart <- function(train, test, feature_names, settings, random_intercept, seed, ...) {
  feature_sum <- Reduce(function(a, b) call("+", a, b), lapply(feature_names, as.name))
  bart_term <- as.call(list(as.name("bart"), feature_sum))
  intercept_term <- call("(", call("|", 1, as.name("person_id")))
  formula <- call("~", as.name("outcome"), call("+", bart_term, intercept_term))

  arguments <- list(
    quote(stan4bart::stan4bart),
    formula = formula, data = quote(train), verbose = -1L, seed = seed,
    bart_args = list(n.trees = settings$ntree, k = settings$k, keepTrees = TRUE)
  )
  if ("cores" %in% names(formals(stan4bart::stan4bart))) {
    arguments$cores <- 1L
  }
  fit <- eval(as.call(arguments))

  predicted <- rowMeans(stats::predict(fit, newdata = test, type = "indiv.bart"))
  if (!random_intercept) {
    return(as.numeric(predicted))
  }
  draws <- dbarts::extract(fit, type = "ranef")$person_id
  intercepts <- rowMeans(draws[1, , , drop = TRUE])
  names(intercepts) <- dimnames(draws)[[2]]
  intercepts <- intercepts[as.character(test$person_id)]
  intercepts[is.na(intercepts)] <- 0
  as.numeric(predicted + intercepts)
}


learners <- list(
  lm = fit_lm, gam = fit_gam, rf = fit_rf, gtb = fit_gtb, bart = fit_bart,
  lmm = fit_lmm, gamm = fit_gamm, merf = fit_merf, boostmert = fit_boostmert,
  ml_bart = fit_ml_bart
)


# Fit one model and predict
#
# Sets the seed, fits the model and returns the predictions. If the model
# cannot be fitted, the predictions are missing and the error message is kept
# in the attribute error. No other model is fitted in its place.
#
# Arguments
#   learner           Name of the learner (column learner of model_table).
#   train             Data frame with the training rows.
#   test              Data frame with the rows to predict.
#   feature_names     Character vector with the feature columns.
#   settings          One row of the tuning grid, or NULL.
#   random_intercept  Passed to the mixed-effects models.
#   seed              Random seed.
#
# Returns
#   Numeric vector with the predictions for test.
fit_and_predict <- function(learner, train, test, feature_names, settings,
                            random_intercept, seed) {
  set.seed(seed)
  failed <- function(message) {
    structure(rep(NA_real_, nrow(test)), error = message)
  }
  predicted <- tryCatch(
    learners[[learner]](
      train = train, test = test, feature_names = feature_names,
      settings = settings, random_intercept = random_intercept, seed = seed
    ),
    error = function(e) failed(conditionMessage(e))
  )
  if (!is.numeric(predicted) || length(predicted) != nrow(test)) {
    predicted <- failed("The model returned no predictions.")
  }
  predicted
}
