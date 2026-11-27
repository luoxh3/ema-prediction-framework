# Features
#
# The window length, the window features of the predictors and of the outcome
# history, the time covariate, and the features for longer forecast horizons.


# Window length
#
# The window covers 5 to 10 occasions. With two or more prompts per day it is
# the smallest number of full days with at least five occasions, capped at 10
# occasions. It is one week for daily designs and five occasions for designs
# with less than one prompt per day.
#
# Arguments
#   prompts_per_day  Number of prompts per day.
#
# Returns
#   Window length K in occasions.
window_length <- function(prompts_per_day) {
  if (prompts_per_day >= 2) {
    as.integer(min(prompts_per_day * ceiling(5 / prompts_per_day), 10))
  } else if (prompts_per_day == 1) {
    7L
  } else {
    5L
  }
}


# Window statistics of one series
#
# Computes the latest value, the mean and the SD over the K occasions before
# every occasion. A window that contains a missing value gives missing
# statistics, as do the first K occasions.
#
# Arguments
#   x              Numeric vector with one person's series of one variable.
#   window_length  Window length K in occasions.
#
# Returns
#   Matrix with one row per occasion and the columns latest, mean and sd.
window_statistics <- function(x, window_length) {
  n <- length(x)
  statistics <- matrix(NA_real_, n, 3, dimnames = list(NULL, c("latest", "mean", "sd")))
  for (t in (window_length + 1):n) {
    window <- x[(t - window_length):(t - 1)]
    if (anyNA(window)) {
      next
    }
    statistics[t, ] <- c(window[window_length], mean(window), stats::sd(window))
  }
  statistics
}


# Window features
#
# For every target occasion t, the features are computed from the occasions
# t - K to t - 1, so they use information before the target only. Each
# predictor gives three features, its latest value, its window mean and its
# window SD. The time covariate is the occasion divided by the number of
# scheduled occasions. All variables stay on their original scales.
#
# Arguments
#   data           Data frame with one row per person and scheduled occasion
#                  and the columns person_id, occasion, outcome and the
#                  predictors, after carrying missing values forward.
#   predictors     Character vector with the names of the predictors.
#   window_length  Window length K in occasions.
#   n_occasions    Number of scheduled occasions per person.
#
# Returns
#   List with
#     data           data frame with person_id, occasion, outcome and the
#                    features
#     feature_names  names of the feature columns, three per predictor in the
#                    order of predictors, followed by time_in_study
make_window_features <- function(data, predictors, window_length, n_occasions) {
  data <- data[order(data$person_id, data$occasion), ]
  features <- data.frame(
    person_id = data$person_id, occasion = data$occasion, outcome = data$outcome
  )
  persons <- as.character(unique(data$person_id))

  for (predictor in predictors) {
    per_person <- tapply(data[[predictor]], data$person_id, window_statistics,
                         window_length = window_length)
    statistics <- do.call(rbind, per_person[persons])
    for (statistic in colnames(statistics)) {
      features[[paste(predictor, statistic, sep = "_")]] <- statistics[, statistic]
    }
  }
  features$time_in_study <- features$occasion / n_occasions

  feature_names <- c(
    as.vector(t(outer(predictors, c("_latest", "_mean", "_sd"), paste0))),
    "time_in_study"
  )
  list(data = features, feature_names = feature_names)
}


# Features for a longer forecast horizon
#
# For a forecast h occasions ahead, the features of a target occasion come
# from the window that ends h occasions before it. The window features are
# therefore moved h - 1 occasions later, and the prediction targets are marked
# again. The time covariate stays that of the target occasion.
#
# Arguments
#   prepared  Output of prepare_data().
#   horizon   Forecast horizon in occasions.
#
# Returns
#   The prepared data with the features and targets of this horizon. The
#   horizon is stored in the element horizon.
set_forecast_horizon <- function(prepared, horizon) {
  horizon <- as.integer(horizon)
  data <- prepared$data[order(prepared$data$person_id, prepared$data$occasion), ]
  if (horizon > 1) {
    shifted <- setdiff(prepared$feature_names, "time_in_study")
    source_rows <- match(
      paste(data$person_id, data$occasion - (horizon - 1L)),
      paste(data$person_id, data$occasion)
    )
    data[, shifted] <- data[source_rows, shifted]
  }
  data$target <- flag_targets(data, prepared$feature_names, prepared$window_length, horizon)
  prepared$data <- data
  prepared$horizon <- horizon
  prepared
}
