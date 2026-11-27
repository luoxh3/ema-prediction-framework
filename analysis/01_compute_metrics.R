# Metrics behind the figures and the reported numbers
#
# Computes all metrics for the three questions of the article from the saved
# predictions.
# Run from the root folder of the repository.
#
# Input:  predictions/analysis1/, predictions/analysis2/
#         predictions/models.csv, scenarios.csv, datasets.csv, persons.csv
# Output: analysis/metrics/rmse_sample.csv
#         analysis/metrics/rmse_person.csv
#         analysis/metrics/mixed_effects_advantage.csv
#         analysis/metrics/rmse_horizon.csv
#         analysis/metrics/horizon_cells.csv
#         analysis/metrics/within_person_rowland.csv
#         analysis/metrics/within_person_examples.csv

source("R/metrics.R")

models <- fread("predictions/models.csv")
scenarios <- fread("predictions/scenarios.csv")
datasets <- fread("predictions/datasets.csv")
persons <- fread("predictions/persons.csv", colClasses = list(character = "person_id"))

compared <- models[type == "model" & in_manuscript_comparison == TRUE]$column
mixed <- models[column %in% compared & family == "mixed-effects"]$column
nonmixed <- setdiff(compared, mixed)
family_of <- stats::setNames(ifelse(models$type == "baseline", "baseline", models$family), models$column)
baseline_of <- stats::setNames(scenarios$baseline, scenarios$scenario)

read_predictions <- function(folder, dataset) {
  file <- sprintf("predictions/%s/%s_%s.csv", folder, folder, dataset)
  fread(file, colClasses = list(character = "person_id"))
}
cut_occasions_of <- function(dataset_label) {
  cuts <- unique(persons[dataset == dataset_label, .(split, cut_occasion)])
  cuts[order(split)]$cut_occasion
}


# First question. RMSE in the six training scenarios ------------------------

sample_list <- list()
person_list <- list()
advantage_list <- list()

for (ds in datasets$dataset) {
  predictions <- read_predictions("analysis1", ds)
  sums <- sum_squared_errors(
    predictions, cut_occasions_of(ds),
    columns = c(compared, unique(scenarios$baseline))
  )

  sample_table <- add_relative_rmse(sample_rmse(sums), compared, by = "scenario")
  person_table <- add_relative_rmse(
    person_rmse(sums), compared, by = c("scenario", "person_id")
  )

  # The seed differs between scenarios, so the six bootstraps are independent
  advantage <- rbindlist(lapply(seq_len(nrow(scenarios)), function(i) {
    s <- scenarios$scenario[i]
    result <- mixed_effects_advantage(
      sums = sums[scenario == s],
      sample_table = sample_table[scenario == s],
      person_table = person_table[scenario == s],
      mixed = mixed, nonmixed = nonmixed, baseline = baseline_of[[s]],
      seed = bootstrap_seed + i
    )
    cbind(scenario = s, result)
  }))

  sample_list[[ds]] <- cbind(dataset = ds, sample_table)
  person_list[[ds]] <- cbind(dataset = ds, person_table)
  advantage_list[[ds]] <- cbind(dataset = ds, advantage)
  cat("six scenarios:", ds, "\n")
}

rmse_sample <- rbindlist(sample_list)
rmse_sample[, family := family_of[model]]
rmse_person <- rbindlist(person_list)
rmse_person[, family := family_of[model]]
advantage <- rbindlist(advantage_list)


# Second question. Forecast horizon and update frequency ---------------------

# All conditions of a dataset are scored on the same occasions, from the 60%
# cut point plus the three-day horizon onward. The RMSE of the person's
# training-period mean is computed on the same occasions.
horizon_rmse <- function(ds) {
  info <- datasets[dataset == ds]
  first_occasion <- cut_occasions_of(ds)[1] + info$three_days_occasions
  predictions <- read_predictions("analysis2", ds)[occasion >= first_occasion]
  long <- melt(
    predictions,
    id.vars = c("scenario", "update_frequency", "horizon", "y_obs", "baseline_train_mean"),
    measure.vars = compared, variable.name = "model", value.name = "predicted",
    na.rm = TRUE, variable.factor = FALSE
  )
  result <- long[, .(
    n = .N,
    rmse = rmse(y_obs, predicted),
    rmse_train_mean = rmse(y_obs, baseline_train_mean)
  ), by = .(scenario, update_frequency, horizon, model)]

  # With one prompt per day, the next day is the next occasion and daily
  # updating is updating at every occasion. These conditions were run once,
  # and their results are used for both labels.
  if (info$next_day_occasions == 1) {
    as_next_day <- result[horizon == "next_occasion"]
    as_next_day[, horizon := "next_day"]
    result <- rbind(result, as_next_day)

    as_daily <- result[update_frequency == "every_occasion"]
    as_daily[, update_frequency := "daily"]
    result <- rbind(result, as_daily)

    have_every <- unique(result[update_frequency == "every_occasion", .(scenario, horizon)])
    as_every <- result[update_frequency == "daily"][!have_every, on = .(scenario, horizon)]
    as_every[, update_frequency := "every_occasion"]
    result <- rbind(result, as_every)
  }
  cbind(dataset = ds, result)
}

rmse_horizon <- rbindlist(lapply(datasets[in_analysis2 == TRUE]$dataset, horizon_rmse))
rmse_horizon[, family := family_of[model]]
rmse_horizon[, relative_to_train_mean := rmse / rmse_train_mean]

# Best model, best mixed-effects model and best non-mixed model of each cell
horizon_cells <- rmse_horizon[, {
  best <- which.min(rmse)
  best_mixed <- which(model %in% mixed)[which.min(rmse[model %in% mixed])]
  best_nonmixed <- which(model %in% nonmixed)[which.min(rmse[model %in% nonmixed])]
  .(
    best_model = model[best],
    best_family = family[best],
    best_relative_to_train_mean = relative_to_train_mean[best],
    mixed_model = model[best_mixed],
    nonmixed_model = model[best_nonmixed],
    advantage_pct = 100 * (rmse[best_nonmixed] / rmse[best_mixed] - 1)
  )
}, by = .(dataset, scenario, update_frequency, horizon)]


# Third question. Within-person evaluation in Rowland ------------------------

# The best model of each family in scenarios A and D, on the test occasions
# after the 60% cut point. The thresholds use the person's mean and SD of the
# observed outcome up to that cut point.
within_dataset <- "Rowland"
example_persons <- c("46", "40")

best_models <- rmse_sample[
  dataset == within_dataset & scenario %in% c("A", "D") & model %in% compared,
  .(model = model[which.min(rmse)]),
  by = .(scenario, family)
]

predictions <- read_predictions("analysis1", within_dataset)
predictions <- predictions[(scenario == "A" & split == 60) | scenario == "D"]
thresholds <- persons[dataset == within_dataset & split == 60,
                      .(person_id, train_mean, train_sd)]
predictions <- merge(predictions, thresholds, by = "person_id", sort = FALSE)

within_person <- rbindlist(lapply(seq_len(nrow(best_models)), function(i) {
  s <- best_models$scenario[i]
  m <- best_models$model[i]
  rows <- predictions[scenario == s]
  rows[, predicted := get(m)]
  rows[, baseline := get(baseline_of[[s]])]
  rows <- rows[!is.na(predicted) & !is.na(baseline)]
  result <- rows[, evaluate_within_person(
    y_obs, predicted, baseline,
    threshold_high = train_mean[1] + train_sd[1],
    threshold_low = train_mean[1] + 0.5 * train_sd[1]
  ), by = person_id]
  cbind(scenario = s, family = best_models$family[i], model = m, result)
}))

examples <- rbindlist(lapply(seq_len(nrow(best_models)), function(i) {
  s <- best_models$scenario[i]
  m <- best_models$model[i]
  rows <- predictions[scenario == s & person_id %in% example_persons]
  rows[, .(
    scenario = s, family = best_models$family[i], model = m, person_id,
    example = match(person_id, example_persons),
    occasion, test_occasion = occasion - cut_occasions_of(within_dataset)[1],
    y_obs, predicted = get(m),
    threshold_high = train_mean + train_sd,
    threshold_low = train_mean + 0.5 * train_sd
  )]
}))


# Write the tables -----------------------------------------------------------

dir.create("analysis/metrics", recursive = TRUE, showWarnings = FALSE)
fwrite(rmse_sample[, .(dataset, scenario, model, family, n_windows, rmse, relative_rmse)],
       "analysis/metrics/rmse_sample.csv")
fwrite(rmse_person[, .(dataset, scenario, model, family, person_id, n_windows, rmse, relative_rmse)],
       "analysis/metrics/rmse_person.csv")
fwrite(advantage, "analysis/metrics/mixed_effects_advantage.csv")
fwrite(rmse_horizon[, .(dataset, scenario, update_frequency, horizon, model, family, n,
                        rmse, rmse_train_mean, relative_to_train_mean)],
       "analysis/metrics/rmse_horizon.csv")
fwrite(horizon_cells, "analysis/metrics/horizon_cells.csv")
fwrite(within_person, "analysis/metrics/within_person_rowland.csv")
fwrite(examples, "analysis/metrics/within_person_examples.csv")
