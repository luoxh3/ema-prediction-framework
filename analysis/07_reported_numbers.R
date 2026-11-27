# Numbers reported in the text, the figure notes and the tables in the figures
#
# Prints the numbers in the order of the Results section and writes them to a
# text file. Run from the root folder of the repository, after
# 01_compute_metrics.R and 02_figure1_examples.R.
#
# Input:  analysis/metrics/*.csv
#         predictions/datasets.csv, models.csv, persons.csv
# Output: analysis/metrics/reported_numbers.txt

library(data.table)

datasets <- fread("predictions/datasets.csv")
models <- fread("predictions/models.csv")
persons <- fread("predictions/persons.csv", colClasses = list(character = "person_id"))
rmse_sample <- fread("analysis/metrics/rmse_sample.csv")
rmse_person <- fread("analysis/metrics/rmse_person.csv", colClasses = list(character = "person_id"))
advantage <- fread("analysis/metrics/mixed_effects_advantage.csv")
horizon_cells <- fread("analysis/metrics/horizon_cells.csv")
within_person <- fread("analysis/metrics/within_person_rowland.csv", colClasses = list(character = "person_id"))
figure1 <- fread("analysis/metrics/figure1_examples.csv")

lines <- character()
say <- function(...) {
  lines <<- c(lines, sprintf(...))
}
heading <- function(text) {
  lines <<- c(lines, "", text, strrep("-", nchar(text)))
}
same_person <- c("A", "B", "C", "D")
all_scenarios <- c(same_person, "N1", "N2")
nonmixed <- advantage[comparison == "best_nonmixed"]
models_only <- rmse_sample[family != "baseline"]


heading("Datasets")
say("Datasets: %d, persons: %s, momentary assessments (usable targets): %s",
    nrow(datasets), format(sum(datasets$n_persons), big.mark = ","),
    format(sum(datasets$usable_targets), big.mark = ","))


heading("Figure 1, simulated predictions")
for (i in seq_len(nrow(figure1))) {
  say("Prediction %d: relative RMSE %.2f, r = %.2f, %d of %d occasions above the threshold reached, %d of %d alarms false",
      i, figure1$relative_rmse[i], figure1$r[i], figure1$hits[i],
      figure1$n_above_threshold[i], figure1$false_alarms[i], figure1$alarms[i])
}


heading("First question. Model families and learners in the six training scenarios")

# A mixed-effects model is the best model of a dataset and scenario when its
# advantage over the best non-mixed model is positive. Otherwise the best
# model is the best non-mixed model.
family_of <- stats::setNames(models$family, models$column)
mixed_best <- nonmixed[, .(n = sum(advantage_pct > 0)), by = scenario]
best_family <- nonmixed[, .(
  dataset, scenario,
  family = ifelse(advantage_pct > 0, "mixed-effects", family_of[comparator])
)]

say("Datasets in which a mixed-effects model was the best model: %s",
    paste(sprintf("%s %d", same_person, mixed_best[match(same_person, scenario)]$n), collapse = ", "))
for (s in all_scenarios) {
  rows <- nonmixed[scenario == s]
  say("%s: median advantage over the best non-mixed model %+.1f%% (range %+.2f%% to %+.1f%%)",
      s, stats::median(rows$advantage_pct), min(rows$advantage_pct), max(rows$advantage_pct))
}
say("Datasets with an idiographic model as the best model in B: %d",
    nrow(best_family[scenario == "B" & family == "idiographic"]))
say("Datasets with a nomothetic model as the best model in C: %d, in N1: %d, in N2: %d",
    nrow(best_family[scenario == "C" & family == "nomothetic"]),
    nrow(best_family[scenario == "N1" & family == "nomothetic"]),
    nrow(best_family[scenario == "N2" & family == "nomothetic"]))

mixed_medians <- models_only[family == "mixed-effects" & scenario %in% same_person,
                             .(median = stats::median(relative_rmse)), by = .(scenario, model)]
say("Median relative RMSE of the five mixed-effects models in A to D: %.3f to %.3f",
    min(mixed_medians$median), max(mixed_medians$median))

heading("Figure 3, tables above the panels")
for (s in all_scenarios) {
  for (comparison_name in c("best_nonmixed", "baseline")) {
    rows <- advantage[scenario == s & comparison == comparison_name]
    label <- if (comparison_name == "baseline") rows$comparator[1] else "best non-mixed"
    say("%s, best mixed vs %s: advantage %+.2f%% (%.2f to %.2f), lower in %d/%d, significant %d/%d",
        s, label, stats::median(rows$advantage_pct), min(rows$advantage_pct), max(rows$advantage_pct),
        sum(rows$advantage_pct > 0), nrow(rows), sum(rows$ci_lower > 0), sum(rows$ci_upper < 0))
  }
}

heading("Figure S1, person level")
person_counts <- rmse_person[, .(n = uniqueN(paste(dataset, person_id))), by = .(scenario, model)]
say("Persons with at least five test occasions in a test window, same-person scenarios: %s",
    format(max(person_counts[scenario %in% same_person]$n), big.mark = ","))
say("Persons in the new-person scenarios: %s",
    format(max(person_counts[scenario %in% c("N1", "N2")]$n), big.mark = ","))
say("Persons with Idio BART predictions: %s in A and C, %s in B and D",
    format(person_counts[scenario == "A" & model == "idio_bart"]$n, big.mark = ","),
    format(person_counts[scenario == "B" & model == "idio_bart"]$n, big.mark = ","))
for (s in all_scenarios) {
  for (comparison_name in c("best_nonmixed", "baseline")) {
    rows <- advantage[scenario == s & comparison == comparison_name]
    label <- if (comparison_name == "baseline") rows$comparator[1] else "best non-mixed"
    share <- 100 * rows$share_persons_mixed_better
    say("%s, best mixed vs %s: persons mixed better %.0f%% (%.0f to %.0f), significant %d/%d",
        s, label, stats::median(share), min(share), max(share),
        sum(rows$p_mixed_better < 0.05), sum(rows$p_comparator_better < 0.05))
  }
}


heading("Second question. Forecast horizon and update frequency (Figure 4)")
panel <- function(scenario_label, update) {
  horizon_cells[scenario == scenario_label & update_frequency == update]
}
panels <- list(A = panel("A", "none"), C = panel("C", "none"), `D weekly` = panel("D", "weekly"),
               `D daily` = panel("D", "daily"), `D every occasion` = panel("D", "every_occasion"))
for (name in names(panels)) {
  for (h in c("next_occasion", "next_day", "three_days")) {
    rows <- panels[[name]][horizon == h]
    say("%s, %s: median RMSE of the best model relative to the training mean %.3f, median advantage %+.1f%%",
        name, h, stats::median(rows$best_relative_to_train_mean), stats::median(rows$advantage_pct))
  }
}
say("Cells in which a mixed-effects model was the best model: %d of %d (nomothetic %d, idiographic %d)",
    sum(horizon_cells$best_family == "mixed-effects"), nrow(horizon_cells),
    sum(horizon_cells$best_family == "nomothetic"), sum(horizon_cells$best_family == "idiographic"))


heading("Third question. Within-person evaluation in Rowland (Figure 5)")
test_occasions <- persons[dataset == "Rowland" & split == 60]$n_test_targets
say("Persons: %d, median number of test occasions per person: %.0f",
    uniqueN(within_person$person_id), stats::median(test_occasions))
summary_table <- within_person[, .(
  median_relative_rmse = stats::median(relative_rmse),
  share_below_baseline = 100 * mean(relative_rmse < 1),
  median_r = stats::median(r, na.rm = TRUE),
  r_q25 = stats::quantile(r, 0.25, na.rm = TRUE),
  r_q75 = stats::quantile(r, 0.75, na.rm = TRUE),
  hit_rate_high = 100 * sum(hits_high) / sum(n_high_risk),
  false_alarm_ratio_high = 100 * (1 - sum(hits_high) / sum(alarms_high)),
  hit_rate_low = 100 * sum(hits_low) / sum(n_high_risk),
  false_alarm_ratio_low = 100 * (1 - sum(hits_low) / sum(alarms_low))
), by = .(scenario, family, model)]
for (i in seq_len(nrow(summary_table))) {
  row <- summary_table[i]
  say("%s, %s (%s): relative RMSE %.2f, below the baseline for %.0f%% of the persons, r %.2f (quartiles %.2f and %.2f)",
      row$scenario, row$family, row$model, row$median_relative_rmse, row$share_below_baseline,
      row$median_r, row$r_q25, row$r_q75)
  say("    high threshold: hit rate %.0f%%, false-alarm ratio %.0f%%; low threshold: hit rate %.0f%%, false-alarm ratio %.0f%%",
      row$hit_rate_high, row$false_alarm_ratio_high, row$hit_rate_low, row$false_alarm_ratio_low)
}
say("Ranges over the six models: relative RMSE %.2f to %.2f, share below the baseline %.0f%% to %.0f%%, r %.2f to %.2f",
    min(summary_table$median_relative_rmse), max(summary_table$median_relative_rmse),
    min(summary_table$share_below_baseline), max(summary_table$share_below_baseline),
    min(summary_table$median_r), max(summary_table$median_r))
say("High threshold: hit rates %.0f%% to %.0f%%, false-alarm ratios %.0f%% to %.0f%%",
    min(summary_table$hit_rate_high), max(summary_table$hit_rate_high),
    min(summary_table$false_alarm_ratio_high), max(summary_table$false_alarm_ratio_high))
say("Low threshold: hit rates %.0f%% to %.0f%%, false-alarm ratios %.0f%% to %.0f%%",
    min(summary_table$hit_rate_low), max(summary_table$hit_rate_low),
    min(summary_table$false_alarm_ratio_low), max(summary_table$false_alarm_ratio_low))
person_1 <- within_person[person_id == "46" & family == "mixed-effects"]
say("Person 1, best mixed-effects model: r = %.2f in A and %.2f in D",
    person_1[scenario == "A"]$r, person_1[scenario == "D"]$r)

writeLines(lines, "analysis/metrics/reported_numbers.txt")
cat(lines, sep = "\n")
