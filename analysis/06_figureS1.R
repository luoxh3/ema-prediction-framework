# Figure S1. Person-level relative RMSE of the prediction models in the six
# training scenarios
#
# Run from the root folder of the repository, after 01_compute_metrics.R.
#
# Input:  analysis/metrics/rmse_person.csv
#         analysis/metrics/mixed_effects_advantage.csv
# Output: analysis/figures/FigureS1.png

source("R/plotting.R")

rmse_person <- fread("analysis/metrics/rmse_person.csv", colClasses = list(character = "person_id"))
advantage <- fread("analysis/metrics/mixed_effects_advantage.csv")

# Whiskers are cut at the axis limits. The medians are printed in a row above.
axis_lower <- 0.80
axis_upper <- 1.70
label_height <- 0.09


# Box panel of one scenario. Boxes show the median and the interquartile range
# over persons, whiskers extend to 1.5 times the interquartile range.
scenario_panel <- function(scenario_label, show_x, y_title) {
  shown <- models_in_scenario(scenario_label)
  x_levels <- c(unname(model_labels[shown]), "Baseline")
  data <- rmse_person[scenario == scenario_label & is.finite(relative_rmse)]
  data[, x := factor(ifelse(family == "baseline", "Baseline", model_labels[model]), levels = x_levels)]
  data[, family := factor(family, levels = family_levels)]

  boxes <- data[, {
    quartiles <- stats::quantile(relative_rmse, c(0.25, 0.5, 0.75))
    iqr <- quartiles[3] - quartiles[1]
    .(
      lower_whisker = max(min(relative_rmse[relative_rmse >= quartiles[1] - 1.5 * iqr]), axis_lower),
      q25 = quartiles[1], median = quartiles[2], q75 = quartiles[3],
      upper_whisker = min(max(relative_rmse[relative_rmse <= quartiles[3] + 1.5 * iqr]), axis_upper)
    )
  }, by = .(x, family)]
  setorder(boxes, x)

  ggplot(boxes, aes(x = x, fill = family)) +
    annotate("rect", xmin = length(shown) + 0.5, xmax = length(shown) + 1.5,
             ymin = -Inf, ymax = Inf, fill = "grey94", colour = NA) +
    geom_hline(yintercept = 1, linetype = 2, colour = "grey45", linewidth = 0.3) +
    geom_boxplot(aes(ymin = lower_whisker, lower = q25, middle = median, upper = q75, ymax = upper_whisker),
                 stat = "identity", linewidth = 0.25, width = 0.72, alpha = 0.85, colour = "grey20") +
    geom_text(aes(y = axis_upper + label_height / 2, label = sprintf("%.3f", median)),
              colour = "black", vjust = 0.5, size = pt(4.3), family = figure_font, fontface = "bold") +
    scale_x_discrete(drop = FALSE) +
    scale_fill_manual(values = family_colours, drop = FALSE) +
    scale_y_continuous(breaks = seq(1.0, 1.6, 0.2),
                       labels = function(x) sprintf("%.1f", x),
                       expand = expansion(mult = c(0.01, 0.01))) +
    coord_cartesian(ylim = c(axis_lower, axis_upper + label_height)) +
    labs(y = "Relative RMSE, person level") +
    theme_panel(show_x, y_title)
}


# Table above the panel. For each dataset, the best mixed-effects model and its
# comparator are the same as in Figure 3. The table gives the share of persons
# for whom the mixed-effects model had the lower RMSE, and the number of
# datasets with a significant difference in either direction (one-sided
# Wilcoxon signed-rank tests on the persons' log RMSE ratios, alpha = .05).
comparison_table <- function(scenario_label) {
  summarise_comparison <- function(rows) {
    share <- 100 * rows$share_persons_mixed_better
    c(
      sprintf("%.0f (%.0f, %.0f)", stats::median(share), min(share), max(share)),
      sprintf("%d/%d", sum(rows$p_mixed_better < 0.05), sum(rows$p_comparator_better < 0.05))
    )
  }
  rows <- advantage[scenario == scenario_label]
  baseline <- rows[comparison == "baseline"]
  table <- data.frame(
    c("Best non-mixed", baseline_labels[[baseline$comparator[1]]]),
    rbind(summarise_comparison(rows[comparison == "best_nonmixed"]),
          summarise_comparison(baseline)),
    stringsAsFactors = FALSE
  )
  names(table) <- c("Best mixed vs", "Persons mixed better, % median (range)", "Sig. +/-")
  table_panel(table, widths = c(0.30, 0.50, 0.20))
}


show_x <- c(A = FALSE, B = FALSE, C = TRUE, D = TRUE, N1 = TRUE, N2 = TRUE)
y_title <- c(A = TRUE, B = FALSE, C = TRUE, D = FALSE, N1 = TRUE, N2 = FALSE)

cells <- lapply(names(scenario_titles), function(s) {
  scenario_cell(s, comparison_table(s), scenario_panel(s, show_x[[s]], y_title[[s]]), show_x[[s]])
})
names(cells) <- names(scenario_titles)

layout <- assemble_scenarios(cells)
save_figure(layout$figure, "FigureS1", layout$width, layout$height)
