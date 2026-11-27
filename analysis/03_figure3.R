# Figure 3. Sample-level relative RMSE of the prediction models in the six
# training scenarios
#
# Run from the root folder of the repository, after 01_compute_metrics.R.
#
# Input:  analysis/metrics/rmse_sample.csv
#         analysis/metrics/mixed_effects_advantage.csv
# Output: analysis/figures/Figure3.png

source("R/plotting.R")

rmse_sample <- fread("analysis/metrics/rmse_sample.csv")
advantage <- fread("analysis/metrics/mixed_effects_advantage.csv")

# Values above the display limit are drawn as open triangles at the limit
display_limit <- 1.15
axis_lower <- 0.985


# Dot panel of one scenario. Each point is one dataset, the bar is the median
# across datasets. The position of the points along the x axis is jittered
# with a fixed seed.
scenario_panel <- function(scenario_label, show_x, y_title) {
  shown <- models_in_scenario(scenario_label)
  x_levels <- c(unname(model_labels[shown]), "Baseline")
  data <- rmse_sample[scenario == scenario_label]
  data[, x := factor(ifelse(family == "baseline", "Baseline", model_labels[model]), levels = x_levels)]
  data[, family := factor(family, levels = family_levels)]
  data[, above_limit := relative_rmse > display_limit]
  data[, value := pmin(relative_rmse, display_limit)]

  medians <- data[, .(median = stats::median(relative_rmse)), by = .(x, family)]
  medians[, value := pmin(median, display_limit)]
  medians[, near_limit := median > display_limit - 0.02]

  ggplot(data, aes(x, value, colour = family)) +
    annotate("rect", xmin = length(shown) + 0.5, xmax = length(shown) + 1.5,
             ymin = -Inf, ymax = Inf, fill = "grey94", colour = NA) +
    geom_hline(yintercept = 1, linetype = 2, colour = "grey45", linewidth = 0.3) +
    geom_point(aes(shape = above_limit), size = 0.65, alpha = 0.55, stroke = 0.35,
               position = position_jitter(width = 0.16, height = 0, seed = 1)) +
    geom_crossbar(data = medians, aes(ymin = value, ymax = value), width = 0.72, linewidth = 0.5) +
    geom_text(data = medians[near_limit == FALSE],
              aes(y = value + 0.004, label = sprintf("%.3f", median)),
              colour = "black", vjust = 0, size = pt(4.5), family = figure_font, fontface = "bold") +
    geom_text(data = medians[near_limit == TRUE],
              aes(y = value - 0.004, label = sprintf("%.3f", median)),
              colour = "black", vjust = 1, size = pt(4.5), family = figure_font, fontface = "bold") +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 2), guide = "none") +
    scale_x_discrete(drop = FALSE) +
    scale_colour_manual(values = family_colours, drop = FALSE) +
    scale_y_continuous(breaks = seq(1.0, display_limit, 0.05),
                       labels = function(x) sprintf("%.2f", x),
                       expand = expansion(mult = c(0.01, 0.01))) +
    coord_cartesian(ylim = c(axis_lower, display_limit + 0.006)) +
    labs(y = "Relative RMSE, sample level") +
    theme_panel(show_x, y_title)
}


# Table above the panel. It compares the best mixed-effects model with the
# best non-mixed model and with the baseline, across the 13 datasets.
comparison_table <- function(scenario_label) {
  signed <- function(x) ifelse(abs(x) < 0.05, sprintf("%+.2f", x), sprintf("%+.1f", x))
  unsigned <- function(x) ifelse(abs(x) < 0.05, sprintf("%.2f", x), sprintf("%.1f", x))
  summarise_comparison <- function(rows) {
    c(
      sprintf("%s (%s, %s)", signed(stats::median(rows$advantage_pct)),
              unsigned(min(rows$advantage_pct)), unsigned(max(rows$advantage_pct))),
      sprintf("%d/%d", sum(rows$advantage_pct > 0), nrow(rows)),
      sprintf("%d/%d", sum(rows$ci_lower > 0), sum(rows$ci_upper < 0))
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
  names(table) <- c("Best mixed vs", "Advantage % median (range)", "Lower", "Sig. +/-")
  table_panel(table, widths = c(0.28, 0.42, 0.14, 0.16))
}


# Only the lower panels show their x axis, and only the left panels the title
# of the y axis
show_x <- c(A = FALSE, B = FALSE, C = TRUE, D = TRUE, N1 = TRUE, N2 = TRUE)
y_title <- c(A = TRUE, B = FALSE, C = TRUE, D = FALSE, N1 = TRUE, N2 = FALSE)

cells <- lapply(names(scenario_titles), function(s) {
  scenario_cell(s, comparison_table(s), scenario_panel(s, show_x[[s]], y_title[[s]]), show_x[[s]])
})
names(cells) <- names(scenario_titles)

layout <- assemble_scenarios(cells)
save_figure(layout$figure, "Figure3", layout$width, layout$height)
