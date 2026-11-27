# Figure 5. Evaluation of the best model of each family on the three aspects
# of the evaluation in scenarios A and D (Rowland dataset)
#
# Run from the root folder of the repository, after 01_compute_metrics.R.
#
# Input:  analysis/metrics/within_person_rowland.csv
#         analysis/metrics/within_person_examples.csv
# Output: analysis/figures/Figure5.png

source("R/plotting.R")

persons <- fread("analysis/metrics/within_person_rowland.csv", colClasses = list(character = "person_id"))
examples <- fread("analysis/metrics/within_person_examples.csv", colClasses = list(character = "person_id"))

families <- c("idiographic", "mixed-effects", "nomothetic")
example_ids <- unique(examples[order(example)]$person_id)
example_shapes <- c(21, 24)

font_axis <- 6.5
font_title <- 7.2
font_head <- 7
font_text <- 5.6
font_number <- 5.3
grid_colour <- "grey72"
border <- theme(panel.border = element_rect(colour = "grey30", fill = NA, linewidth = 0.4))

# Hit rate among the high-risk occasions and false-alarm ratio among the
# alarms. Both are undefined for a person without high-risk occasions or
# without alarms.
persons[, hit_rate_high := ifelse(n_high_risk > 0, hits_high / n_high_risk, NA_real_)]
persons[, hit_rate_low := ifelse(n_high_risk > 0, hits_low / n_high_risk, NA_real_)]
persons[, false_alarms_high := alarms_high - hits_high]
persons[, false_alarms_low := alarms_low - hits_low]
persons[, false_alarm_ratio_high := ifelse(alarms_high > 0, false_alarms_high / alarms_high, NA_real_)]
persons[, false_alarm_ratio_low := ifelse(alarms_low > 0, false_alarms_low / alarms_low, NA_real_)]

# Scenario A in a lighter and scenario D in a darker shade of the family colour
scenario_colours <- function(family) {
  colour <- family_colours[[family]]
  c(
    A = grDevices::colorRampPalette(c("white", colour))(100)[68],
    D = grDevices::colorRampPalette(c(colour, "black"))(100)[35]
  )
}


# Panels (a) to (f). Distributions over persons ------------------------------

# For (a) and (b) the number on the right is the median over persons. For (c)
# to (f) it is the proportion pooled over persons, with the number of persons
# with a defined value in parentheses.
metrics <- list(
  list(value = "relative_rmse", title = "(a) Relative RMSE",
       limits = c(0.4, 1.6), breaks = seq(0.4, 1.6, 0.4), reference = 1, pooled = NULL),
  list(value = "r", title = "(b) Within-person correlation",
       limits = c(-0.4, 1), breaks = seq(-0.4, 0.8, 0.4), reference = 0, pooled = NULL),
  list(value = "hit_rate_high", title = "(c) Hit rate (high threshold)",
       limits = c(0, 1), breaks = seq(0, 1, 0.25), reference = NULL, pooled = c("hits_high", "n_high_risk")),
  list(value = "false_alarm_ratio_high", title = "(d) False alarm ratio (high threshold)",
       limits = c(0, 1), breaks = seq(0, 1, 0.25), reference = NULL, pooled = c("false_alarms_high", "alarms_high")),
  list(value = "hit_rate_low", title = "(e) Hit rate (low threshold)",
       limits = c(0, 1), breaks = seq(0, 1, 0.25), reference = NULL, pooled = c("hits_low", "n_high_risk")),
  list(value = "false_alarm_ratio_low", title = "(f) False alarm ratio (low threshold)",
       limits = c(0, 1), breaks = seq(0, 1, 0.25), reference = NULL, pooled = c("false_alarms_low", "alarms_low"))
)

distribution_panel <- function(metric, family_name) {
  is_pooled <- !is.null(metric$pooled)
  data <- persons[family == family_name, .(
    scenario, person_id,
    value = get(metric$value),
    numerator = if (is_pooled) get(metric$pooled[1]) else NA_real_,
    denominator = if (is_pooled) get(metric$pooled[2]) else NA_real_
  )]
  data[, row := factor(scenario, levels = c("D", "A"))]
  labels <- data[, .(
    summary = if (is_pooled) sum(numerator) / sum(denominator) else stats::median(value, na.rm = TRUE),
    n_persons = sum(is.finite(value))
  ), by = row]
  labels[, text := if (is_pooled) sprintf("%.0f %% (%d)", 100 * summary, n_persons) else sprintf("%.2f", summary)]

  shown <- data[is.finite(value)]
  shown[, value := pmin(pmax(value, metric$limits[1]), metric$limits[2])]
  marked <- shown[person_id %in% example_ids]
  marked[, example := factor(match(person_id, example_ids))]
  x_range <- c(metric$limits[1], metric$limits[2] + 0.5 * diff(metric$limits))

  plot <- ggplot(shown, aes(value, row))
  if (!is.null(metric$reference)) {
    plot <- plot + geom_vline(xintercept = metric$reference, colour = "grey45", linetype = "22", linewidth = 0.3)
  }
  plot +
    geom_point(aes(colour = scenario), size = 0.4, alpha = 0.5,
               position = position_jitter(width = 0, height = 0.17, seed = 5)) +
    geom_boxplot(aes(colour = scenario), fill = NA, outlier.shape = NA, width = 0.55,
                 linewidth = 0.33, orientation = "y") +
    geom_point(data = marked, aes(shape = example), size = 1.2, stroke = 0.45, colour = "black", fill = NA) +
    geom_text(data = labels, aes(x = x_range[2], y = row, label = text), inherit.aes = FALSE,
              hjust = 1, size = pt(font_number), fontface = "bold", family = figure_font) +
    scale_colour_manual(values = scenario_colours(family_name), guide = "none") +
    scale_shape_manual(values = c(`1` = example_shapes[1], `2` = example_shapes[2]), guide = "none") +
    scale_x_continuous(limits = x_range, breaks = metric$breaks,
                       labels = if (is_pooled) function(x) sprintf("%.0f%%", 100 * x) else waiver()) +
    theme_panel(TRUE, FALSE, base_size = font_axis, grid_colour = grid_colour) +
    border +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_line(colour = grid_colour, linetype = "dotted", linewidth = 0.3),
      axis.text.x = element_text(angle = 0, hjust = 0.5, size = font_axis - 0.5),
      axis.text.y = element_text(size = font_axis - 0.5),
      plot.margin = margin(1.5, 4, 1.5, 2)
    )
}

distribution_rows <- lapply(metrics, function(metric) {
  lapply(families, function(family_name) distribution_panel(metric, family_name))
})


# Panel (g). Observations and predictions of two persons ---------------------

metric_line <- function(row, label) {
  sprintf(
    "%s: relative RMSE %.2f, r = %.2f\n   High: hits %d/%d, false alarms %d/%d\n   Low: hits %d/%d, false alarms %d/%d",
    label, row$relative_rmse, row$r,
    row$hits_high, row$n_high_risk, row$false_alarms_high, row$alarms_high,
    row$hits_low, row$n_high_risk, row$false_alarms_low, row$alarms_low
  )
}

person_panel <- function(id, family_name, show_x) {
  series <- examples[person_id == id & family == family_name]
  observed <- unique(series[, .(test_occasion, y_obs)])
  results <- persons[person_id == id & family == family_name]
  subtitle <- paste(metric_line(results[scenario == "A"], "A"),
                    metric_line(results[scenario == "D"], "D"), sep = "\n")
  ggplot() +
    geom_hline(yintercept = series$threshold_high[1], colour = "grey20", linetype = "22", linewidth = 0.4) +
    geom_hline(yintercept = series$threshold_low[1], colour = "grey20", linetype = "dotted", linewidth = 0.55) +
    geom_line(data = observed, aes(test_occasion, y_obs), colour = "grey70", linewidth = 0.25) +
    geom_point(data = observed, aes(test_occasion, y_obs), colour = "grey70", size = 0.3) +
    geom_line(data = series, aes(test_occasion, predicted, colour = scenario, group = scenario), linewidth = 0.3) +
    geom_point(data = series, aes(test_occasion, predicted, colour = scenario), size = 0.3) +
    scale_colour_manual(values = scenario_colours(family_name), guide = "none") +
    scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
    scale_x_continuous(breaks = seq(0, 96, 24), limits = c(0, 97)) +
    labs(subtitle = subtitle, x = if (show_x) "Test occasion" else NULL) +
    theme_panel(TRUE, FALSE, base_size = font_axis, grid_colour = grid_colour) +
    border +
    theme(
      axis.text.x = if (show_x) element_text(angle = 0, hjust = 0.5) else element_blank(),
      axis.title.x = element_text(size = font_axis),
      plot.subtitle = element_text(size = font_text, family = figure_font, lineheight = 1.0, margin = margin(0, 0, 2, 0)),
      plot.margin = margin(1.5, 4, 3, 2)
    )
}

person_rows <- lapply(seq_along(example_ids), function(k) {
  lapply(families, function(family_name) {
    person_panel(example_ids[k], family_name, show_x = k == length(example_ids))
  })
})

person_heading <- function(k) {
  row <- persons[person_id == example_ids[k] & scenario == "D"][1]
  text <- sprintf("Person %d: %d high-risk occasions among %d test occasions", k, row$n_high_risk, row$n)
  cowplot::ggdraw() +
    cowplot::draw_label(text, x = 0.005, hjust = 0, fontface = "bold", size = font_axis + 0.3, fontfamily = figure_font)
}


# Assemble --------------------------------------------------------------------

# Column headings with the best model of each family in A and D
column_heading <- function(family_name) {
  best <- unique(persons[family == family_name, .(scenario, model)])
  model_a <- model_labels[[best[scenario == "A"]$model]]
  model_d <- model_labels[[best[scenario == "D"]$model]]
  models <- if (model_a == model_d) sprintf("A and D: %s", model_a) else sprintf("A: %s, D: %s", model_a, model_d)
  text_panel(sprintf("Best %s model\n%s", family_name, models), font_head, bold = TRUE)
}

width_left <- 0.06
all_panels <- c(unlist(distribution_rows, recursive = FALSE), unlist(person_rows, recursive = FALSE))
aligned <- cowplot::align_plots(plotlist = all_panels, align = "v", axis = "lr")
panel_row <- function(index) {
  cowplot::plot_grid(
    empty_panel, cowplot::plot_grid(plotlist = aligned[index], nrow = 1),
    nrow = 1, rel_widths = c(width_left, figure_width - width_left)
  )
}
section_title <- function(text) text_panel(text, font_title, bold = TRUE, x = 0, hjust = 0)

blocks <- list(cowplot::plot_grid(
  empty_panel, cowplot::plot_grid(plotlist = lapply(families, column_heading), nrow = 1),
  nrow = 1, rel_widths = c(width_left, figure_width - width_left)
))
heights <- 0.34
for (j in seq_along(metrics)) {
  blocks <- c(blocks, list(section_title(metrics[[j]]$title), panel_row(3 * (j - 1) + 1:3)))
  heights <- c(heights, 0.19, 0.5)
}
blocks <- c(blocks, list(section_title("(g) Example persons")))
heights <- c(heights, 0.2)
for (k in seq_along(example_ids)) {
  is_last <- k == length(example_ids)
  blocks <- c(blocks, list(person_heading(k), panel_row(3 * length(metrics) + 3 * (k - 1) + 1:3)))
  heights <- c(heights, 0.22, if (is_last) 1.85 else 1.6)
}

figure <- cowplot::plot_grid(plotlist = blocks, ncol = 1, rel_heights = heights)
save_figure(figure, "Figure5", figure_width, sum(heights))
