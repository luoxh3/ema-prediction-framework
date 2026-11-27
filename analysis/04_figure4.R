# Figure 4. Accuracy of the best model and the mixed-effects advantage in
# scenarios A, C and D across forecast horizons and update frequencies
#
# Run from the root folder of the repository, after 01_compute_metrics.R.
#
# Input:  analysis/metrics/horizon_cells.csv
# Output: analysis/figures/Figure4.png

source("R/plotting.R")

cells <- fread("analysis/metrics/horizon_cells.csv")

# The five panels of each row. The panel titles have three lines, the scenario
# letter, the time level and the predictor level.
panels <- data.table(
  scenario = c("A", "C", "D", "D", "D"),
  update_frequency = c("none", "none", "weekly", "daily", "every_occasion"),
  letter = c("bold(A)", "bold(C)", "bold(D[w])", "bold(D[d])", "bold(D)"),
  time = c("Model frozen", "Model frozen", "Updated weekly", "Updated daily", "Updated each occasion"),
  history = c("no outcome history", "outcome history", "outcome history", "outcome history", "outcome history")
)
horizon_labels <- c(next_occasion = "Next", next_day = "1 day", three_days = "3 days")

data <- merge(cells, panels, by = c("scenario", "update_frequency"))
data[, x := match(horizon, names(horizon_labels))]
data[, letter := factor(letter, levels = panels$letter)]
data[, time := factor(time, levels = unique(panels$time))]
data[, history := factor(history, levels = unique(panels$history))]
data[, best_family := factor(best_family, levels = c("mixed-effects", "nomothetic", "idiographic"))]
stopifnot(data[, .N, by = .(letter, x)][, all(N == 5)])

font_axis <- 7
font_strip <- 6.5
font_median <- 5.5
font_title <- 7.5
green <- family_colours[["mixed-effects"]]


# One row of five panels. Each point is a dataset, the bar is the median over
# the five datasets.
#
# Arguments
#   value        Column of data to draw.
#   limits       Limits of the y axis.
#   breaks       Breaks of the y axis.
#   reference    Position of the dashed reference line.
#   format       Format of the median labels.
#   by_family    Colour the points by the family of the best model.
#   bar_colour   Colour of the median bar.
#   show_strips  Show the panel titles.
#
# Returns
#   A ggplot.
horizon_row <- function(value, limits, breaks, reference, format, by_family,
                        bar_colour, show_strips) {
  rows <- copy(data)
  rows[, value := get(value)]
  medians <- rows[, .(median = stats::median(value)), by = .(letter, time, history, x)]
  jitter <- position_jitter(width = 0.12, height = 0, seed = 1)

  plot <- ggplot(rows, aes(x, value)) +
    geom_hline(yintercept = reference, colour = "grey50", linewidth = 0.3, linetype = "22") +
    geom_segment(data = medians, aes(x = x - 0.3, xend = x + 0.3, y = median, yend = median),
                 colour = bar_colour, linewidth = 0.5)
  plot <- if (by_family) {
    plot + geom_point(aes(colour = best_family), position = jitter, size = 1.05, alpha = 0.6) +
      scale_colour_manual(values = family_colours, drop = FALSE)
  } else {
    plot + geom_point(position = jitter, size = 1.05, alpha = 0.6, colour = green)
  }
  plot +
    geom_text(data = medians, aes(y = median, label = sprintf(format, median)),
              colour = "black", vjust = -0.75, size = pt(font_median),
              fontface = "bold", family = figure_font) +
    facet_grid(. ~ letter + time + history,
               labeller = labeller(letter = label_parsed, time = label_value, history = label_value)) +
    scale_x_continuous(breaks = 1:3, labels = unname(horizon_labels),
                       limits = c(0.45, 3.55), expand = expansion(0)) +
    scale_y_continuous(breaks = breaks) +
    coord_cartesian(ylim = limits) +
    theme_panel(TRUE, FALSE, base_size = font_axis) +
    theme(
      axis.text.x = element_text(angle = 0, hjust = 0.5, vjust = 1, size = font_axis),
      axis.text.y = element_text(size = font_axis),
      strip.background = element_blank(),
      strip.text = if (show_strips) {
        element_text(size = font_strip, face = "bold", margin = margin(0.1, 0, 0.1, 0), family = figure_font)
      } else {
        element_blank()
      },
      panel.spacing.x = grid::unit(0.09, "in"),
      plot.margin = margin(2, 4, 2, 2),
      legend.position = "none"
    )
}

row_accuracy <- horizon_row(
  "best_relative_to_train_mean", limits = c(0.735, 1.005), breaks = seq(0.75, 1.00, 0.05),
  reference = 1, format = "%.3f", by_family = TRUE,
  bar_colour = grDevices::adjustcolor("grey60", alpha.f = 0.45), show_strips = TRUE
)
row_advantage <- horizon_row(
  "advantage_pct", limits = c(-3, 16), breaks = seq(0, 15, 5),
  reference = 0, format = "%+.1f", by_family = FALSE,
  bar_colour = grDevices::adjustcolor(green, alpha.f = 0.55), show_strips = FALSE
)


# Legend with the number of cells in which each family has the best model
family_counts <- table(data$best_family)
legend_data <- data.frame(x = 1, y = 1, family = factor(names(family_counts), levels = names(family_counts)))
legend_plot <- ggplot(legend_data, aes(x, y, colour = family)) +
  geom_point(size = 1.3) +
  scale_colour_manual(
    values = family_colours, name = "Family of the best model (cells):",
    labels = sprintf("%s (%d/%d)", c("Mixed-effects", "Nomothetic", "Idiographic"),
                     as.integer(family_counts), nrow(data))
  ) +
  theme_void(base_family = figure_font) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = font_axis, family = figure_font, margin = margin(r = 6)),
    legend.text = element_text(size = font_axis, family = figure_font, margin = margin(l = 1.5, r = 0)),
    legend.key.width = unit(7, "pt"), legend.key.spacing.x = unit(16, "pt")
  )
legend <- cowplot::get_plot_component(legend_plot, "guide-box-bottom")


# The titles of the y axes get their own column, so that the two rows line up
aligned <- cowplot::align_plots(row_accuracy, row_advantage, align = "v", axis = "lr")
width_y_title <- 0.22
with_y_title <- function(panel, label) {
  cowplot::plot_grid(
    text_panel(label, font_axis, angle = 90, x = 0.45), panel,
    nrow = 1, rel_widths = c(width_y_title, figure_width - width_y_title)
  )
}
heights <- c(0.22, 2.15, 0.18, 0.04, 0.22, 1.7)
figure <- cowplot::plot_grid(
  text_panel("(a) Accuracy of the best model relative to the training-mean baseline",
             font_title, bold = TRUE, x = 0, hjust = 0),
  with_y_title(aligned[[1]], "RMSE relative to the training mean"),
  legend,
  empty_panel,
  text_panel("(b) Advantage of the best mixed-effects model over the best non-mixed model",
             font_title, bold = TRUE, x = 0, hjust = 0),
  with_y_title(aligned[[2]], "Mixed-effects advantage (%)"),
  ncol = 1, rel_heights = heights
)

save_figure(figure, "Figure4", figure_width, sum(heights))
