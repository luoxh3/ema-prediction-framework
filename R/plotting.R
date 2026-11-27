# Shared elements of the figures
#
# Colours, labels, the panel theme, small text and table panels, and the layout
# of the six training scenarios that Figure 3 and Figure S1 have in common.

library(data.table)
library(ggplot2)
library(cowplot)
library(gridExtra)
library(grid)
library(gtable)

figure_font <- "Arial"
figure_width <- 7.2

# Text is measured on the agg device of the ragg package. It finds the system
# fonts and needs no display, so the scripts also run on a server.
cowplot::set_null_device("agg")

family_levels <- c("idiographic", "mixed-effects", "nomothetic", "baseline")
family_colours <- c(
  idiographic = "#E69F00", `mixed-effects` = "#009E73",
  nomothetic = "#0072B2", baseline = "grey50"
)

# Order of the models on the x axis of the figures
model_order <- c(
  "idio_rf", "idio_gtb", "idio_bart",
  "lmm", "gamm", "merf", "boostmert", "ml_bart",
  "nomo_lm", "nomo_gam", "nomo_rf", "nomo_gtb", "nomo_bart"
)
model_labels <- c(
  idio_rf = "Idio RF", idio_gtb = "Idio GTB", idio_bart = "Idio BART",
  lmm = "LMM", gamm = "GAMM", merf = "MERF", boostmert = "BoostMERT", ml_bart = "ML-BART",
  nomo_lm = "Nomo LM", nomo_gam = "Nomo GAM", nomo_rf = "Nomo RF",
  nomo_gtb = "Nomo GTB", nomo_bart = "Nomo BART"
)
baseline_labels <- c(
  baseline_train_mean = "Training mean",
  baseline_window_mean = "Window mean",
  baseline_grand_mean = "Grand mean"
)
scenario_titles <- c(
  A = "Model frozen, outcome history not included",
  B = "Model updated, outcome history not included",
  C = "Model frozen, outcome history included",
  D = "Model updated, outcome history included",
  N1 = "Model frozen, outcome history not included",
  N2 = "Model frozen, outcome history included"
)


# Font size in points to the size unit of ggplot2 text layers
#
# Arguments
#   points  Font size in points.
#
# Returns
#   The size in millimetres.
pt <- function(points) {
  points / ggplot2::.pt
}


# Models shown in a scenario
#
# Arguments
#   scenario  Scenario label.
#
# Returns
#   Character vector with the model columns in figure order. Idiographic
#   models are left out for new persons.
models_in_scenario <- function(scenario) {
  if (scenario %in% c("N1", "N2")) {
    model_order[!grepl("^idio_", model_order)]
  } else {
    model_order
  }
}


# Theme of the data panels
#
# Arguments
#   show_x       Show the labels and ticks of the x axis.
#   y_title      Show the title of the y axis.
#   base_size    Font size in points.
#   grid_colour  Colour of the dotted horizontal grid lines.
#
# Returns
#   A ggplot2 theme.
theme_panel <- function(show_x = TRUE, y_title = TRUE, base_size = 6.5,
                        grid_colour = "grey88") {
  theme_bw(base_size = base_size, base_family = figure_font) +
    theme(
      panel.border = element_rect(colour = "grey30", fill = NA, linewidth = 0.35),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = grid_colour, linetype = "dotted", linewidth = 0.3),
      legend.position = "none",
      axis.title.x = element_blank(),
      axis.title.y = if (y_title) element_text(size = base_size) else element_blank(),
      axis.text.y = element_text(size = base_size),
      axis.ticks = element_line(linewidth = 0.3),
      axis.text.x = if (show_x) {
        element_text(angle = 45, hjust = 1, vjust = 1, size = base_size)
      } else {
        element_blank()
      },
      axis.ticks.x = if (show_x) element_line(linewidth = 0.3) else element_blank(),
      plot.background = element_rect(fill = NA, colour = NA),
      plot.margin = margin(3, 5, 2, 3)
    )
}


# A line of text as a panel
#
# Arguments
#   text   The text.
#   size   Font size in points.
#   angle  Rotation in degrees.
#   bold   Bold face.
#   x      Horizontal position between 0 and 1.
#   hjust  Horizontal justification.
#
# Returns
#   A cowplot drawing that can be placed in plot_grid().
text_panel <- function(text, size = 7, angle = 0, bold = FALSE, x = 0.5, hjust = 0.5) {
  cowplot::ggdraw() +
    cowplot::draw_label(
      text, x = x, hjust = hjust, fontface = if (bold) "bold" else "plain",
      size = size, angle = angle, fontfamily = figure_font
    )
}

empty_panel <- cowplot::ggdraw()


# Legend with the model families
#
# Arguments
#   size  Font size in points.
#
# Returns
#   The legend as a grob.
family_legend <- function(size = 6.5) {
  keys <- data.frame(x = 1, y = 1, family = factor(family_levels, levels = family_levels))
  legend_plot <- ggplot(keys, aes(x, y, fill = family)) +
    geom_point(shape = 22, size = 2.4, colour = "grey25", stroke = 0.3) +
    scale_fill_manual(
      values = family_colours,
      labels = c("Idiographic", "Mixed-effects", "Nomothetic", "Baseline")
    ) +
    theme_void(base_family = figure_font) +
    theme(
      legend.position = "bottom", legend.title = element_blank(),
      legend.text = element_text(size = size, family = figure_font),
      legend.key.spacing.x = unit(8, "pt")
    )
  cowplot::get_plot_component(legend_plot, "guide-box-bottom")
}


# A small table as a panel
#
# Used for the comparison tables above the panels of Figure 3 and Figure S1.
#
# Arguments
#   table   Data frame with the table. The column names are the header.
#   widths  Relative widths of the columns.
#   size    Font size in points.
#
# Returns
#   A cowplot drawing. The attribute "height" gives its height in inches.
table_panel <- function(table, widths, size = 5.5) {
  n_rows <- nrow(table)
  n_other <- ncol(table) - 1
  table_theme <- gridExtra::ttheme_minimal(
    base_size = size, base_family = figure_font,
    padding = grid::unit(c(1.0, 1.15), "mm"),
    core = list(fg_params = list(
      hjust = c(rep(0, n_rows), rep(0.5, n_rows * n_other)),
      x = c(rep(0.01, n_rows), rep(0.5, n_rows * n_other))
    )),
    colhead = list(fg_params = list(
      fontface = "plain", hjust = c(0, rep(0.5, n_other)), x = c(0.01, rep(0.5, n_other))
    ))
  )
  grob <- gridExtra::tableGrob(table, rows = NULL, theme = table_theme)
  grob$widths <- grid::unit(widths / sum(widths), "npc")
  rule <- function() {
    grid::segmentsGrob(x0 = 0, x1 = 1, y0 = 0, y1 = 0, gp = grid::gpar(lwd = 0.6, col = "grey30"))
  }
  grob <- gtable::gtable_add_grob(grob, rule(), t = 1, l = 1, r = ncol(grob))
  grob <- gtable::gtable_add_grob(grob, rule(), t = nrow(grob), l = 1, r = ncol(grob))

  measure_file <- tempfile(fileext = ".png")
  ragg::agg_png(measure_file, width = 7, height = 7, units = "in", res = 300)
  height <- grid::convertHeight(sum(grob$heights), "in", valueOnly = TRUE)
  grDevices::dev.off()
  unlink(measure_file)

  grob$vp <- grid::viewport(y = 0, height = grid::unit(height, "in"), just = "bottom")
  panel <- cowplot::ggdraw() + cowplot::draw_grob(grob, x = 0, y = 0, width = 1, height = 1)
  attr(panel, "height") <- height
  panel
}


# One scenario of Figure 3 or Figure S1
#
# Stacks the title of the scenario, the comparison table and the data panel.
#
# Arguments
#   scenario  Scenario label.
#   table     Output of table_panel().
#   panel     ggplot with the data panel.
#   show_x    Whether the panel shows its x axis (the lower panels do).
#
# Returns
#   A cowplot drawing. The attribute "height" gives its height in inches.
scenario_cell <- function(scenario, table, panel, show_x) {
  title_height <- 0.13
  panel_height <- if (show_x) 2.00 else 1.65
  table_height <- attr(table, "height") + 0.02
  title <- cowplot::ggdraw() +
    cowplot::draw_label(
      paste0(scenario, ": ", scenario_titles[[scenario]]),
      x = 0.5, y = 0.35, hjust = 0.5, vjust = 0.5,
      fontface = "bold", size = 6.5, fontfamily = figure_font
    )
  cell <- cowplot::plot_grid(
    title, table, panel + theme(plot.margin = margin(1, 5, 2, 3)),
    ncol = 1, align = "v", axis = "lr",
    rel_heights = c(title_height, table_height, panel_height)
  )
  attr(cell, "height") <- title_height + table_height + panel_height
  cell
}


# Layout of the six training scenarios
#
# Places A, B, C and D in a two by two block for the same persons and N1 and
# N2 below it for new persons, with dashed lines between the scenarios.
#
# Arguments
#   cells  Named list with the six outputs of scenario_cell().
#
# Returns
#   List with the figure and its width and height in inches.
assemble_scenarios <- function(cells) {
  gap_x <- 0.18
  gap_y <- 0.26
  cell_width <- (figure_width - gap_x) / 2
  widths <- c(cell_width, gap_x, cell_width)
  x_line <- (cell_width + gap_x / 2) / (2 * cell_width + gap_x)
  height_top <- attr(cells$A, "height")
  height_bottom <- attr(cells$C, "height")
  height_new <- attr(cells$N1, "height")
  dashed <- function(x, y) {
    cowplot::draw_line(x = x, y = y, linetype = "22", colour = "grey60", linewidth = 0.25)
  }

  row_top <- cowplot::plot_grid(cells$A, empty_panel, cells$B, nrow = 1, rel_widths = widths)
  row_bottom <- cowplot::plot_grid(cells$C, empty_panel, cells$D, nrow = 1, rel_widths = widths)
  block <- cowplot::plot_grid(
    row_top, empty_panel, row_bottom, ncol = 1,
    rel_heights = c(height_top, gap_y, height_bottom)
  )
  y_line <- (height_bottom + gap_y / 2) / (height_top + gap_y + height_bottom)
  block <- cowplot::ggdraw(block) +
    dashed(c(x_line, x_line), c(0, 1)) +
    dashed(c(0, 1), c(y_line, y_line))

  row_new <- cowplot::plot_grid(cells$N1, empty_panel, cells$N2, nrow = 1, rel_widths = widths)
  row_new <- cowplot::ggdraw(row_new) + dashed(c(x_line, x_line), c(0, 1))

  title_same <- text_panel("(a) Prediction for the same persons", 8, bold = TRUE, x = 0, hjust = 0)
  title_new <- text_panel("(b) Prediction for new persons", 8, bold = TRUE, x = 0, hjust = 0)
  heights <- c(0.24, height_top + gap_y + height_bottom, 0.10, 0.24, height_new, 0.22)
  figure <- cowplot::plot_grid(
    title_same, block, empty_panel, title_new, row_new, family_legend(),
    ncol = 1, rel_heights = heights
  )
  list(figure = figure, width = figure_width, height = sum(heights))
}


# Save a figure as PNG
#
# Arguments
#   figure  The figure.
#   name    File name without extension, written to analysis/figures/.
#   width   Width in inches.
#   height  Height in inches.
#
# Returns
#   Nothing. Writes the file.
save_figure <- function(figure, name, width, height) {
  dir.create("analysis/figures", recursive = TRUE, showWarnings = FALSE)
  file <- file.path("analysis/figures", paste0(name, ".png"))
  ggsave(file, figure, width = width, height = height, dpi = 300,
         device = ragg::agg_png, bg = "white")
}
