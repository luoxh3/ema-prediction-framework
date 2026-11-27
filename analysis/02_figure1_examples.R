# Figure 1 (evaluation part). A simulated series and three predictions that
# meet the three aspects of the evaluation to different degrees
#
# Generates the observed series and the three predictions shown in the lower
# part of Figure 1, and the metrics given in the figure note. The layout of
# Figure 1 itself was drawn by hand around these panels.
# Run from the root folder of the repository.
#
# Input:  none
# Output: analysis/figures/Figure1_examples.png
#         analysis/metrics/figure1_examples.csv

source("R/metrics.R")
source("R/plotting.R")

n_occasions <- 80
person_mean <- 30
person_sd <- 9
threshold <- person_mean + person_sd


# Observed series ---------------------------------------------------------------

# The person's level has a low and a high stretch, and there are three brief
# high points. Occasion-to-occasion noise is added on top.
level <- rep(person_mean, n_occasions)
level[15:28] <- 20
level[29:44] <- 46
spikes <- numeric(n_occasions)
spikes[13:14] <- c(15, 20)
spikes[57:58] <- c(13, 17)
spikes[65:66] <- c(26, 33)
noise_sd <- rep(3, n_occasions)
noise_sd[15:28] <- 2.5
noise_sd[29:44] <- 3.5
noise_sd[spikes > 0] <- 1.5

set.seed(21)
observed <- level + spikes + stats::rnorm(n_occasions, 0, noise_sd)


# Three predictions ---------------------------------------------------------------

# Prediction error that changes gradually from occasion to occasion, with a
# standard deviation of 1
ar_noise <- function(phi) {
  noise <- as.numeric(stats::arima.sim(list(ar = phi), n_occasions))
  (noise - mean(noise)) / stats::sd(noise)
}

level_shift <- mean(observed) - person_mean
previous <- c(person_mean, observed[-n_occasions])
window_mean <- sapply(seq_len(n_occasions), function(t) {
  mean(c(rep(person_mean, 5), observed)[t:(t + 4)])
})

# 1. Stays close to the person's level, with a weak trace of the two stretches
set.seed(50)
prediction_1 <- person_mean + 0.5 * level_shift + 0.20 * (level - person_mean) +
  2.5 * ar_noise(0.5)

# 2. Built from the last five observations, so it follows the stretches late
#    and at about half their size
set.seed(14)
prediction_2 <- person_mean + 0.5 * level_shift + 0.55 * (window_mean - person_mean) +
  0.10 * (previous - window_mean) + 2.0 * ar_noise(0.5)

# 3. Follows the stretches and the brief high points on time
set.seed(277)
prediction_3 <- person_mean + 0.5 * level_shift + 0.70 * (level - person_mean) +
  0.70 * spikes + 3.5 * ar_noise(0.5)

predictions <- list(prediction_1, prediction_2, prediction_3)
aspects <- c(
  "Improves on a simple baseline",
  "Follows the pattern of change",
  "Reaches the amplitude of change"
)


# Metrics of the figure note -------------------------------------------------

results <- rbindlist(lapply(seq_along(predictions), function(i) {
  result <- evaluate_within_person(
    observed, predictions[[i]],
    baseline = rep(person_mean, n_occasions),
    threshold_high = threshold,
    threshold_low = person_mean + 0.5 * person_sd
  )
  data.table(
    prediction = i, aspect = aspects[i],
    relative_rmse = result$relative_rmse, r = result$r,
    n_above_threshold = result$n_high_risk,
    hits = result$hits_high, alarms = result$alarms_high,
    false_alarms = result$alarms_high - result$hits_high
  )
}))
dir.create("analysis/metrics", recursive = TRUE, showWarnings = FALSE)
fwrite(results, "analysis/metrics/figure1_examples.csv")
print(results)


# Figure -----------------------------------------------------------------------

# Circles mark the occasions above the threshold. They are filled when the
# prediction is also above the threshold.
example_panel <- function(i) {
  data <- data.table(
    occasion = seq_len(n_occasions), observed = observed, predicted = predictions[[i]]
  )
  data[, above := observed > threshold]
  data[, hit := above & predicted > threshold]
  result <- results[prediction == i]
  subtitle <- sprintf(
    "Relative RMSE = %.2f,  r = %.2f\nHits %d/%d,  false alarms %d/%d",
    result$relative_rmse, result$r, result$hits, result$n_above_threshold,
    result$false_alarms, result$alarms
  )
  ggplot(data, aes(occasion)) +
    geom_hline(yintercept = person_mean, colour = "grey72", linetype = "22", linewidth = 0.25) +
    geom_hline(yintercept = threshold, colour = "grey40", linetype = "22", linewidth = 0.25) +
    geom_line(aes(y = predicted), colour = "#D55E00", linewidth = 0.25) +
    geom_point(aes(y = predicted), colour = "#D55E00", size = 0.3) +
    geom_line(aes(y = observed), colour = "grey35", linewidth = 0.25) +
    geom_point(data = data[above == FALSE], aes(y = observed), colour = "grey35", size = 0.3) +
    geom_point(data = data[above & !hit], aes(y = observed), shape = 21, size = 0.9,
               stroke = 0.3, colour = "grey35", fill = "white") +
    geom_point(data = data[above & hit], aes(y = observed), shape = 16, size = 0.9, colour = "grey35") +
    scale_y_continuous(limits = c(14.5, 66.5), expand = c(0, 0)) +
    scale_x_continuous(breaks = seq(0, 80, 20)) +
    labs(title = aspects[i], subtitle = subtitle, x = "Occasion",
         y = if (i == 1) "Outcome" else NULL) +
    theme_panel(TRUE, i == 1, base_size = 7, grid_colour = NA) +
    theme(
      axis.text.x = element_text(angle = 0, hjust = 0.5),
      axis.title.x = element_text(size = 7),
      plot.title = element_text(size = 7, face = "bold", hjust = 0, family = figure_font),
      plot.subtitle = element_text(size = 5.8, hjust = 0, family = figure_font, lineheight = 1.05)
    )
}

figure <- cowplot::plot_grid(plotlist = lapply(1:3, example_panel), nrow = 1,
                             align = "h", axis = "tb", rel_widths = c(1.08, 1, 1))
save_figure(figure, "Figure1_examples", figure_width, 2.4)
