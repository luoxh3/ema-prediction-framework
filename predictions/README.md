# Predictions

This folder contains the observed outcome and the predictions of every model, for every person and target occasion in the 13 datasets. It also contains four small tables that describe the models, the training scenarios, the datasets and the persons. All figures and numbers in the article that are based on the 13 datasets can be computed from these files (see `analysis/`).

The observed outcomes come from the original datasets. Their sources, licenses and references are listed in `datasets.csv`. Please cite the original publications and, for the openESM datasets, the openESM database when you use these files (see the README in the root folder).

## Files

| File | Content |
|---|---|
| `analysis1/analysis1_<dataset>.csv` | 13 files. The six training scenarios (A, B, C, D, N1, N2), with predictions for the next occasion. Used for the first and the third question of the article (Figure 3, Figure S1 and Figure 5). |
| `analysis2/analysis2_<dataset>.csv` | 5 files. Scenarios A, C and D at three forecast horizons, and D at three update frequencies. Used for the second question of the article (Figure 4). |
| `models.csv` | One row per model or baseline, with its label in the article, family and learner. |
| `scenarios.csv` | One row per training scenario (Table 2 and Table 4 of the article). |
| `datasets.csv` | One row per dataset, with its source, license and the values of Table 1. |
| `persons.csv` | One row per person and cut point, with the number of training and test targets and the training-period mean and SD of the outcome. |

The dataset labels are those of Table 1 (Bosley, Hawks, Jin, Kuczynski, Kuppens, Li, Liu, Luo, Marian, Naragon-Gainey, Rowland, Wang, Xu).

## Prediction files

### Columns

Each row is one target occasion of one person in one condition and one split. The predictions of all models for this target are in the same row, one column per model. All values are on the original scale of the outcome, and the predictions are rounded to six decimals.

| Column | Meaning |
|---|---|
| `dataset` | Dataset label. |
| `person_id` | Person identifier (see Person identifiers below). |
| `occasion` | Scheduled occasion since the start of the study. Missed prompts keep their place, so the index follows the study schedule. |
| `scenario` | Training scenario, A, B, C, D, N1 or N2. |
| `horizon` | Forecast horizon, `next_occasion`, `next_day` or `three_days`. |
| `update_frequency` | `none` for a frozen model, or `weekly`, `daily`, `every_occasion` for an updated model. |
| `split` | Cut point in percent (same persons) or outer fold (new persons). |
| `y_obs` | Observed outcome at the target occasion. |
| `baseline_train_mean`, `baseline_window_mean`, `baseline_grand_mean` | Prediction of the baseline. Only the baseline of the scenario is filled in. |
| `idio_rf` ... `ml_bart` | Predictions of the 13 models that enter the comparisons of the article. |
| `idio_lm`, `idio_gam` | Predictions of the idiographic linear and additive models, which are not part of the comparisons. These columns exist only in the datasets in which the models were fitted. |

The first seven columns identify a row. The files contain prediction targets only, that is, occasions at which the outcome was observed and all features could be computed. They contain no timestamps, dates or demographic variables.

### The six training scenarios (`analysis1/`)

| Scenario | Validation | `split` | Rows per target occasion |
|---|---|---|---|
| A, C | Repeated holdout. The model is trained on the targets up to a cut point and predicts all later targets without being refitted. | Cut point, 60, 65, 70, 75 or 80 (percent of the scheduled occasions) | Up to five, one per cut point before the occasion |
| B, D | Rolling forward with an expanding window. From the 60% cut point on, the model is refitted after every occasion and predicts the next one. | 60 | One |
| N1, N2 | Person-blocked five-fold cross-validation. All targets of the test persons are predicted. | Outer fold, 1 to 5 | One |

- In A and C, the rows with `split == 60` give exactly one prediction for every test occasion. The other cut points give predictions of the same occasions from models trained on more data.
- In B and D there is one chain of predictions per person. The article scores this chain on the same five test windows as A and C, that is, on the occasions after each of the five cut points. The cut points in occasions are in `persons.csv` (`cut_occasion`).
- In N1 and N2, every target of every person appears once, so the number of rows per scenario equals the number of usable targets in Table 1.

### Forecast horizons and update frequencies (`analysis2/`)

These files cover the five datasets with at least one prompt per day over three weeks or more (`in_analysis2` in `datasets.csv`).

- A and C are frozen at the 60% cut point. D is updated weekly, daily or at every occasion, from the 60% cut point on. All rows have `split == 60`.
- The next day and three days later are m and 3m occasions ahead, where m is the number of prompts per day (`next_day_occasions` and `three_days_occasions` in `datasets.csv`). Weekly and daily updating mean a refit every 7m and m occasions.
- The article evaluates all conditions of a dataset on the same occasions, namely those from the 60% cut point plus the three-day horizon onward (`occasion >= cut_occasion + three_days_occasions`). The files also contain the earlier targets of the shorter horizons.
- `baseline_train_mean` is the person's mean of the observed outcome up to the 60% cut point. In Figure 4, the RMSE of the best model is divided by the RMSE of this baseline, which is the same in all conditions.
- Kuczynski has one prompt per day. The next day is then the next occasion, and daily updating is updating at every occasion. These conditions were run once and appear once in the file.
- A and C at the next occasion are in both sets of files and were fitted separately for each. The linear models and nearly all additive models give the same predictions in both. The tree ensembles differ slightly, because they were tuned and seeded separately, and so does GAMM in scenario A of Marian. D with updating at every occasion and the next occasion is the same chain in both.

### Models and baselines

`models.csv` lists all model and baseline columns with their labels in the article.

- Idiographic models need data of the person, so their columns are empty for new persons (N1 and N2).
- Idio BART could not be fitted for some persons with few training targets. Its predictions are missing for these persons and occasions.
- `idio_lm` and `idio_gam` were fitted in scenarios A and C only, and only where the median person had more training targets than the model has coefficients. This was the case in five datasets for the linear model and in Rowland for the additive model. They are marked with `in_manuscript_comparison == FALSE` and do not enter any figure or number in the article.

Each scenario has one baseline.

| Scenario | Baseline | Column |
|---|---|---|
| A | Person's mean of the observed outcome up to the cut point | `baseline_train_mean` |
| B, C, D, N2 | Mean of the person's outcome over the K occasions before the target occasion (window mean) | `baseline_window_mean` |
| N1 | Mean of the outcome over the training persons of the fold (grand mean) | `baseline_grand_mean` |

The window length K of each dataset is in `datasets.csv`.

## Datasets and persons

### `datasets.csv`

Most columns repeat the values of Table 1 or give the source of the data. The following columns are used with the prediction files.

| Column | Meaning |
|---|---|
| `scale_min`, `scale_max` | Response scale of the outcome. For the PHQ-2 and PHQ-9, the outcome is the mean of the items on their response scale. |
| `window_length_K` | Window length K in occasions. |
| `in_analysis2` | Whether the dataset has a file in `analysis2/`. |
| `next_day_occasions`, `three_days_occasions` | Number of occasions that the next day and three days later are ahead. |
| `idio_lm_fitted`, `idio_gam_fitted` | Whether the idiographic linear and additive models were fitted. |

### `persons.csv`

The file has one row per person and cut point.

| Column | Meaning |
|---|---|
| `split`, `cut_occasion` | Cut point in percent and as an occasion. Targets up to this occasion are training targets. |
| `n_train_targets`, `n_test_targets` | Number of prediction targets up to and after the cut point. |
| `n_train_observed` | Number of occasions with an observed outcome up to the cut point. |
| `train_mean`, `train_sd` | Mean and SD of the observed outcome up to the cut point. |
| `fold` | Outer fold in which the person is a test person in N1 and N2. |

`train_mean` and `train_sd` use all occasions with an observed outcome up to the cut point, including the first K occasions, which cannot be prediction targets. The thresholds of the within-person evaluation (Figure 5) are `train_mean + train_sd` and `train_mean + 0.5 * train_sd` at `split == 60`.

### Person identifiers

- For the eight datasets from openESM, `person_id` is the identifier in the openESM data, so the predictions can be linked to the original data.
- For the five datasets that are not publicly available (Jin, Li, Liu, Luo, Xu), persons were renumbered from 1 to N.
- Within each file, persons appear in a fixed order. The bootstrap in `analysis/` draws persons in this order, so please do not reorder the persons if you want to reproduce the intervals exactly.

## From the predictions to the metrics

- **RMSE at the sample level.** For each test window (or fold), the RMSE is computed over all persons and occasions together. The five values are then averaged.
- **RMSE at the person level.** The RMSE is computed per person in each test window with at least five test occasions of that person and averaged over these windows.
- **Relative RMSE.** The RMSE of a model divided by the RMSE of the best of the 13 models (10 for new persons) in the same dataset and scenario. At the person level, it is divided by the RMSE of the best model for the same person.
- **Mixed-effects advantage.** The RMSE of the best non-mixed model (or the baseline) divided by the RMSE of the best mixed-effects model, minus 1.

The scripts in `analysis/` implement these steps.
