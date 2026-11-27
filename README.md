# A decision framework for prediction modeling with EMA data: data and code

This repository contains the data and code for the article

> Luo, X., Siepe, B. S., Liu, Y., Li, J., Jin, Z., Xu, Q., Lin, D., Hu, Y., Liu, H., Wang, S. B., & Bringmann, L. F. (2026). More than choosing a model: A decision framework for prediction modeling with ecological momentary assessment data [Manuscript in preparation].

The article describes the decisions involved in training and evaluating prediction models with ecological momentary assessment (EMA) data. It then examines how these decisions affect the predictions, using 13 EMA datasets (2,283 persons and 107,086 momentary assessments) and 15 prediction models from three model families (idiographic, nomothetic and mixed-effects models).

Contact: Xiaohui Luo (luoxh333@gmail.com)

## Contents

| Folder | Content |
|---|---|
| `predictions/` | The observed outcome and the predictions of every model for every person and target occasion in the 13 datasets, in all training scenarios, forecast horizons and update frequencies of the article. Four small tables describe the models, scenarios, datasets and persons. |
| `analysis/` | Scripts that compute all metrics from the predictions, draw Figures 3, 4 and 5 and Figure S1, and print the numbers reported in the Results section. The folder also contains their output. |
| `tutorial/` | A worked example with one public dataset (Rowland) that goes from the raw data to the evaluation of the predictions. It shows how each decision of the framework is implemented and how the functions can be used with other data. |
| `R/` | The functions shared by the scripts and the tutorial. They contain the modeling pipeline that produced the predictions. |

```
README.md
LICENSE
ema-prediction-framework.Rproj
renv.lock                      versions of the R packages
predictions/
  README.md                    codebook
  analysis1/                   13 files, the six training scenarios
  analysis2/                   5 files, forecast horizons and update frequencies
  models.csv, scenarios.csv, datasets.csv, persons.csv
analysis/
  01_compute_metrics.R         all metrics, written to analysis/metrics/
  02_figure1_examples.R        simulated example in Figure 1
  03_figure3.R ... 06_figureS1.R
  07_reported_numbers.R        numbers reported in the text
  metrics/                     output of the scripts
  figures/                     output of the scripts (PNG)
tutorial/
  ema_prediction_tutorial.Rmd
  ema_prediction_tutorial.html
R/
  prepare_data.R               study schedule, person screening, missing values, targets
  features.R                   window length, window features, forecast horizons
  models.R                     the prediction models, tuning grids, fitting functions
  boostmert.R                  mixed-effects gradient tree boosting (Salditt et al., 2023)
  tuning.R                     tuning on a validation block and with inner folds
  validation.R                 seeds, cut points, folds, the three validation approaches
  baselines.R                  baselines of the training scenarios
  metrics.R                    RMSE, relative RMSE, mixed-effects advantage, within-person metrics
  plotting.R                   shared elements of the figures
```

## Data

The repository provides the observed outcome and the predictions for every person and target occasion of all 13 datasets. It does not contain the raw data. The raw data of the eight public datasets are available from the openESM database (https://openesmdata.org). The raw data of the five datasets from China are available from the corresponding author on reasonable request.

| Dataset | Source | Raw data |
|---|---|---|
| Bosley | Bosley et al. (2020) | openESM 0036 |
| Hawks | Hawks et al. (2023) | openESM 0003 |
| Jin | Unpublished data (Z. Jin) | On request |
| Kuczynski | Kuczynski et al. (2022) | openESM 0039 |
| Kuppens | Kuppens et al. (2012) | openESM 0011 |
| Li | Li et al. (2026) | On request |
| Liu | Unpublished data (Y. Liu) | On request |
| Luo | Luo et al. (2025) | On request |
| Marian | Marian et al. (2023) | openESM 0052 |
| Naragon-Gainey | Naragon-Gainey et al. (2023) | openESM 0058 |
| Rowland | Rowland and Wenzel (2020) | openESM 0006 |
| Wang | Wang et al. (2016) | openESM 0005 |
| Xu | Unpublished data (Q. Xu) | On request |

The full references, the versions of the openESM datasets, their licenses and the values of Table 1 are in `predictions/datasets.csv`.

Each row of a prediction file is one target occasion of one person in one condition, with the observed outcome, the baseline and the predictions of all models side by side. The files in `predictions/analysis1/` cover the six training scenarios (A, B, C, D, N1 and N2) with predictions for the next occasion. The files in `predictions/analysis2/` cover scenarios A, C and D at three forecast horizons and three update frequencies in five datasets. The codebook `predictions/README.md` describes every file and column and explains how the metrics of the article are computed from them.

## Usage

### Software

The analyses were run in R 4.5.1. The file `renv.lock` records the versions of all packages. With the `renv` package, `renv::restore()` installs these versions. The packages can also be installed directly.

```r
# Metrics and figures
install.packages(c("data.table", "ggplot2", "cowplot", "gridExtra", "gtable", "ragg"))

# Tutorial and modeling functions
install.packages(c("randomForest", "xgboost", "dbarts", "lme4", "mgcv", "stan4bart",
                   "rpart", "openesm", "knitr", "rmarkdown"))
install.packages(
  "https://cran.r-project.org/src/contrib/Archive/LongituRF/LongituRF_0.9.tar.gz",
  repos = NULL, type = "source"
)
```

The figures use the font Arial.

### Metrics and figures

All figures and reported numbers that are based on the 13 datasets can be reproduced from the prediction files. Run the scripts in `analysis/` in their order from the root folder of the repository, for example

```
Rscript analysis/01_compute_metrics.R
Rscript analysis/03_figure3.R
```

`01_compute_metrics.R` takes one to three minutes, and the other scripts take a few seconds each.

| Element of the article | Script or file |
|---|---|
| Table 1 | `predictions/datasets.csv` |
| Table 2 | `predictions/scenarios.csv` |
| Figure 1, simulated example in the evaluation part | `analysis/02_figure1_examples.R` |
| Figure 3 | `analysis/03_figure3.R` |
| Figure 4 | `analysis/04_figure4.R` |
| Figure 5 | `analysis/05_figure5.R` |
| Figure S1 | `analysis/06_figureS1.R` |
| Numbers in the Results section | `analysis/07_reported_numbers.R` |

The remaining parts of Figure 1 and Figure 2 are conceptual drawings.

### Tutorial

The tutorial demonstrates the modeling pipeline with the Rowland dataset, from the raw data to the predictions and their evaluation. Open `tutorial/ema_prediction_tutorial.html` in a browser to read it. To render it again, run

```r
rmarkdown::render("tutorial/ema_prediction_tutorial.Rmd")
```

Rendering fits seven models in three training scenarios and takes about five hours on one core. The tutorial describes how to change the models that are fitted and how to use several cores. While rendering, the results of the long steps are saved on your computer in a new folder `tutorial/cache/`, so that a second rendering is fast.

## Citation and license

Please cite the article given at the top of this page when you use the code or the predictions.

The observed outcomes in the prediction files come from the original datasets. When you use the prediction files, please also cite the source publication of each dataset you use (`predictions/datasets.csv` lists the references). For the eight openESM datasets, please also cite the openESM database and report the versions of the data and metadata, which are listed in the same file.

> Siepe, B. S., Haslbeck, J. M. B., Kloft, M., Büchner, A., Zhang, Y., Fried, E. I., & Heck, D. W. (2026). Introducing openESM: A database of openly available experience sampling datasets. *Behavior Research Methods, 58*(8), Article 240.

The code in this repository is released under the MIT License. The prediction files, the tables and the text (including the tutorial) are released under the Creative Commons Attribution-NonCommercial 4.0 International License (CC BY-NC 4.0), in line with the licenses of the openESM datasets. See `LICENSE` for details.

The file `R/boostmert.R` contains the functions for gradient tree boosting with random effects that Salditt, Humberg and Nestler published with their article at https://osf.io/kuzf6. It is included here with attribution, and the rights to it remain with its authors. Please cite their article when you use it.

> Salditt, M., Humberg, S., & Nestler, S. (2023). Gradient tree boosting for hierarchical data. *Multivariate Behavioral Research, 58*(5), 911-937. https://doi.org/10.1080/00273171.2022.2146638
