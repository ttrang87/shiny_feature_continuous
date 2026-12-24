# Continuous Outcome Feature Selection Explorer

R Shiny app for feature selection with RFCI, GES, GFCI and DAG-GNN, followed by survival evaluation.

## Run

From the repository directory:

```r
shiny::runApp(".")
```

Install the R packages used by the app in the R library running Shiny. Main dependencies include `shiny`, `DT`, `shinyjs`, `mice`, `shinyWidgets`, `shinyalert`, `shinycssloaders`, `causalDisco`, `caugi`, `pcalg`, `visNetwork`, `randomForestSRC`, `Xsurv`, `xgboost`, `BioAge`, `fastshap`, `ggplot2`, `withr`, `digest`, `processx`, and `jsonlite`.

GFCI requires the Tetrad engine configured through `causalDisco` and Java 21+. DAG-GNN requires a separate clone of [fishmoon1234/DAG-GNN](https://github.com/fishmoon1234/DAG-GNN) and a Python environment with its dependencies. Set `DAG_GNN_REPO` and `DAG_GNN_PYTHON` when those locations differ from the Windows defaults in `feature_selection/dag_gnn.R`.

## Layout

- `app.R`, `setup.R`, `ui.R`: entry point, configuration and main interface.
- `data/`: uploads, mapping, preprocessing and bundled CCLE example.
- `feature_selection/`: graph selection, results and the Python DAG-GNN adapter.
- `survival_models/`: survival RF and Xsurv-XGBoost fitting.
- `comparators_survival/`: clinical Levine formula and training-fitted BioAge comparator.
- `evaluation/`: model evaluation, extra test-file projection and SHAP.
- `www/`: browser-side predictor-selection support.

## Current evaluation

Survival mode uses follow-up time and event status, evaluates C-index, and displays Kaplan-Meier curves by predicted risk group. Additional test CSV files reuse the existing fitted models. SHAP is available by clicking a metric cell.

Continuous regression mode currently provides an interface preview; its training backend is not connected.

Patient datasets, fitted models and the external DAG-GNN clone are not included in this repository.
