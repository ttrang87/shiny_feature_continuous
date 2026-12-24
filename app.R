# Continuous Outcome Feature Selection Explorer — run with shiny::runApp().

# Load the app modules.
source("setup.R", local = TRUE)             # Packages and session state
source("data/bioage_data.R", local = TRUE)        # BioAge upload schema and mortality linkage
source("data/data_preparation.R", local = TRUE)  # Upload, mapping and preprocessing
source("feature_selection/feature_selection.R", local = TRUE) # RFCI, GES and GFCI graph learning
source("feature_selection/result_tables.R", local = TRUE)     # Zoomable graphs and feature summaries
source("feature_selection/dag_gnn.R", local = TRUE)           # Independent Python DAG-GNN training tab
source("survival_models/survival_rf.R", local = TRUE)        # Survival forest fitting and evaluation
source("survival_models/survival_xsurv.R", local = TRUE)     # Native Xsurv-XGBoost survival fitting
source("evaluation/evaluation_helpers.R", local = TRUE) # Shared tables and per-set fit cache
source("evaluation/explanations.R", local = TRUE)      # On-demand survival SHAP
source("evaluation/model_evaluation.R", local = TRUE)  # Compact survival evaluation UI
source("comparators_survival/phenoage_baseline.R", local = TRUE) # Published clinical PhenoAge formula
source("comparators_survival/mortality_baselines.R", local = TRUE) # Original-unit mortality comparators
source("ui.R", local = TRUE)                # Layout, controls and help

server <- function(input, output, session) {
  # Connect handlers using state private to this session.
  envir <- environment()
  register_setup(envir)
  register_ui(envir)
  register_data(envir)
  # Survival forests train only when the user requests a fit.
  register_model_evaluation(envir)
  register_features(envir)
  register_dag_gnn(envir)
  register_results(envir)
}

shinyApp(ui, server)
