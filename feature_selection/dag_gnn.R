# Python DAG-GNN graph and direct connections for the Final Selection table.
dag_gnn_python_default <- function() {
  configured <- Sys.getenv("DAG_GNN_PYTHON")
  if (nzchar(configured)) return(configured)
  candidates <- file.path(c(Sys.getenv("LOCALAPPDATA"),
                             file.path(Sys.getenv("USERPROFILE"), "AppData", "Local")),
                          "Programs", "Python", "Python313", "python.exe")
  available <- candidates[file.exists(candidates)]
  if (length(available)) available[[1]] else "python"
}

dag_gnn_failure_detail <- function(path) {
  if (!file.exists(path)) return("No training log was produced.")
  lines <- readLines(path, warn = FALSE)
  # Python/R terminal styling can occupy the final line by itself.
  lines <- gsub("\\x1b\\[[0-?]*[ -/]*[@-~]", "", lines, perl = TRUE)
  lines <- trimws(lines)
  lines <- lines[nzchar(lines)]
  if (!length(lines)) return("The training log is empty.")
  paste(tail(lines, 6L), collapse = "\n")
}

dag_gnn_read_result <- function(path, node_names, outcome_col) {
  weights <- as.matrix(utils::read.csv(path, row.names = 1, check.names = FALSE))
  if (!identical(rownames(weights), node_names) ||
      !identical(colnames(weights), node_names) ||
      !is.numeric(weights) || any(!is.finite(weights)) || any(diag(weights) != 0)) {
    stop("Python returned an invalid adjacency matrix or mismatched variable names.")
  }
  index <- which(weights != 0, arr.ind = TRUE)
  edges <- data.frame(from = node_names[index[, 1]], edge = rep("-->", nrow(index)),
                      to = node_names[index[, 2]], weight = weights[index],
                      stringsAsFactors = FALSE)
  if (!nrow(index)) edges <- data.frame(from = character(), edge = character(),
                                       to = character(), weight = numeric())
  neighbors <- graph_neighbor_edges(edges, outcome_col)
  list(nodes = node_names, edges = edges, neighbors = neighbors,
       features = unique(neighbors$Feature), outcome = outcome_col)
}

# Python I/O glue; upstream models, losses and train() load from the clone.


dag_gnn_parameters <- function() {
  tagList(
    h6(strong("DAG-GNN")),
    numericInput("dag_threshold", "Edge threshold:", 0.3, min = 0.001, step = 0.05),
    helpText("Keep 0.3 to start. Higher values keep fewer connections; lower values keep more."),
    textOutput("dag_status"),
    conditionalPanel("output.dag_running",
                     actionButton("cancel_dag_gnn", "Cancel DAG-GNN"))
  )
}

# Runtime configuration stays out of the analysis interface.
dag_gnn_settings <- function() {
  list(epochs = 30L, iterations = 3L, hidden = 16L, batch = 512L,
       sparsity = 0, seed = 42L)
}

dag_gnn_tab <- function() {
  tabPanel("DAG-GNN",
    h3("DAG-GNN causal graph"),
    helpText("Full graph arranged in layers outward from the outcome."),
    div(class = "graph-toolbar",
        span("Drag any node to reposition it; drag empty space to pan.")),
    div(class = "graph-legend",
        span(span(class = "graph-legend-dot outcome"), "Outcome"),
        span(span(class = "graph-legend-dot"), "Predictor"),
        span(span(class = "graph-legend-line"), "Direct outcome connection")),
    div(class = "causal-graph-card",
        visNetwork::visNetworkOutput("dag_graph", height = "820px")),
    br(), uiOutput("nav_buttons")
  )
}

register_dag_gnn <- function(envir) {
  evalq({
    dag <- reactiveValues(process = NULL, directory = NULL, result = NULL,
                          nodes = NULL, outcome = NULL, metadata = NULL,
                          status = "DAG-GNN runs with the algorithms below.")
    dag_gnn_result <- reactive(dag$result)
    stop_dag <- function() {
      if (!is.null(dag$process) && dag$process$is_alive()) dag$process$kill()
      dag$process <- NULL
    }
    session$onSessionEnded(function() isolate({
      stop_dag()
      if (!is.null(dag$directory)) unlink(dag$directory, recursive = TRUE)
    }))
    observeEvent(list(processed_data(), processed_train(), processed_test(),
                      applied_predictors(), input$target_col, input$split_ratio,
                      upload_mode()), {
      stop_dag()
      dag$result <- NULL
      dag$metadata <- NULL
      dag$status <- "Data or split changed. Run DAG-GNN on the current processed data."
    }, ignoreInit = TRUE)

    observeEvent(input$run, {
      stop_dag()
      dag$result <- NULL
      dag$metadata <- NULL
      tryCatch({
        if (isTRUE(data_loading())) stop("Wait until data loading finishes.")
        if (!length(applied_predictors()) || is.null(input$target_col)) {
          stop("Select an outcome and complete Pre-process Data first.")
        }
        for (package in c("processx", "jsonlite")) {
          if (!requireNamespace(package, quietly = TRUE)) {
            stop('Install the R dependencies first: install.packages(c("processx", "jsonlite"))')
          }
        }
        repo <- normalizePath(Sys.getenv("DAG_GNN_REPO",
                              file.path(Sys.getenv("USERPROFILE"), "DAG-GNN")),
                              winslash = "/", mustWork = TRUE)
        if (!all(file.exists(file.path(repo, "src", c("train.py", "modules.py", "utils.py"))))) {
          stop("Choose the cloned DAG-GNN folder containing src/train.py.")
        }
        snapshot <- preprocessed_export()
        req(snapshot)
        split <- prepare_snapshot_split(snapshot, input$target_col, applied_predictors(),
                                        input$split_ratio)
        training <- regression_split_frames(split, input$target_col)$train
        if (anyDuplicated(names(training))) stop("Variable names must be unique.")
        if (nrow(training) < 10) stop("At least 10 training observations are required.")
        if (any(vapply(training, function(x) stats::sd(x) == 0, logical(1)))) {
          stop("Remove constant columns, including a constant outcome.")
        }
        settings <- dag_gnn_settings()
        counts <- unlist(settings[c("epochs", "iterations", "hidden", "batch", "seed")])
        if (length(counts) != 5 || any(!is.finite(counts)) ||
            any(counts != floor(counts)) || any(counts[1:4] < 1) ||
            counts[5] < 0 || counts[5] > .Machine$integer.max) {
          stop("Training counts must be positive integers; seed must be a nonnegative integer.")
        }
        if (!is.finite(input$dag_threshold) || input$dag_threshold <= 0 ||
            !is.finite(settings$sparsity) || settings$sparsity < 0) {
          stop("Threshold must be positive; sparsity must be nonnegative.")
        }
        if (!is.null(dag$directory)) unlink(dag$directory, recursive = TRUE)
        dag$directory <- tempfile("dag_gnn_")
        dir.create(dag$directory)
        utils::write.csv(training, file.path(dag$directory, "train.csv"), row.names = FALSE,
                          fileEncoding = "UTF-8")
        dag$nodes <- names(training)
        dag$outcome <- input$target_col
        script <- normalizePath(file.path("feature_selection", "run_dag_gnn.py"),
                                winslash = "/", mustWork = TRUE)
        arguments <- c("-u", script, "--repo", repo,
          "--input", file.path(dag$directory, "train.csv"),
          "--output", file.path(dag$directory, "adjacency.csv"),
          "--epochs", settings$epochs, "--iterations", settings$iterations,
          "--hidden", settings$hidden, "--batch-size", settings$batch,
          "--threshold", input$dag_threshold, "--sparsity", settings$sparsity,
          "--seed", settings$seed)
        dag$process <- processx::process$new(dag_gnn_python_default(), as.character(arguments),
          stdout = file.path(dag$directory, "training.log"), stderr = "2>&1",
          cleanup = TRUE, windows_hide_window = TRUE)
        dag$status <- sprintf("Running DAG-GNN on %s training rows and %s variables…",
                              nrow(training), ncol(training))
      }, error = function(e) {
        dag$status <- paste("DAG-GNN could not start:", conditionMessage(e))
      })
    }, priority = 100)

    observeEvent(input$cancel_dag_gnn, {
      if (!is.null(dag$process)) {
        stop_dag()
        dag$status <- "DAG-GNN training cancelled."
      }
    })
    observe({
      invalidateLater(1000, session)
      process <- isolate(dag$process)
      if (is.null(process)) return()
      if (process$is_alive()) return()
      exit_status <- process$get_exit_status()
      dag$process <- NULL
      tryCatch({
        if (is.null(exit_status) || exit_status != 0L) {
          path <- file.path(dag$directory, "training.log")
          detail <- dag_gnn_failure_detail(path)
          stop("DAG-GNN failed. ", detail)
        }
        path <- file.path(dag$directory, "adjacency.csv")
        dag$result <- dag_gnn_read_result(path, dag$nodes, dag$outcome)
        dag$metadata <- jsonlite::fromJSON(file.path(dag$directory, "adjacency.json"))
        info <- dag$metadata
        dag$status <- paste("DAG-GNN complete. View the DAG-GNN graph tab.",
          if (!isTRUE(info$is_dag)) "The learned graph still contains cycles."
          else if (!isTRUE(info$converged)) "Graph is acyclic; training did not fully converge."
          else "Training converged.")
      }, error = function(e) {
        dag$result <- NULL
        dag$status <- conditionMessage(e)
      })
    })
    output$dag_status <- renderText(dag$status)
    output$dag_running <- reactive(!is.null(dag$process))
    outputOptions(output, "dag_running", suspendWhenHidden = FALSE)
    output$dag_graph <- visNetwork::renderVisNetwork({
      req(dag$result)
      causal_graph_widget(dag$result, dag$result$outcome)
    })
    observeEvent(list(input$main_tabs, dag$result), {
      if (!identical(input$main_tabs, "DAG-GNN") || is.null(dag$result)) return()
      session$onFlushed(function() {
        visNetwork::visNetworkProxy("dag_graph", session = session) |> visNetwork::visFit()
      }, once = TRUE)
    }, ignoreInit = TRUE)
  }, envir = envir)
}
