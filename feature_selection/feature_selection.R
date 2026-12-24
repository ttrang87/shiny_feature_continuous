# Continuous-outcome causal graph selection. Graphs use training observations;
# the test set remains untouched until model evaluation.

age_group_levels <- c(
  "Young (child)", "Young adult", "Middle-aged", "Older adult", "Older"
)

is_age_target <- function(target) {
  target %in% c("age", "RIDAGEYR")
}

chronological_age <- function(data, target = NULL) {
  columns <- intersect(unique(c(target[is_age_target(target)], "age", "RIDAGEYR")), names(data))
  if (!length(columns)) return(rep(NA_real_, nrow(data)))
  age <- data[[columns[[1L]]]]
  if (is.numeric(age)) age else suppressWarnings(as.numeric(as.character(age)))
}

age_group_factor <- function(y) {
  cut(
    as.numeric(y),
    breaks = c(-Inf, 18, 35, 50, 65, Inf),
    right = FALSE,
    labels = age_group_levels
  )
}

age_group_range_labels <- function(y) {
  observed_min <- floor(min(y, na.rm = TRUE))
  observed_max <- ceiling(max(y, na.rm = TRUE))
  lower <- c(observed_min, 18, 35, 50, 65)
  upper <- c(17, 34, 49, 64, observed_max)
  ifelse(lower <= upper, paste0(lower, "\u2013", upper), "Outside observed range")
}

regression_split_indices <- function(y, training_proportion = 0.8, seed = 123, age = y) {
  set.seed(seed)
  n <- length(y)
  if (n < 10) stop("At least 10 complete outcome observations are required.")
  age[!is.finite(age)] <- NA
  groups <- age_group_factor(age)
  train <- unlist(lapply(split(seq_len(n), addNA(groups, ifany = TRUE)), function(index) {
    if (!length(index)) return(integer())
    if (length(index) == 1L) return(index)
    count <- min(length(index) - 1L,
                 max(1L, round(length(index) * training_proportion)))
    sample(index, count)
  }), use.names = FALSE)
  train <- sort(unique(train))
  test <- setdiff(seq_len(n), train)
  if (length(test) < 2) stop("The selected train-test ratio leaves too few test rows.")
  if (all(is.na(age))) return(list(train = train, test = test, groups = groups))
  group_summary <- data.frame(
    `Age group` = age_group_levels,
    `Age range` = age_group_range_labels(age),
    Total = as.integer(table(groups)[age_group_levels]),
    Training = vapply(age_group_levels, function(group) {
      sum(train %in% which(groups == group))
    }, integer(1)),
    Test = vapply(age_group_levels, function(group) {
      sum(test %in% which(groups == group))
    }, integer(1)),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  group_summary <- group_summary[group_summary$Total > 0L, , drop = FALSE]
  list(train = train, test = test, groups = groups, group_summary = group_summary,
       observed_range = range(age, na.rm = TRUE))
}

prepare_numeric_regression_data <- function(train_df, test_df, outcome_col, predictor_names) {
  # Pre-process Data already handles missing values. Only assemble its output
  # for the graph algorithms; never impute or silently remove predictors here.
  predictor_names <- setdiff(predictor_names, outcome_col)
  if ("death_within_10_years" %in% predictor_names) {
    stop("death_within_10_years is evaluation metadata; remove it from predictors.")
  }
  missing <- union(setdiff(c(outcome_col, predictor_names), names(train_df)),
                   setdiff(c(outcome_col, predictor_names), names(test_df)))
  if (length(missing)) stop("Pre-processed columns are missing: ", paste(missing, collapse = ", "))
  if (!length(predictor_names)) stop("Select at least one predictor before running.")

  train_x <- train_df[, predictor_names, drop = FALSE]
  test_x <- test_df[, predictor_names, drop = FALSE]
  train_y <- train_df[[outcome_col]]
  test_y <- test_df[[outcome_col]]
  numeric_cols <- vapply(train_x, is.numeric, logical(1)) &
    vapply(test_x, is.numeric, logical(1))
  if (!all(numeric_cols) || !is.numeric(train_y) || !is.numeric(test_y)) {
    stop("RFCI and GES need numeric columns. Map categorical columns and pre-process the data first.")
  }
  if (any(!is.finite(as.matrix(train_x))) ||
      any(!is.finite(as.matrix(test_x))) ||
      any(!is.finite(train_y)) || any(!is.finite(test_y))) {
    stop("Missing or infinite values remain. Complete Pre-process Data before running RFCI and GES.")
  }
  constant <- names(train_x)[vapply(train_x, function(x) length(unique(x)) < 2L, logical(1))]
  if (length(constant)) stop("Remove constant predictor columns: ", paste(constant, collapse = ", "))
  list(
    target = outcome_col,
    train_x = train_x,
    test_x = test_x,
    train_y = train_y,
    test_y = test_y,
    train_age = chronological_age(train_df, outcome_col),
    test_age = chronological_age(test_df, outcome_col)
  )
}

prepare_regression_split <- function(df, outcome_col, predictor_names,
                                     training_proportion = 0.8, seed = 123) {
  indices <- regression_split_indices(df[[outcome_col]], training_proportion, seed,
                                      age = chronological_age(df, outcome_col))
  result <- prepare_numeric_regression_data(
    df[indices$train, , drop = FALSE], df[indices$test, , drop = FALSE],
    outcome_col, predictor_names
  )
  result$train_rows <- indices$train
  result$test_rows <- indices$test
  result$train_age_groups <- droplevels(indices$groups[indices$train])
  result$test_age_groups <- droplevels(indices$groups[indices$test])
  result$age_group_summary <- indices$group_summary
  result$observed_age_range <- indices$observed_range
  result
}

regression_split_frames <- function(split, outcome_col) {
  train <- data.frame(split$train_x, check.names = FALSE)
  test <- data.frame(split$test_x, check.names = FALSE)
  train[[outcome_col]] <- split$train_y
  test[[outcome_col]] <- split$test_y
  list(train = train, test = test)
}

prepare_snapshot_split <- function(snapshot, outcome_col, predictors, training_proportion) {
  if (identical(snapshot$mode, "dual")) {
    return(prepare_numeric_regression_data(snapshot$train, snapshot$test,
                                           outcome_col, predictors))
  }
  if (is.null(training_proportion)) training_proportion <- 0.8
  if (is.null(snapshot$train_rows)) {
    return(prepare_regression_split(snapshot$data, outcome_col, predictors, training_proportion))
  }
  if (!isTRUE(all.equal(snapshot$split_ratio, training_proportion))) {
    stop("Run Pre-process Data again after changing the train-test ratio.")
  }
  result <- prepare_numeric_regression_data(
    snapshot$data[snapshot$train_rows, , drop = FALSE],
    snapshot$data[snapshot$test_rows, , drop = FALSE], outcome_col, predictors
  )
  result$train_rows <- snapshot$train_rows
  result$test_rows <- snapshot$test_rows
  result
}

# Export the same deterministic split used by all graph algorithms. Keep the
# full processed snapshot separately; Python inputs contain model columns only.
processed_regression_export <- function(snapshot, outcome_col, predictors,
                                         training_proportion = 0.8) {
  split <- prepare_snapshot_split(snapshot, outcome_col, predictors, training_proportion)
  full <- if (identical(snapshot$mode, "dual")) snapshot$train else snapshot$data
  c(list(full = full), regression_split_frames(split, outcome_col))
}

check_causal_packages <- function() {
  needed <- c("causalDisco", "caugi", "pcalg", "visNetwork")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Missing R packages: ", paste(missing, collapse = ", "),
         ". Install them in the R library used by this Shiny session: install.packages(c(",
         paste(sprintf('"%s"', missing), collapse = ", "), "))")
  }
  required_methods <- c("rfci", "ges", "gfci", "disco")
  unavailable <- setdiff(required_methods, getNamespaceExports("causalDisco"))
  if (length(unavailable)) {
    stop("The installed causalDisco version lacks ", paste(unavailable, collapse = ", "),
         ". Update causalDisco to version 1.2.1 or later, then restart R.")
  }
  tetrad <- tryCatch(causalDisco::verify_tetrad(), error = function(e) NULL)
  if (is.null(tetrad) || !isTRUE(tetrad$installed) || !isTRUE(tetrad$java_ok)) {
    stop("GFCI requires the built-in Tetrad engine and Java 21+. Run ",
         "causalDisco::install_tetrad(), verify with causalDisco::verify_tetrad(), ",
         "then restart R.")
  }
}

graph_neighbor_edges <- function(edges, outcome_col) {
  # A direct neighbor is an endpoint of an edge touching the outcome.
  # PAG/CPDAG directions do not prove a cause of chronological age.
  touching <- edges$from == outcome_col | edges$to == outcome_col
  local <- edges[touching, c("from", "edge", "to"), drop = FALSE]
  if (!nrow(local)) {
    return(data.frame(Feature = character(), Connection = character()))
  }
  local$Feature <- ifelse(local$from == outcome_col, local$to, local$from)
  local$Connection <- paste(local$from, local$edge, local$to)
  local[, c("Feature", "Connection"), drop = FALSE]
}

graph_selection_result <- function(fitted, outcome_col) {
  edges <- as.data.frame(caugi::edges(fitted$caugi))
  edges <- edges[, c("from", "edge", "to"), drop = FALSE]
  neighbors <- graph_neighbor_edges(edges, outcome_col)
  # caugi::nodes() is a one-column table; as.character(table) collapses the
  # entire column into one string and draws a single giant graph node.
  node_names <- as.character(caugi::nodes(fitted$caugi)[["name"]])
  list(graph = fitted, nodes = node_names,
       edges = edges, neighbors = neighbors,
       features = unique(neighbors$Feature))
}

run_continuous_selection <- function(split, settings, outcome_col) {
  check_causal_packages()
  if (!is.numeric(settings$causal_alpha) || length(settings$causal_alpha) != 1L ||
      !is.finite(settings$causal_alpha) || settings$causal_alpha <= 0 ||
      settings$causal_alpha >= 1) {
    stop("The causal discovery significance level must be between 0 and 1.")
  }
  if (outcome_col %in% names(split$train_x)) stop("The outcome cannot also be a predictor.")
  if (any(!is.finite(split$train_y))) stop("The training outcome contains non-finite values.")
  graph_data <- data.frame(split$train_x, check.names = FALSE)
  graph_data[[outcome_col]] <- split$train_y

  # Run all methods on the same pre-processed training rows. GFCI is the
  # built-in hybrid FGES + FCI implementation provided through Tetrad.
  methods <- list(
    rfci = causalDisco::rfci(engine = "pcalg", test = "fisher_z",
                            alpha = settings$causal_alpha),
    ges = causalDisco::ges(engine = "pcalg", score = "sem_bic"),
    gfci = causalDisco::gfci(
      engine = "tetrad", score = "sem_bic", test = "fisher_z",
      alpha = settings$causal_alpha,
      # Bound the expensive FCI phase. These are native Tetrad GFCI options
      # and avoid unlimited conditioning/path searches on dense datasets.
      depth = 3,
      max_degree = 10,
      max_disc_path_length = 5,
      complete_rule_set_used = FALSE,
      use_heuristic = TRUE,
      start_complete = FALSE,
      num_threads = 1
    )
  )
  fits <- lapply(names(methods), function(name) {
    if (name == "gfci") gc()
    tryCatch(
      causalDisco::disco(graph_data, method = methods[[name]]),
      error = function(e) {
        detail <- conditionMessage(e)
        if (grepl("OutOfMemoryError|Java heap space", detail)) {
          stop(
            "GFCI exhausted the Java heap. Fully restart R, then confirm the ",
            "causalDisco startup message says 'Java successfully initialized with 6 GB'.",
            call. = FALSE
          )
        }
        stop(toupper(name), " failed: ", detail, call. = FALSE)
      }
    )
  })
  names(fits) <- names(methods)
  selected <- lapply(fits, graph_selection_result, outcome_col = outcome_col)
  selected
}

register_features <- function(envir) {
  evalq({
    observeEvent(input$run, {
      if (isTRUE(data_loading())) {
        shinyalert(
          "Data Still Loading",
          sprintf("Please wait until all rows are loaded. %s rows have loaded so far.",
                  format(data_load_rows(), big.mark = ",")),
          type = "info"
        )
        return()
      }

      if (is.null(input$target_col) || length(applied_predictors()) == 0) {
        shinyalert("Missing inputs",
                   "Select an outcome and click 'Pre-process Data' before running.",
                   type = "error")
        return()
      }

      shinyalert(
        title = "Learning Causal Graphs...",
        text = "Please wait while RFCI, GES, and GFCI run on the training data.",
        type = "info", showConfirmButton = FALSE, timer = 0,
        closeOnClickOutside = FALSE
      )
      disable("run")
      on.exit(enable("run"), add = TRUE)

      tryCatch({
        settings <- list(causal_alpha = input$causal_alpha)
        snapshot <- preprocessed_export()
        req(snapshot)
        split <- prepare_snapshot_split(snapshot, input$target_col, applied_predictors(),
                                        input$split_ratio)
        selected <- run_continuous_selection(split, settings, input$target_col)
        rv$split_data <- split
        rv$split_snapshot <- snapshot
        rv$selection <- selected
        rv$evaluation <- NULL
        rv$predictions <- list()
        closeAlert()
        shinyalert(
          "Feature Selection Complete",
          "RFCI, GES, and GFCI finished. DAG-GNN progress is shown on the first tab. View each algorithm's graph in its tab.",
          type = "success"
        )
      }, error = function(e) {
        closeAlert()
        shinyalert("Feature Selection Error", conditionMessage(e), type = "error")
      })
    })
  }, envir = envir)
}
