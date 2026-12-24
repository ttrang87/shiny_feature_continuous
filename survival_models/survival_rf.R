# Original survival outcomes are used only as responses, never as predictors.
rsf_integer <- function(x, label, lower, upper) {
  if (length(x) != 1L || !is.numeric(x) || !is.finite(x) || x != floor(x) || x < lower || x > upper)
    stop(label, " must be an integer between ", lower, " and ", upper, ".")
  as.integer(x)
}
rsf_parameters <- function(trees = 100, depth = 0, nodesize = 15, mtry = 0) {
  list(ntree = rsf_integer(trees, "Trees", 20, 2000),
       depth = rsf_integer(depth, "Maximum depth", 0, 100),
       nodesize = rsf_integer(nodesize, "Minimum node size", 1, 1000),
       mtry = rsf_integer(mtry, "Predictors per split", 0, 10000))
}
rsf_full_frames <- function(snapshot, split) {
  if (is.null(snapshot)) stop("Complete preprocessing and feature selection first.")
  if (identical(snapshot$mode, "dual")) {
    train <- snapshot$train; test <- snapshot$test
  } else {
    if (is.null(split$train_rows) || is.null(split$test_rows)) stop("Run feature selection again to prepare row assignments.")
    train <- snapshot$data[split$train_rows, , drop = FALSE]
    test <- snapshot$data[split$test_rows, , drop = FALSE]
  }
  for (pair in list(list(train, split$train_x), list(test, split$test_x))) {
    if (!identical(pair[[1]][, names(pair[[2]]), drop = FALSE], pair[[2]]))
      stop("Data no longer match the feature-selection split. Run feature selection again.")
  }
  list(train = train, test = test)
}
rsf_outcome <- function(data, time_col, event_col, label) {
  if (length(time_col) != 1L || length(event_col) != 1L || identical(time_col, event_col) ||
      !all(c(time_col, event_col) %in% names(data))) stop("Choose different follow-up and death-status columns present in both files.")
  time <- data[[time_col]]; event <- data[[event_col]]
  if (!is.numeric(time) || any(!is.finite(time)) || any(time < 0))
    stop(label, " follow-up must be numeric, finite and nonnegative. No rows were dropped.")
  if (!(is.numeric(event) || is.logical(event)) || anyNA(event) || any(!event %in% c(0, 1)))
    stop(label, " death status must contain only 0 (censored) and 1 (death). No rows were dropped.")
  if (nrow(data) < 2L) stop(label, " needs at least two patients.")
  if (identical(label, "Training") && !any(event == 1)) stop("Training needs at least one death.")
  data.frame(time = as.numeric(time), event = as.integer(event))
}
rsf_forbidden_predictors <- function(data, target, time_col, event_col) {
  unique(c(target, time_col, event_col, "time", "status", "followup_months", "death_event",
    "permth_int", "permth_exm", "PERMTH_INT", "PERMTH_EXM", "MORTSTAT", "eligstat",
    "ucod_leading", "death_within_10_years",
    grep("martingale|residual", names(data), value = TRUE, ignore.case = TRUE), evaluation_metadata(data)))
}
survival_predictor_frames <- function(train, test, features, target, time_col, event_col) {
  features <- unique(as.character(features))
  if (!length(features)) stop("This method selected no predictors.")
  missing <- setdiff(features, intersect(names(train), names(test)))
  if (length(missing)) stop("Selected predictors are missing: ", paste(missing, collapse = ", "))
  blocked <- intersect(features, union(rsf_forbidden_predictors(train, target, time_col, event_col),
                                       rsf_forbidden_predictors(test, target, time_col, event_col)))
  if (length(blocked)) stop("Outcome or metadata selected as predictors. Remove and rerun selection: ", paste(blocked, collapse = ", "))
  x <- train[, features, drop = FALSE]; new_x <- test[, features, drop = FALSE]
  if (!all(vapply(x, is.numeric, logical(1))) || !all(vapply(new_x, is.numeric, logical(1))) ||
      any(!is.finite(as.matrix(x))) || any(!is.finite(as.matrix(new_x))))
    stop("Selected predictors must be finite numeric values. No imputation or row dropping is performed.")
  names(x) <- names(new_x) <- paste0("x", seq_along(features))
  list(train = x, test = new_x, features = features)
}
rsf_cindex <- function(outcome, risk) {
  if (length(risk) != nrow(outcome) || any(!is.finite(risk))) stop("Risk predictions do not match patient rows.")
  data <- data.frame(outcome, risk = risk)
  # Higher risk predicts shorter survival, so reverse=TRUE is essential.
  fit <- survival::concordance(survival::Surv(time, event) ~ risk, data = data,
    reverse = TRUE, timewt = "n", na.action = stats::na.fail)
  if (is.finite(fit$concordance)) unname(fit$concordance) else NA_real_
}
rsf_risk_groups <- function(risk, cutoffs) {
  if (length(cutoffs) != 2L || any(!is.finite(cutoffs))) stop("Invalid risk cutoffs.")
  factor(ifelse(risk <= cutoffs[1], "Low", ifelse(risk <= cutoffs[2], "Medium", "High")),
    levels = c("Low", "Medium", "High"))
}

survival_risk_clusters <- function(train_score, test_score, outcome, seed = 123L) {
  grouping <- tryCatch({
    if (any(!is.finite(c(train_score, test_score))) || length(unique(train_score)) < 3L)
      stop("Three distinct finite training scores are needed.")
    # Xsurv fits three clusters, then refits from sorted centers on negated scores.
    centers <- withr::with_seed(seed, {
      first <- stats::kmeans(-train_score, 3L)
      refined <- stats::kmeans(-train_score, centers = sort(first$centers))
      if (refined$ifault != 0L) stop("K-means did not converge.")
      sort(-as.numeric(refined$centers))
    })
    # Midpoints assign each test score to its nearest frozen center.
    cutoffs <- head(centers, -1L) / 2 + tail(centers, -1L) / 2
    list(groups = rsf_risk_groups(test_score, cutoffs), centers = centers,
         cutoffs = cutoffs, group_error = NULL)
  }, error = function(e) {
    list(groups = NULL, centers = NULL, cutoffs = NULL, group_error = conditionMessage(e))
  })
  survival_group_curves(grouping, outcome)
}

survival_group_curves <- function(grouping, outcome) {
  groups <- grouping$groups
  grouping["km"] <- list(if (!is.null(groups)) survival::survfit(
    survival::Surv(time, event) ~ risk_group, data = data.frame(outcome, risk_group = groups)))
  grouping["group_summary"] <- list(if (!is.null(groups)) data.frame(
    Group = levels(groups), Patients = as.integer(table(groups)),
    Deaths = vapply(levels(groups), function(g) sum(outcome$event[groups == g]), numeric(1))))
  grouping
}

# Evaluation strata do not fit extra models or change predictions.
rsf_group_metrics <- function(outcome, risk, age) {
  if (length(age) != nrow(outcome)) stop("Age rows do not match survival outcomes.")
  groups <- list(Overall = seq_len(nrow(outcome)))
  for (label in c("18-34", "35-49", "50-64", "65+")) {
    index <- switch(label,
      "18-34" = which(is.finite(age) & age >= 18 & age < 35),
      "35-49" = which(is.finite(age) & age >= 35 & age < 50),
      "50-64" = which(is.finite(age) & age >= 50 & age < 65),
      "65+" = which(is.finite(age) & age >= 65))
    groups[[label]] <- index
  }
  do.call(rbind, lapply(names(groups), function(label) {
    rows <- groups[[label]]
    data.frame(Group = label, N = length(rows), Deaths = sum(outcome$event[rows]),
      C_index = if (length(rows) < 2L) NA_real_ else rsf_cindex(outcome[rows, , drop = FALSE], risk[rows]),
      check.names = FALSE)
  }))
}

fit_survival_rf <- function(train, test, features, target, time_col, event_col,
                            parameters = rsf_parameters(), seed = 123L) {
  for (package in c("randomForestSRC", "survival", "withr"))
    if (!requireNamespace(package, quietly = TRUE)) stop("Required R package is not installed: ", package)
  parameters <- rsf_parameters(parameters$ntree, parameters$depth, parameters$nodesize, parameters$mtry)
  train_y <- rsf_outcome(train, time_col, event_col, "Training")
  test_y <- rsf_outcome(test, time_col, event_col, "Test")
  predictors <- survival_predictor_frames(train, test, features, target, time_col, event_col)
  features <- predictors$features; x <- predictors$train; new_x <- predictors$test
  if (parameters$mtry > length(features)) stop("Predictors per split exceeds feature count (", length(features), "). Use 0 for automatic.")
  training <- data.frame(rsf_time = train_y$time, rsf_event = train_y$event, x)
  threads <- parallel::detectCores(logical = FALSE)
  if (is.na(threads)) threads <- 1L
  threads <- max(1L, min(2L, threads))
  started <- proc.time()[["elapsed"]]
  # rfsrc's formula parser requires the unqualified Surv() call.
  Surv <- survival::Surv
  model <- withr::with_seed(seed, randomForestSRC::rfsrc(Surv(rsf_time, rsf_event) ~ ., data = training,
    ntree = parameters$ntree,
    mtry = if (parameters$mtry == 0L) max(1L, ceiling(sqrt(length(features)))) else parameters$mtry,
    nodesize = parameters$nodesize, nodedepth = if (parameters$depth == 0L) NULL else parameters$depth,
    splitrule = "logrank", nsplit = 10L, ntime = 0,
    importance = FALSE, perf.type = "none", na.action = "na.omit",
    seed = -abs(as.integer(seed)), nthread = threads))
  # No test outcomes are supplied to predict(). Native mortality score uses
  # cumulative hazard summed on the same training-event grid for OOB and test.
  prediction <- predict(model, newdata = new_x, perf.type = "none", nthread = threads)
  risk <- as.numeric(prediction$predicted); oob_risk <- as.numeric(model$predicted.oob)
  if (length(oob_risk) != nrow(train) || any(!is.finite(oob_risk))) stop("Missing OOB predictions; increase the number of trees.")
  cindex <- rsf_cindex(test_y, risk)
  grouping <- survival_risk_clusters(oob_risk, risk, test_y, seed)
  c(list(model = model, features = features, parameters = parameters,
    train_n = nrow(train), train_deaths = sum(train_y$event), test_n = nrow(test), test_deaths = sum(test_y$event),
    cindex = cindex,
    group_metrics = rsf_group_metrics(test_y, risk, chronological_age(test)),
    risk = risk, oob_risk = oob_risk, seconds = proc.time()[["elapsed"]] - started), grouping)
}
