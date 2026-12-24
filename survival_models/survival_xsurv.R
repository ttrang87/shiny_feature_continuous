# Train with Xsurv and refit its Cox model on all training rows.
xsurv_parameters <- function(rounds = 100, eta = 0.05) {
  rounds <- rsf_integer(rounds, "Boosting rounds", 10, 2000)
  if (length(eta) != 1L || !is.numeric(eta) || !is.finite(eta) || eta <= 0 || eta > 1)
    stop("Learning rate must be greater than 0 and at most 1.")
  list(rounds = rounds, eta = eta, folds = 5L)
}

xsurv_select_rounds <- function(x, y, parameters, seed) {
  cv <- withr::with_seed(seed, Xsurv::xgb.sur(
    datax = x, datay = y, nfolds = parameters$folds,
    nround = parameters$rounds, eta = parameters$eta,
    early_stopping_rounds = parameters$rounds
  ))
  history <- as.data.frame(cv$evaluation_log)
  if (nrow(history) != parameters$rounds || any(!is.finite(history$test_cidx_mean)) ||
      is.null(history$test_cidx_mean))
    stop("Xsurv did not return a valid concordance score for every validation round.")

  # Xsurv's cidx treats larger scores as longer survival. Reverse its mean
  # before selecting a round. Patience above lets every round be evaluated.
  history$test_cindex_mean <- 1 - history$test_cidx_mean
  selected <- which.max(history$test_cindex_mean)
  params <- cv$params
  if (!identical(params$objective, "survival:cox"))
    stop("Xsurv did not return the expected Cox objective.")
  params$silent <- NULL
  params$eval_metric <- NULL
  params$nthread <- 2L
  list(rounds = history$iter[selected], score = history$test_cindex_mean[selected],
       history = history, params = params, folds = cv$folds)
}


xsurv_leaf_knn <- function(train, test, cl) {
  # Squared distance between one-hot leaf vectors equals twice the number of
  # differing leaves. Use sparse matches in batches to bound memory.
  train <- as.matrix(train)
  test <- as.matrix(test)
  if (ncol(train) != ncol(test)) stop("Training/test leaf dimensions differ.")
  widths <- pmax(apply(train, 2, max), apply(test, 2, max)) + 1L
  offsets <- c(0, head(cumsum(widths), -1L))
  encode <- function(leaves) Matrix::sparseMatrix(
    i = rep(seq_len(nrow(leaves)), times = ncol(leaves)),
    j = as.vector(leaves) + rep(offsets, each = nrow(leaves)) + 1L,
    x = 1, dims = c(nrow(leaves), sum(widths)))
  reference <- encode(train)
  cl <- factor(cl)
  codes <- as.integer(cl)
  answer <- integer(nrow(test))
  for (start in seq.int(1L, nrow(test), by = 128L)) {
    rows <- seq.int(start, min(start + 127L, nrow(test)))
    matches <- as.matrix(Matrix::tcrossprod(encode(test[rows, , drop = FALSE]), reference))
    for (i in seq_along(rows)) {
      nearest <- which(matches[i, ] == max(matches[i, ]))
      votes <- tabulate(codes[nearest], nbins = nlevels(cl))
      winners <- which(votes == max(votes))
      # As with class::knn(k = 1), count all distance ties and break vote ties randomly.
      answer[rows[i]] <- if (length(winners) == 1L) winners else winners[sample.int(length(winners), 1L)]
    }
  }
  factor(levels(cl)[answer], levels = levels(cl))
}

xsurv_test_groups <- function(model, train, test, seed = 123L) {
  # Follow Xsurv's clustering and nearest-leaf vote on test patients.
  train <- as.matrix(train)
  test <- as.matrix(test)
  scores <- -predict(model, train)
  if (length(unique(scores)) < 3L) stop("Three distinct training scores are needed.")
  training_leaves <- predict(model, train, predleaf = TRUE)
  test_leaves <- predict(model, test, predleaf = TRUE)
  withr::with_seed(seed, {
    first <- stats::kmeans(scores, 3L)
    clusters <- stats::kmeans(scores, centers = sort(first$centers))$cluster
    assigned <- xsurv_leaf_knn(training_leaves, test_leaves, clusters)
    factor(c("High", "Medium", "Low")[as.integer(as.character(assigned))],
           levels = c("Low", "Medium", "High"))
  })
}

fit_survival_xsurv <- function(train, test, features, target, time_col, event_col,
                               parameters = xsurv_parameters(), seed = 123L) {
  for (package in c("Xsurv", "xgboost", "survival", "withr", "Matrix"))
    if (!requireNamespace(package, quietly = TRUE)) stop("Required R package is not installed: ", package)
  parameters <- xsurv_parameters(parameters$rounds, parameters$eta)
  train_y <- rsf_outcome(train, time_col, event_col, "Training")
  test_y <- rsf_outcome(test, time_col, event_col, "Test")
  if (nrow(train) < 20L || sum(train_y$event) < parameters$folds)
    stop("Xsurv needs at least 20 training patients and five deaths for its five training folds.")
  predictors <- survival_predictor_frames(train, test, features, target, time_col, event_col)
  x <- predictors$train; new_x <- predictors$test
  # XGBoost's signed labels cannot distinguish a death from censoring at 0.
  # A common positive shift is a lossless Cox encoding: order, ties and risk
  # sets are unchanged. It is NOT applied to the data, Gompertz fit or evaluation.
  offset <- 0
  if (any(train_y$time == 0)) {
    positive <- train_y$time[train_y$time > 0]
    offset <- if (length(positive)) min(positive)/2 else 1
  }
  encoded_time <- train_y$time + offset
  if (any(encoded_time <= 0) || !identical(rank(encoded_time), rank(train_y$time)))
    stop("Cannot encode zero follow-up without changing time ordering/ties.")
  started <- proc.time()[["elapsed"]]
  dtrain <- xgboost::xgb.DMatrix(as.matrix(x), label = encoded_time * (2 * train_y$event - 1))
  y <- data.frame(time = encoded_time, status = train_y$event)
  cv <- xsurv_select_rounds(x, y, parameters, seed)
  model <- withr::with_seed(seed, xgboost::xgb.train(params = cv$params,
    data = dtrain, nrounds = cv$rounds, verbose = 0))
  # A Cox margin is log relative hazard, not a death probability. Larger = riskier.
  risk <- as.numeric(predict(model, as.matrix(new_x), outputmargin = TRUE))
  cindex <- rsf_cindex(test_y, risk)
  grouping <- tryCatch({
    groups <- xsurv_test_groups(model, x, new_x, seed)
    if (length(groups) != nrow(test) || anyNA(groups)) stop("Xsurv returned invalid test risk groups.")
    list(groups = groups, group_error = NULL)
  }, error = function(e) list(groups = NULL, group_error = conditionMessage(e)))
  grouping <- survival_group_curves(grouping, test_y)
  c(list(model = model, features = predictors$features, parameters = parameters,
    train_n = nrow(train), model_train_n = nrow(dtrain),
    train_deaths = sum(train_y$event), test_n = nrow(test), test_deaths = sum(test_y$event),
    rounds = cv$rounds, cv_cindex = cv$score, cv_history = cv$history,
    cv_folds = cv$folds, time_encoding_offset = offset, cindex = cindex,
    group_metrics = rsf_group_metrics(test_y, risk, chronological_age(test)),
    risk = risk,
    seconds = proc.time()[["elapsed"]] - started), grouping)
}
