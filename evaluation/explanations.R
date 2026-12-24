survival_shap <- function(fit, algorithm, train, test, rows, seed = 123L) {
  rows <- withr::with_seed(seed, sort(rows[sample.int(length(rows), min(150L, length(rows)))]))
  if (is.null(algorithm)) {
    weights <- fit$shap_weights
    features <- names(weights)
    train_values <- mortality_baseline_inputs(train)
    values <- mortality_baseline_inputs(test[rows, , drop = FALSE])
    if (isTRUE(fit$shap_log_crp)) {
      train_values$crp <- log(train_values$crp)
      values$crp <- log(values$crp)
    }
    values <- values[, features, drop = FALSE]
    centered <- sweep(as.matrix(values), 2L, colMeans(train_values[, features, drop = FALSE]))
    shap <- sweep(centered, 2L, weights, "*")
    return(list(values = values, shap = shap, baseline = mean(fit$train_risk),
                rows = rows, scale = "Gompertz log-risk score"))
  }
  features <- fit$features
  model_names <- paste0("x", seq_along(features))
  values <- test[rows, features, drop = FALSE]
  newdata <- stats::setNames(values, model_names)

  if (identical(algorithm, "Xsurv")) {
    contributions <- predict(fit$model, as.matrix(newdata), predcontrib = TRUE)
    shap <- contributions[, seq_along(features), drop = FALSE]
    baseline <- contributions[, length(features) + 1L]
    scale <- "Cox log-risk score"
  } else if (identical(algorithm, "RF")) {
    if (!requireNamespace("fastshap", quietly = TRUE)) {
      stop("Install the fastshap R package to explain Survival RF.")
    }
    predict_risk <- function(object, newdata) {
      as.numeric(predict(object, newdata = newdata, perf.type = "none", nthread = 2L)$predicted)
    }
    train_rows <- withr::with_seed(seed, sort(sample.int(nrow(train), min(150L, nrow(train)))))
    background <- stats::setNames(train[train_rows, features, drop = FALSE], model_names)
    shap <- withr::with_seed(seed, fastshap::explain(
      fit$model, X = background, newdata = newdata, pred_wrapper = predict_risk,
      nsim = 10L, adjust = TRUE
    ))
    baseline <- attr(shap, "baseline")
    scale <- "Survival RF mortality score (approximate SHAP)"
  } else {
    stop("Select a trained Survival RF or Xsurv model.")
  }

  if (any(!is.finite(shap))) stop("SHAP produced non-finite contributions.")
  colnames(shap) <- features
  list(values = values, shap = shap, baseline = baseline, rows = rows, scale = scale)
}

survival_shap_plot <- function(explanation, label) {
  importance <- sort(colMeans(abs(explanation$shap)), decreasing = TRUE)
  features <- names(importance)
  points <- do.call(rbind, lapply(features, function(feature) {
    value <- explanation$values[[feature]]
    bounds <- range(value)
    relative <- if (bounds[1] == bounds[2]) rep(0.5, length(value)) else
      (value - bounds[1]) / (bounds[2] - bounds[1])
    data.frame(feature = feature, contribution = explanation$shap[, feature], relative = relative)
  }))
  points$feature <- factor(points$feature, levels = rev(features))
  ggplot2::ggplot(points, ggplot2::aes(x = contribution, y = feature, color = relative)) +
    ggplot2::geom_vline(xintercept = 0, color = "grey75") +
    ggplot2::geom_point(position = ggplot2::position_jitter(width = 0, height = 0.19, seed = 123),
                        alpha = 0.75, size = 1.6) +
    ggplot2::scale_color_gradientn(colors = c("#3B4CC0", "#7F3BB0", "#B40426"),
                                   limits = c(0, 1), breaks = c(0, 1), labels = c("Low", "High")) +
    ggplot2::labs(x = paste("SHAP contribution to", explanation$scale), y = NULL,
                  color = "Feature value", title = paste("SHAP Values", label, sep = "\n")) +
    ggplot2::theme_classic(base_size = 12) +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5))
}
