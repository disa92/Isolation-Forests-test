run_isolation_forest <- function(data,
                                 feature_cols = NULL,
                                 ntrees = 100,
                                 sample_size = "auto",
                                 ndim = 1,
                                 contamination = 0.05,
                                 threshold = NULL,
                                 seed = 42,
                                 y_true = NULL,
                                 positive_class = 1) {
  if (!requireNamespace("isotree", quietly = TRUE)) {
    stop("Install 'isotree': install.packages('isotree')")
  }

  df <- as.data.frame(data)
  if (is.null(feature_cols)) {
    is_num <- vapply(df, is.numeric, logical(1))
    X <- df[, is_num, drop = FALSE]
  } else {
    X <- df[, feature_cols, drop = FALSE]
  }

  if (ncol(X) == 0) stop("No numeric columns found.")

  if (identical(sample_size, "auto")) {
    sample_size <- min(256L, nrow(X))
  }

  set.seed(seed)
  model <- isotree::isolation.forest(
    data        = X,
    ntrees      = ntrees,
    sample_size = sample_size,
    ndim        = ndim,
    seed        = seed
  )

  scores <- as.numeric(stats::predict(model, newdata = X, type = "score"))

  if (is.null(threshold)) {
    threshold <- unname(stats::quantile(scores, probs = 1 - contamination, na.rm = TRUE))
  }
  predictions <- as.integer(scores >= threshold)

  metrics <- NULL
  if (!is.null(y_true)) {
    y_bin <- as.integer(y_true == positive_class)
    tp <- sum(predictions == 1 & y_bin == 1)
    fp <- sum(predictions == 1 & y_bin == 0)
    fn <- sum(predictions == 0 & y_bin == 1)
    tn <- sum(predictions == 0 & y_bin == 0)

    precision <- if ((tp + fp) > 0) tp / (tp + fp) else 0
    recall    <- if ((tp + fn) > 0) tp / (tp + fn) else 0
    f1        <- if ((precision + recall) > 0) 2 * precision * recall / (precision + recall) else 0

    metrics <- list(
      TP = tp, FP = fp, FN = fn, TN = tn,
      precision = precision,
      recall = recall,
      f1 = f1
    )
  }

  return(list(
    algorithm   = "Isolation Forest",
    params      = list(ntrees = ntrees, sample_size = sample_size, ndim = ndim, contamination = contamination),
    model       = model,
    scores      = scores,
    threshold   = threshold,
    predictions = predictions,
    metrics     = metrics
  ))
}
