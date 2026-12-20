run_lof_anomaly <- function(data,
                            feature_cols = NULL,
                            minPts = 20,
                            contamination = 0.05,
                            threshold = NULL,
                            scale_data = TRUE,
                            y_true = NULL,
                            positive_class = 1) {
  if (!requireNamespace("dbscan", quietly = TRUE)) {
    stop("Install 'dbscan': install.packages('dbscan')")
  }

  df <- as.data.frame(data)
  if (is.null(feature_cols)) {
    is_num <- vapply(df, is.numeric, logical(1))
    X <- df[, is_num, drop = FALSE]
  } else {
    X <- df[, feature_cols, drop = FALSE]
  }

  if (ncol(X) == 0) stop("No numeric columns found.")

  X_mat <- as.matrix(X)
  for (j in seq_len(ncol(X_mat))) {
    na_idx <- is.na(X_mat[, j])
    if (any(na_idx)) {
      X_mat[na_idx, j] <- stats::median(X_mat[, j], na.rm = TRUE)
    }
  }

  if (scale_data) {
    col_sds <- apply(X_mat, 2, stats::sd)
    keep_cols <- !is.na(col_sds) & col_sds > 0
    X_mat <- scale(X_mat[, keep_cols, drop = FALSE])
  }

  if (minPts >= nrow(X_mat)) stop("minPts must be smaller than n.")

  scores <- dbscan::lof(X_mat, minPts = minPts)
  scores[!is.finite(scores)] <- max(scores[is.finite(scores)], na.rm = TRUE)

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
    algorithm   = "LOF",
    params      = list(minPts = minPts, contamination = contamination, scale_data = scale_data),
    scores      = scores,
    threshold   = threshold,
    predictions = predictions,
    metrics     = metrics
  ))
}
