load_credit_fraud_raw <- function(path = "datasets/CreditcardCollection.tsv") {
  read.delim(path, sep = "\t", stringsAsFactors = FALSE, check.names = FALSE)
}

preprocess_credit_fraud <- function(path = "datasets/CreditcardCollection.tsv",
                                    max_rows = NULL,
                                    seed = 42) {
  raw <- load_credit_fraud_raw(path)

  if (!is.null(max_rows) && max_rows < nrow(raw)) {
    set.seed(seed)
    idx <- sort(sample(seq_len(nrow(raw)), size = max_rows))
    df <- raw[idx, , drop = FALSE]
  } else {
    df <- raw
  }

  target_col <- intersect(c("Class", "class", "is_fraud", "label"), names(df))[1]
  target <- if (!is.na(target_col)) as.integer(df[[target_col]]) else NULL

  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  raw_cols <- setdiff(num_cols, c(target_col, "id", "ID"))

  X_raw <- df[, raw_cols, drop = FALSE]
  for (j in seq_len(ncol(X_raw))) {
    na_idx <- is.na(X_raw[[j]])
    if (any(na_idx)) {
      X_raw[[j]][na_idx] <- stats::median(X_raw[[j]], na.rm = TRUE)
    }
  }

  X_eng <- X_raw
  v_cols <- grep("^V[0-9]+$", names(X_raw), value = TRUE)

  if (length(v_cols) > 0) {
    v_mat <- as.matrix(X_raw[, v_cols, drop = FALSE])
    X_eng$V_mean <- rowMeans(v_mat)
    X_eng$V_sd <- apply(v_mat, 1, stats::sd)
    X_eng$V_abs_mean <- rowMeans(abs(v_mat))
  }

  if ("Amount" %in% names(X_raw)) {
    X_eng$Amount_log1p <- log1p(pmax(X_raw$Amount, 0))
    if ("Time" %in% names(X_raw)) {
      X_eng$Amount_per_Time <- X_raw$Amount / (abs(X_raw$Time) + 1)
    }
    if (length(v_cols) > 0) {
      X_eng$Amount_to_Vabs <- X_raw$Amount / (X_eng$V_abs_mean + 1e-6)
    }
  }

  list(
    raw_df = X_raw,
    engineered_df = X_eng,
    y = target,
    raw_cols = names(X_raw),
    engineered_cols = names(X_eng)
  )
}
```[cite: 32, 33, 34]
