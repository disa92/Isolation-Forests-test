db_numeric_matrix <- function(X) {
  if (is.data.frame(X)) {
    keep <- vapply(X, function(col) is.numeric(col) || is.logical(col), logical(1))
    if (!any(keep)) stop("X has no numeric or logical columns.")
    if (!all(keep)) {
      message("Ignoring non-numeric columns: ",
              paste(names(X)[!keep], collapse = ", "))
    }
    X <- as.matrix(X[, keep, drop = FALSE])
  }
  if (!is.numeric(X) && !is.logical(X)) stop("X must be numeric.")
  X <- matrix(as.numeric(X), nrow = nrow(X), ncol = ncol(X),
              dimnames = dimnames(X))
  if (anyNA(X)) stop("X contains missing values. Remove or impute them first.")
  X
}

db_pass <- function(A, B, k, core_idx = NULL, chunk_size = 1000) {
  n <- nrow(A)
  kd <- numeric(n)
  d_core <- rep(NA_real_, n)
  b_sq <- rowSums(B^2)

  for (start in seq(1, n, by = chunk_size)) {
    rows <- start:min(n, start + chunk_size - 1)
    a <- A[rows, , drop = FALSE]
    d2 <- outer(rowSums(a^2), b_sq, "+") - 2 * tcrossprod(a, B)
    D <- sqrt(pmax(d2, 0))
    kd[rows] <- apply(D, 1, function(r) sort.int(r, partial = k)[k])
    if (!is.null(core_idx)) {
      d_core[rows] <- apply(D[, core_idx, drop = FALSE], 1, min)
    }
  }

  list(kd = kd, d_core = d_core)
}

dbscan_fit <- function(X, eps = NULL, min_pts = NULL, eps_quantile = 0.95,
                       chunk_size = 1000) {
  M <- db_numeric_matrix(X)
  n <- nrow(M)
  if (n < 2) stop("X needs at least 2 rows.")

  center <- colMeans(M)
  spread <- apply(M, 2, sd)
  keep <- which(spread > 0)
  if (length(keep) == 0) stop("All columns are constant.")

  M <- sweep(sweep(M[, keep, drop = FALSE], 2, center[keep]), 2, spread[keep], "/")

  if (is.null(min_pts)) min_pts <- max(4, 2 * ncol(M))
  min_pts <- min(min_pts, n)

  kd <- db_pass(M, M, min_pts, NULL, chunk_size)$kd
  if (is.null(eps)) eps <- unname(quantile(kd, eps_quantile))

  core_idx <- which(kd <= eps)
  if (length(core_idx) == 0) {
    stop("No core points found. Increase eps or lower min_pts.")
  }

  list(train = M, core = core_idx, eps = eps, min_pts = min_pts,
       center = center[keep], spread = spread[keep], keep = keep,
       columns = colnames(M), chunk_size = chunk_size)
}

dbscan_score <- function(model, X) {
  if (is.data.frame(X) && !is.null(model$columns) &&
      all(model$columns %in% names(X))) {
    X <- X[, model$columns, drop = FALSE]
  }
  M <- db_numeric_matrix(X)
  if (!is.null(model$columns) && !is.null(colnames(M)) &&
      all(model$columns %in% colnames(M))) {
    M <- M[, model$columns, drop = FALSE]
  } else {
    M <- M[, model$keep, drop = FALSE]
  }

  M <- sweep(sweep(M, 2, model$center), 2, model$spread, "/")
  res <- db_pass(M, model$train, model$min_pts, model$core, model$chunk_size)

  res$d_core + 1e-6 * res$kd
}

run_dbscan <- function(X, eps = NULL, min_pts = NULL, eps_quantile = 0.95,
                       chunk_size = 1000) {
  model <- dbscan_fit(X, eps, min_pts, eps_quantile, chunk_size)
  dbscan_score(model, X)
}
