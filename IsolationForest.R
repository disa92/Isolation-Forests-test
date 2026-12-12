c_factor <- function(n) {
  ifelse(n <= 1, 0,
         ifelse(n == 2, 1,
                2 * (log(n - 1) + 0.5772156649) - 2 * (n - 1) / n))
}

as_numeric_matrix <- function(X) {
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

build_tree <- function(M, depth, max_depth) {
  n <- nrow(M)
  if (depth >= max_depth || n <= 1) return(list(leaf = TRUE, size = n))

  col_min <- apply(M, 2, min)
  col_max <- apply(M, 2, max)
  usable <- which(col_max > col_min)
  if (length(usable) == 0) return(list(leaf = TRUE, size = n))

  q <- usable[sample.int(length(usable), 1)]
  p <- runif(1, col_min[q], col_max[q])
  go_left <- M[, q] < p
  if (!any(go_left) || all(go_left)) return(list(leaf = TRUE, size = n))

  list(
    leaf = FALSE,
    feature = q,
    split = p,
    left = build_tree(M[go_left, , drop = FALSE], depth + 1, max_depth),
    right = build_tree(M[!go_left, , drop = FALSE], depth + 1, max_depth)
  )
}

tree_path_lengths <- function(node, M, idx, depth, out) {
  if (length(idx) == 0) return(out)
  if (node$leaf) {
    out[idx] <- depth + c_factor(node$size)
    return(out)
  }
  go_left <- M[idx, node$feature] < node$split
  out <- tree_path_lengths(node$left, M, idx[go_left], depth + 1, out)
  out <- tree_path_lengths(node$right, M, idx[!go_left], depth + 1, out)
  out
}

iforest_fit <- function(X, num_trees = 100, sample_size = 256,
                        max_depth = NULL, seed = NULL) {
  M <- as_numeric_matrix(X)
  if (nrow(M) < 2) stop("X needs at least 2 rows.")
  if (!is.null(seed)) set.seed(seed)

  psi <- min(sample_size, nrow(M))
  if (is.null(max_depth)) max_depth <- ceiling(log2(psi))

  trees <- vector("list", num_trees)
  for (i in seq_len(num_trees)) {
    rows <- sample.int(nrow(M), psi)
    trees[[i]] <- build_tree(M[rows, , drop = FALSE], 0, max_depth)
  }

  list(trees = trees, sample_size = psi, columns = colnames(M))
}

iforest_score <- function(model, X) {
  if (is.data.frame(X) && !is.null(model$columns) &&
      all(model$columns %in% names(X))) {
    X <- X[, model$columns, drop = FALSE]
  }
  M <- as_numeric_matrix(X)

  total <- numeric(nrow(M))
  for (tree in model$trees) {
    total <- total + tree_path_lengths(tree, M, seq_len(nrow(M)), 0,
                                       numeric(nrow(M)))
  }
  mean_path <- total / length(model$trees)

  2^(-mean_path / c_factor(model$sample_size))
}

run_iforest <- function(X, num_trees = 100, sample_size = 256,
                        max_depth = NULL, seed = 42) {
  model <- iforest_fit(X, num_trees, sample_size, max_depth, seed)
  iforest_score(model, X)
}
