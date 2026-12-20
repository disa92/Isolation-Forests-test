source("src/algorithms/knn_anomaly.R")
source("src/algorithms/isolation_forest.R")
source("src/algorithms/lof_anomaly.R")
source("src/Credit_fraud_clean.R")

run_credit_fraud_experiment <- function(path = "datasets/CreditcardCollection.tsv",
                                        max_rows = NULL,
                                        k = 20,
                                        minPts = 20,
                                        ntrees = 200,
                                        sample_size = "auto",
                                        ndim = 1,
                                        seed = 42) {
  prep <- preprocess_credit_fraud(path, max_rows = max_rows, seed = seed)
  y <- prep$y
  prevalence <- if (!is.null(y)) mean(y == 1, na.rm = TRUE) else 0.05

  run_suite <- function(df, cols) {
    list(
      isolation_forest = run_isolation_forest(
        data = df,
        feature_cols = cols,
        ntrees = ntrees,
        sample_size = sample_size,
        ndim = ndim,
        contamination = prevalence,
        seed = seed,
        y_true = y,
        positive_class = 1
      ),
      knn = run_knn_anomaly(
        data = df,
        feature_cols = cols,
        k = k,
        contamination = prevalence,
        scale_data = TRUE,
        y_true = y,
        positive_class = 1
      ),
      lof = run_lof_anomaly(
        data = df,
        feature_cols = cols,
        minPts = minPts,
        contamination = prevalence,
        scale_data = TRUE,
        y_true = y,
        positive_class = 1
      )
    )
  }

  results <- list(
    dataset = "CreditcardCollection",
    y_true = y,
    prevalence = prevalence,
    params = list(max_rows = max_rows, k = k, minPts = minPts, ntrees = ntrees, sample_size = sample_size, ndim = ndim, seed = seed),
    raw = run_suite(prep$raw_df, prep$raw_cols),
    engineered = run_suite(prep$engineered_df, prep$engineered_cols)
  )

  return(results)
}
```[cite: 32, 33, 34]
