source("src/algorithms/knn_anomaly.R")
source("src/algorithms/isolation_forest.R")
source("src/algorithms/lof_anomaly.R")
source("src/PredictiveMaintenance_clean.R")

run_predictive_maintenance_experiment <- function(path = "datasets/PredictiveMaintenance.csv",
                                                  k = 20,
                                                  minPts = 20,
                                                  ntrees = 200,
                                                  sample_size = "auto",
                                                  ndim = 1,
                                                  seed = 42) {
  prep <- preprocess_predictive_maintenance(path)
  y <- prep$y
  prevalence <- mean(y == 1, na.rm = TRUE)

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
    dataset = "PredictiveMaintenance",
    y_true = y,
    prevalence = prevalence,
    params = list(k = k, minPts = minPts, ntrees = ntrees, sample_size = sample_size, ndim = ndim, seed = seed),
    raw = run_suite(prep$raw_df, prep$raw_cols),
    engineered = run_suite(prep$engineered_df, prep$engineered_cols)
  )

  return(results)
}
