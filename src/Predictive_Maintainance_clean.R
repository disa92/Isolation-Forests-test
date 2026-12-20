load_predictive_maintenance_raw <- function(path = "datasets/PredictiveMaintenance.csv") {
  read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
}

preprocess_predictive_maintenance <- function(path = "datasets/PredictiveMaintenance.csv") {
  raw <- load_predictive_maintenance_raw(path)
  df <- raw

  df$Type_L <- as.integer(df$Type == "L")
  df$Type_M <- as.integer(df$Type == "M")
  df$Type_H <- as.integer(df$Type == "H")

  raw_cols <- c(
    "Type_L", "Type_M", "Type_H",
    "Air temperature [K]",
    "Process temperature [K]",
    "Rotational speed [rpm]",
    "Torque [Nm]",
    "Tool wear [min]"
  )

  df$`Power` <- df$`Torque [Nm]` * df$`Rotational speed [rpm]`
  df$`Temperature Diff` <- df$`Process temperature [K]` - df$`Air temperature [K]`
  df$`Torque Wear` <- df$`Tool wear [min]` * df$`Torque [Nm]`

  eng_cols <- c(raw_cols, "Power", "Temperature Diff", "Torque Wear")

  target <- as.integer(df$`Machine failure`)

  list(
    raw_df = df[, raw_cols, drop = FALSE],
    engineered_df = df[, eng_cols, drop = FALSE],
    y = target,
    raw_cols = raw_cols,
    engineered_cols = eng_cols
  )
}
