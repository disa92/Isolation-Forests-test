library(tidyverse)
library(here)

library(tidyverse)
library(here)

prep_credit_fraud <- function(file_path = here("datasets", "creditcard.csv")) {
  if (!file.exists(file_path)) {
    stop("File not found. Looked at: ", file_path)
  }
  
  dataset <- read_csv(file_path, show_col_types = FALSE)
  y <- dataset$Class
  X <- dataset[, !(names(dataset) %in% c("Class", "Time"))]
  X$Amount <- log1p(X$Amount)
  
  list(X = X, y = y)
}


# Inspect the output
dim(cf_data$X)
head(cf_data$X, 3)
table(cf_data$y)

