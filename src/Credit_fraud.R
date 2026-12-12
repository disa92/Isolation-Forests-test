library(tidyverse)
library(here)

prep_credit_fraud <- function(file_path = here("datasets", "CreditcardCollection.tsv")) {
  if (!file.exists(file_path)) {
    stop("File not found. Looked at: ", file_path)
  }

  dataset <- read_tsv(file_path, show_col_types = FALSE) %>%
    drop_na() %>%   # remove missing values
    distinct()      # remove exact duplicates, before splitting X and y

  y <- dataset$Class
  X <- dataset %>%
    select(-Class, -Time) %>%
    mutate(Amount = log1p(Amount))

  list(X = X, y = y)
}

# Inspect the output
cf_data <- prep_credit_fraud()
dim(cf_data$X)
head(cf_data$X, 3)
table(cf_data$y)
