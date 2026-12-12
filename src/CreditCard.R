library(tidyverse)
library(here)

# Point to datasets/CreditcardCollection.tsv
file_path <- here("datasets", "CreditcardCollection.tsv")

if (file.exists(file_path)) {
  # This file has a header row, so read_tsv() uses it for the column names
  credit <- read_tsv(file_path, show_col_types = FALSE)

  glimpse(credit)
  print(credit)
  summary(credit)
  problems(credit)

  # Class: 0 = normal transaction, 1 = fraud
  print(table(credit$Class))
} else {
  message("File not found. Looked at: ", file_path)
}
