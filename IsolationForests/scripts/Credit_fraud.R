library(tidyverse)
library(here)

file_path <- here("datasets", "creditcard.csv")

if (file.exists(file_path)) {
  dataset <- read.csv(file_path, quote = "")
  print(dataset)
  summary(dataset)
  problems(dataset)
} else {
  message("File not found. Looked at: ", file_path)
}

