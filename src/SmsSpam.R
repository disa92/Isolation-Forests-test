library(tidyverse)
library(here)

# Point to datasets/SMSSpamCollection inside your main project folder
file_path <- here("datasets", "SMSSpamCollection")

if (file.exists(file_path)) {
  dataset <- read_tsv(file_path, col_names = c("label", "message"), quote = "")
  print(dataset)
  summary(dataset)
  problems(dataset)
} else {
  message("File not found. Looked at: ", file_path)
}

attributes(dataset)
               