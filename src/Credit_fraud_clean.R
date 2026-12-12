library(tidyverse)
library(here)

file_path <- here("datasets", "CreditcardCollection.tsv")

if (!file.exists(file_path)) {
  stop("File not found. Looked at: ", file_path)
}

credit <- read_tsv(file_path, show_col_types = FALSE)

cat("Raw rows:", nrow(credit), "\n")

credit_clean <- credit %>%
  drop_na() %>%
  distinct() %>%
  mutate(
    log_amount = log1p(Amount),
    hour = floor(Time / 3600) %% 24
  )

cat("Clean rows:", nrow(credit_clean), "\n")
cat("Rows removed:", nrow(credit) - nrow(credit_clean), "\n")

cat("\nClass counts (before):\n")
print(table(credit$Class))
cat("\nClass counts (after):\n")
print(table(credit_clean$Class))

cat("\nTotal missing values (should be 0):", sum(is.na(credit_clean)), "\n")
cat("Negative amounts (should be 0):", sum(credit_clean$Amount < 0), "\n")
cat("Zero amounts:", sum(credit_clean$Amount == 0), "\n")

credit_clean %>%
  group_by(Class) %>%
  summarise(
    n = n(),
    mean_amount = mean(Amount),
    median_amount = median(Amount),
    max_amount = max(Amount)
  ) %>%
  print()

y <- credit_clean$Class
X <- credit_clean %>%
  select(-Class, -Time, -Amount)

cat("\nX dimensions:", dim(X), "\n")

saveRDS(credit_clean, here("datasets", "credit_clean.rds"))
saveRDS(list(X = X, y = y), here("datasets", "credit_Xy.rds"))
