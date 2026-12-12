library(tidyverse)
library(here)

file_path <- here("datasets", "SMSSpamCollection")

dataset <- read_tsv(
  file_path,
  col_names = c("label", "message"),
  quote = "",
  show_col_types = FALSE
)

cat("Raw rows:", nrow(dataset), "\n")

dataset_clean <- dataset %>%
  mutate(
    label = factor(label, levels = c("ham", "spam")),

    # Features first, computed on the raw text before it is changed
    n_chars    = str_length(message),
    caps_ratio = str_count(message, "[A-Z]") / pmax(n_chars, 1),
    n_digits   = str_count(message, "[0-9]"),
    has_url    = str_detect(message, regex("http|www\\.", ignore_case = TRUE)),
    has_money  = str_detect(message, "[\u00a3$\u20ac]"),

    message = str_replace_all(message, "&amp;", "&"),
    message = str_replace_all(message, "&lt;", "<"),
    message = str_replace_all(message, "&gt;", ">"),

    message = str_replace_all(message, "<#>", " numtoken "),
    message = str_replace_all(message, "(?i)<url>", " urltoken "),

    message = str_replace_all(message, "\ufffd", "'"),

    message = str_replace_all(message, "(?i)(https?://|www\\.)\\S+", " urltoken "),
    message = str_replace_all(message, "[\u00a3$\u20ac]\\s?\\d+([.,]\\d+)*", " moneytoken "),
    message = str_replace_all(message, "\\d{5,}", " numtoken "),

    # Normalize
    message = str_to_lower(message),
    message = str_squish(message)
  ) %>%
  filter(!is.na(label), message != "") %>%
  distinct(label, message, .keep_all = TRUE)

cat("Clean rows:", nrow(dataset_clean), "\n")
cat("Rows removed:", nrow(dataset) - nrow(dataset_clean), "\n")
print(table(dataset_clean$label))

conflicts <- dataset_clean %>%
  count(message) %>%
  filter(n > 1)
cat("Messages labelled both ham and spam:", nrow(conflicts), "\n")

saveRDS(dataset_clean, here("datasets", "spam_clean.rds"))
