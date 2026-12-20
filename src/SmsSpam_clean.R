library(tm)
library(Matrix)
library(irlba)

set.seed(42)

raw <- read.delim(
  "datasets/SMSSpamCollection",
  header = FALSE,
  sep = "\t",
  quote = "",
  comment.char = "",
  stringsAsFactors = FALSE,
  col.names = c("label", "text"),
  encoding = "UTF-8"
)

df <- raw
df$label <- tolower(trimws(df$label))
df$text <- iconv(df$text, "UTF-8", "UTF-8", sub = " ")
df$text <- trimws(df$text)
df <- df[df$label %in% c("ham", "spam") & !is.na(df$text) & nzchar(df$text), ]
rownames(df) <- NULL

df$y <- as.integer(df$label == "spam")

df$msg_length <- nchar(df$text)
df$word_count <- lengths(strsplit(df$text, "\\s+"))
df$n_digits <- nchar(gsub("[^0-9]", "", df$text))
df$n_capitals <- nchar(gsub("[^A-Z]", "", df$text))
df$n_currency <- lengths(regmatches(df$text, gregexpr("\\$|£", df$text)))
df$n_links <- lengths(regmatches(
  df$text,
  gregexpr("(https?://|www\\.)\\S+|\\b[a-z0-9-]+\\.(com|co\\.uk|net|org|info)\\b", df$text, ignore.case = TRUE, perl = TRUE)
))
df$n_long_numbers <- lengths(regmatches(df$text, gregexpr("[0-9]{5,}", df$text)))

feature_cols <- c("msg_length", "word_count", "n_digits", "n_capitals",
                  "n_currency", "n_links", "n_long_numbers")

clean_text <- function(x) {
  x <- tolower(x)
  x <- gsub("(https?://|www\\.)\\S+", " ", x, perl = TRUE)
  x <- gsub("[^a-z\\s]", " ", x, perl = TRUE)
  x <- removeWords(x, stopwords("en"))
  x <- stripWhitespace(x)
  trimws(x)
}

df$clean_text <- clean_text(df$text)

idx_train <- sort(unlist(lapply(split(seq_len(nrow(df)), df$y), function(i) {
  sample(i, floor(0.75 * length(i)))
})))
train <- df[idx_train, ]
test <- df[-idx_train, ]

build_counts <- function(txt) {
  corp <- VCorpus(VectorSource(txt))
  d <- DocumentTermMatrix(corp, control = list(wordLengths = c(2, Inf)))
  sparseMatrix(i = d$i, j = d$j, x = d$v, dims = dim(d), dimnames = dimnames(d))
}

align_columns <- function(m, vocab) {
  out <- sparseMatrix(i = integer(0), j = integer(0), x = numeric(0),
                      dims = c(nrow(m), length(vocab)),
                      dimnames = list(NULL, vocab))
  common <- intersect(colnames(m), vocab)
  out[, common] <- m[, common, drop = FALSE]
  out
}

counts_train <- build_counts(train$clean_text)
doc_freq <- colSums(counts_train > 0)
vocab <- names(doc_freq)[doc_freq >= 3]
counts_train <- counts_train[, vocab, drop = FALSE]
counts_test <- align_columns(build_counts(test$clean_text), vocab)

idf <- log(nrow(counts_train) / doc_freq[vocab])

to_tfidf <- function(m) {
  rs <- rowSums(m)
  rs[rs == 0] <- 1
  m <- Diagonal(x = 1 / rs) %*% m %*% Diagonal(x = as.numeric(idf))
  nr <- sqrt(rowSums(m^2))
  nr[nr == 0] <- 1
  Diagonal(x = 1 / nr) %*% m
}

tfidf_train <- to_tfidf(counts_train)
tfidf_test <- to_tfidf(counts_test)

k <- 50
sv <- irlba(tfidf_train, nv = k, nu = 0)

svd_train <- as.matrix(tfidf_train %*% sv$v)
svd_test <- as.matrix(tfidf_test %*% sv$v)
colnames(svd_train) <- colnames(svd_test) <- paste0("svd_", seq_len(k))

mu <- colMeans(train[, feature_cols])
sdv <- apply(train[, feature_cols], 2, sd)
sdv[sdv == 0] <- 1

eng_train <- scale(train[, feature_cols], center = mu, scale = sdv)
eng_test <- scale(test[, feature_cols], center = mu, scale = sdv)

make_set <- function(y, ...) {
  data.frame(y = y, do.call(cbind, list(...)), check.names = FALSE)
}

sms_data <- list(
  raw_text = list(
    train = make_set(train$y, svd_train),
    test = make_set(test$y, svd_test)
  ),
  engineered = list(
    train = make_set(train$y, eng_train),
    test = make_set(test$y, eng_test)
  ),
  combined = list(
    train = make_set(train$y, svd_train, eng_train),
    test = make_set(test$y, svd_test, eng_test)
  ),
  prevalence = mean(df$y)
)

dir.create("datasets/processed", showWarnings = FALSE, recursive = TRUE)

saveRDS(sms_data, "datasets/processed/sms_spam_processed.rds")

for (set_name in c("raw_text", "engineered", "combined")) {
  for (split_name in c("train", "test")) {
    write.csv(
      sms_data[[set_name]][[split_name]],
      sprintf("datasets/processed/sms_%s_%s.csv", set_name, split_name),
      row.names = FALSE
    )
  }
}
