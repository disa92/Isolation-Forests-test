load_sms_spam_raw <- function(path = "datasets/SMSSpamCollection") {
  read.delim(
    path,
    sep = "\t",
    header = FALSE,
    quote = "",
    stringsAsFactors = FALSE,
    col.names = c("label", "text")
  )
}

preprocess_sms_spam <- function(path = "datasets/SMSSpamCollection",
                                n_svd = 20,
                                max_vocab = 2000,
                                min_doc_freq = 2) {
  raw <- load_sms_spam_raw(path)
  text <- raw$text
  y <- as.integer(raw$label == "spam")

  tokens_list <- strsplit(tolower(text), "[^a-z0-9]+")
  tokens_list <- lapply(tokens_list, function(tok) tok[nzchar(tok)])

  all_terms <- unique(unlist(lapply(tokens_list, unique)))
  doc_freq <- tabulate(match(unlist(lapply(tokens_list, unique)), all_terms), nbins = length(all_terms))
  keep_idx <- which(doc_freq >= min_doc_freq)

  if (length(keep_idx) > max_vocab) {
    top_order <- order(doc_freq[keep_idx], decreasing = TRUE)[seq_len(max_vocab)]
    keep_idx <- keep_idx[top_order]
  }

  vocab <- all_terms[keep_idx]
  df_vec <- doc_freq[keep_idx]
  n_docs <- length(text)
  idf <- log((n_docs + 1) / (df_vec + 1)) + 1

  tf_mat <- matrix(0, nrow = n_docs, ncol = length(vocab))
  for (i in seq_len(n_docs)) {
    m <- match(tokens_list[[i]], vocab)
    m <- m[!is.na(m)]
    if (length(m) > 0) {
      tab <- tabulate(m, nbins = length(vocab))
      tf_mat[i, ] <- tab / length(m)
    }
  }

  tfidf_mat <- sweep(tf_mat, 2, idf, "*")
  k_svd <- min(n_svd, nrow(tfidf_mat) - 1L, ncol(tfidf_mat))
  sv <- svd(tfidf_mat, nu = k_svd, nv = 0)
  svd_mat <- sweep(sv$u, 2, sv$d[seq_len(k_svd)], "*")
  colnames(svd_mat) <- paste0("SVD_", seq_len(k_svd))
  raw_df <- as.data.frame(svd_mat)

  char_len <- nchar(text)
  word_count <- vapply(tokens_list, length, integer(1))
  digit_count <- nchar(gsub("[^0-9]", "", text))
  capital_count <- nchar(gsub("[^A-Z]", "", text))
  currency_count <- nchar(gsub("[^$£]", "", text))

  link_matches <- gregexpr("https?://\\S+|www\\.\\S+", text, ignore.case = TRUE)
  link_count <- vapply(link_matches, function(x) sum(x > 0), integer(1))

  long_num_matches <- gregexpr("[0-9]{5,}", text)
  long_num_count <- vapply(long_num_matches, function(x) sum(x > 0), integer(1))

  eng_extra <- data.frame(
    msg_length = char_len,
    word_count = word_count,
    digit_count = digit_count,
    capital_count = capital_count,
    currency_count = currency_count,
    link_count = link_count,
    long_num_count = long_num_count
  )

  engineered_df <- cbind(raw_df, eng_extra)

  list(
    raw_df = raw_df,
    engineered_df = engineered_df,
    y = y,
    raw_cols = names(raw_df),
    engineered_cols = names(engineered_df)
  )
}
