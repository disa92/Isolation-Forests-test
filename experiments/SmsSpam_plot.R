source("experiments/SmsSpam_experiment.R")

compute_pr_curve <- function(y_true, scores) {
  y <- as.integer(y_true)
  s <- as.numeric(scores)
  ord <- order(s, decreasing = TRUE)
  y <- y[ord]
  tp <- cumsum(y)
  fp <- cumsum(1L - y)
  total_pos <- sum(y)
  recall <- c(0, tp / total_pos)
  precision <- c(1, tp / (tp + fp))
  auc <- sum(diff(recall) * (precision[-1] + precision[-length(precision)]) / 2)
  list(recall = recall, precision = precision, auc = auc)
}

plot_sms_spam_results <- function(results = NULL,
                                  save_path = "experiments/sms_spam_pr_curve.png",
                                  width = 12,
                                  height = 6,
                                  dpi = 300) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Install 'ggplot2': install.packages('ggplot2')")
  }
  if (!requireNamespace("patchwork", quietly = TRUE)) {
    stop("Install 'patchwork': install.packages('patchwork')")
  }

  if (is.null(results)) {
    results <- run_sms_spam_experiment()
  }

  y <- results$y_true
  prevalence <- results$prevalence
  k_val <- results$params$k
  n_obs <- length(y)

  cols <- c(
    "Isolation Forest" = "#1f77b4",
    "kNN"              = "#d9822b",
    "LOF"              = "#3c8d40",
    "No-skill baseline" = "grey50"
  )

  build_panel <- function(suite, panel_title) {
    pr_if  <- compute_pr_curve(y, suite$isolation_forest$scores)
    pr_knn <- compute_pr_curve(y, suite$knn$scores)
    pr_lof <- compute_pr_curve(y, suite$lof$scores)

    lab_if  <- sprintf("Isolation Forest (PR-AUC = %.3f)", pr_if$auc)
    lab_knn <- sprintf("kNN (k=%d) (PR-AUC = %.3f)", k_val, pr_knn$auc)
    lab_lof <- sprintf("LOF (k=%d) (PR-AUC = %.3f)", k_val, pr_lof$auc)
    lab_bs  <- sprintf("No-skill baseline (%.3f)", prevalence)

    df <- rbind(
      data.frame(recall = pr_if$recall,  precision = pr_if$precision,  label = lab_if,  stringsAsFactors = FALSE),
      data.frame(recall = pr_knn$recall, precision = pr_knn$precision, label = lab_knn, stringsAsFactors = FALSE),
      data.frame(recall = pr_lof$recall, precision = pr_lof$precision, label = lab_lof, stringsAsFactors = FALSE)
    )

    color_map <- setNames(c("#1f77b4", "#d9822b", "#3c8d40", "grey50"), c(lab_if, lab_knn, lab_lof, lab_bs))
    linetype_map <- setNames(c("solid", "solid", "solid", "dashed"), c(lab_if, lab_knn, lab_lof, lab_bs))

    df_base <- data.frame(recall = c(0, 1), precision = c(prevalence, prevalence), label = lab_bs, stringsAsFactors = FALSE)
    df_all <- rbind(df, df_base)
    df_all$label <- factor(df_all$label, levels = c(lab_if, lab_knn, lab_lof, lab_bs))

    ggplot2::ggplot(df_all, ggplot2::aes(x = recall, y = precision, color = label, linetype = label)) +
      ggplot2::geom_line(linewidth = 0.85) +
      ggplot2::scale_color_manual(values = color_map) +
      ggplot2::scale_linetype_manual(values = linetype_map) +
      ggplot2::scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2), expand = c(0.01, 0)) +
      ggplot2::scale_y_continuous(limits = c(0, 1.02), breaks = seq(0, 1, 0.2), expand = c(0.01, 0)) +
      ggplot2::labs(title = panel_title, x = "Recall", y = "Precision", color = NULL, linetype = NULL) +
      ggplot2::theme_bw(base_size = 11) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(hjust = 0.5, size = 12),
        panel.grid.major = ggplot2::element_line(color = "grey90"),
        panel.grid.minor = ggplot2::element_blank(),
        legend.position = c(0.98, 0.98),
        legend.justification = c(1, 1),
        legend.background = ggplot2::element_rect(fill = ggplot2::alpha("white", 0.85), color = NA),
        legend.key.height = ggplot2::unit(0.45, "cm"),
        legend.text = ggplot2::element_text(size = 8.5)
      )
  }

  p1 <- build_panel(results$raw, "Raw text features")
  p2 <- build_panel(results$engineered, "Engineered features") +
    ggplot2::theme(axis.title.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_blank())

  main_title <- "Precision-Recall: Isolation Forest vs kNN vs LOF (SMS Spam Collection)"
  sub_title <- sprintf("Test set: %s messages | k = %d | spam prevalence = %.3f", format(n_obs, big.mark = ","), k_val, prevalence)

  combined <- (p1 | p2) +
    patchwork::plot_annotation(
      title = main_title,
      subtitle = sub_title,
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(hjust = 0.5, size = 14, face = "plain"),
        plot.subtitle = ggplot2::element_text(hjust = 0.5, size = 12, color = "grey20")
      )
    )

  if (!is.null(save_path)) {
    ggplot2::ggsave(save_path, plot = combined, width = width, height = height, dpi = dpi)
  }

  return(combined)
}
