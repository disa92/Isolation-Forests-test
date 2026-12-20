source("experiments/Predictive Maintainance_experiment.R")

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

plot_predictive_maintenance_results <- function(results = NULL,
                                                save_path = "experiments/predictive_maintenance_pr_curve.png",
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
    results <- run_predictive_maintenance_experiment()
  }

  y <- results$y_true
  prevalence <- results$prevalence
  k_val <- results$params$k

  color_vals <- c(
    "Isolation Forest" = "#2c7bb6",
    "kNN"              = "#d96b27",
    "LOF"              = "#41a845"
  )

  build_panel <- function(suite, panel_title) {
    pr_if  <- compute_pr_curve(y, suite$isolation_forest$scores)
    pr_knn <- compute_pr_curve(y, suite$knn$scores)
    pr_lof <- compute_pr_curve(y, suite$lof$scores)

    df <- rbind(
      data.frame(recall = pr_if$recall,  precision = pr_if$precision,  algo = "Isolation Forest", stringsAsFactors = FALSE),
      data.frame(recall = pr_knn$recall, precision = pr_knn$precision, algo = "kNN",              stringsAsFactors = FALSE),
      data.frame(recall = pr_lof$recall, precision = pr_lof$precision, algo = "LOF",              stringsAsFactors = FALSE)
    )
    df$algo <- factor(df$algo, levels = c("Isolation Forest", "kNN", "LOF"))

    ann_df <- data.frame(
      x = 0.99,
      y = c(0.96, 0.89, 0.82),
      label = c(
        sprintf("Isolation Forest: %.3f", pr_if$auc),
        sprintf("kNN: %.3f", pr_knn$auc),
        sprintf("LOF: %.3f", pr_lof$auc)
      ),
      algo = factor(c("Isolation Forest", "kNN", "LOF"), levels = c("Isolation Forest", "kNN", "LOF")),
      stringsAsFactors = FALSE
    )

    ggplot2::ggplot(df, ggplot2::aes(x = recall, y = precision, color = algo)) +
      ggplot2::geom_hline(yintercept = prevalence, linetype = "dashed", color = "grey45", linewidth = 0.6) +
      ggplot2::geom_line(linewidth = 0.8) +
      ggplot2::geom_text(
        data = ann_df,
        ggplot2::aes(x = x, y = y, label = label, color = algo),
        hjust = 1,
        size = 3.6,
        show.legend = FALSE
      ) +
      ggplot2::scale_color_manual(values = color_vals) +
      ggplot2::scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
      ggplot2::scale_y_continuous(limits = c(0, 1.02), breaks = seq(0, 1, 0.25)) +
      ggplot2::labs(title = panel_title, x = "Recall", y = "Precision", color = NULL) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(hjust = 0.5, size = 11),
        panel.grid.minor = ggplot2::element_blank()
      )
  }

  p1 <- build_panel(results$raw, "Raw features")
  p2 <- build_panel(results$engineered, "Engineered features") +
    ggplot2::theme(axis.title.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_blank())

  combined <- (p1 | p2) +
    patchwork::plot_layout(guides = "collect") +
    patchwork::plot_annotation(
      title = "Precision-recall: Isolation Forest vs kNN vs LOF (AI4I 2020)",
      subtitle = sprintf("PR-AUC shown in each panel; dashed line = no-skill baseline (%.3f); k = %d", prevalence, k_val),
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(size = 14, face = "plain"),
        plot.subtitle = ggplot2::element_text(size = 11, color = "grey25")
      )
    ) &
    ggplot2::theme(legend.position = "bottom")

  if (!is.null(save_path)) {
    ggplot2::ggsave(save_path, plot = combined, width = width, height = height, dpi = dpi)
  }

  return(combined)
}
