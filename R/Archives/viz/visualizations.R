# =============================================================================
# R/51_visualizations.R — Visualisations ggplot2 pour analyses cliniques
# =============================================================================
#
# EXPORTE   : theme_clinical, clinical_colors, plot_bar_ci, plot_boxplot,
#             plot_histogram, plot_forest, plot_correlation, plot_missing,
#             save_plot, combine_plots
# DÉPEND DE : R/02_errors.R (.rc_abort), R/01_logging.R (.msg) ;
#             Suggests : ggplot2, scales, rlang, dplyr, patchwork
# =============================================================================


# ---- 1. Th\u00e8me + palette --------------------------------------------------

#' Th\u00e8me ggplot2 pour publications cliniques
#'
#' @param base_size Taille de base du texte.
#' @param base_family Police de caract\u00e8res.
#' @return Objet `theme` ggplot2.
#' @export
theme_clinical <- function(base_size = 11, base_family = "") {
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.grid.major = ggplot2::element_line(color = "#E5E5E5", linewidth = 0.3),
      panel.grid.minor = ggplot2::element_blank(),

      axis.line   = ggplot2::element_line(color = "#333333", linewidth = 0.4),
      axis.ticks  = ggplot2::element_line(color = "#333333", linewidth = 0.3),
      axis.text   = ggplot2::element_text(color = "#333333"),
      axis.title  = ggplot2::element_text(color = "#333333", face = "bold"),

      plot.title    = ggplot2::element_text(face = "bold", hjust = 0,
                                            size = base_size * 1.2),
      plot.subtitle = ggplot2::element_text(color = "#666666", hjust = 0),
      plot.caption  = ggplot2::element_text(color = "#999999", hjust = 1,
                                            size = base_size * 0.8),
      legend.position = "bottom",
      legend.title    = ggplot2::element_text(face = "bold"),

      plot.margin = ggplot2::margin(10, 10, 10, 10)
    )
}


#' Palette de couleurs pour \u00e9tudes cliniques
#'
#' @param n Nombre de couleurs.
#' @param palette `"default"`, `"diverging"`, `"sequential"`.
#' @return Vecteur de couleurs hex.
#' @export
clinical_colors <- function(n = 6, palette = "default") {
  palettes <- list(
    default = c("#1F77B4", "#FF7F0E", "#2CA02C", "#D62728", "#9467BD",
                "#8C564B", "#E377C2", "#7F7F7F", "#BCBD22", "#17BECF"),
    diverging = c("#D73027", "#F46D43", "#FDAE61", "#FEE08B",
                  "#D9EF8B", "#A6D96A", "#66BD63", "#1A9850"),
    sequential = c("#EFF3FF", "#C6DBEF", "#9ECAE1", "#6BAED6",
                   "#4292C6", "#2171B5", "#084594")
  )

  pal <- palettes[[palette]] %||% palettes$default
  if (n <= length(pal)) pal[seq_len(n)]
  else grDevices::colorRampPalette(pal)(n)
}


# ---- 2. Graphiques descriptifs --------------------------------------------

#' Barres avec IC95%
#' @param data `data.frame`.
#' @param x Variable cat\u00e9gorielle.
#' @param y Variable num\u00e9rique.
#' @param fill Variable de groupement optionnelle.
#' @param title,xlab,ylab Titres.
#' @return Objet `ggplot`.
#' @export
plot_bar_ci <- function(data, x, y, fill = NULL,
                        title = NULL, xlab = NULL, ylab = NULL) {

  x_var    <- rlang::enquo(x)
  y_var    <- rlang::enquo(y)
  fill_var <- rlang::enquo(fill)

  if (rlang::quo_is_null(fill_var)) {
    summary_df <- data |>
      dplyr::group_by(!!x_var) |>
      dplyr::summarise(
        mean_y  = mean(!!y_var, na.rm = TRUE),
        se_y    = stats::sd(!!y_var, na.rm = TRUE) / sqrt(dplyr::n()),
        ci_low  = mean_y - 1.96 * se_y,
        ci_high = mean_y + 1.96 * se_y,
        .groups = "drop"
      )

    p <- ggplot2::ggplot(summary_df,
                         ggplot2::aes(x = !!x_var, y = mean_y)) +
      ggplot2::geom_col(fill = clinical_colors(1), alpha = 0.8, width = 0.7)

  } else {
    summary_df <- data |>
      dplyr::group_by(!!x_var, !!fill_var) |>
      dplyr::summarise(
        mean_y  = mean(!!y_var, na.rm = TRUE),
        se_y    = stats::sd(!!y_var, na.rm = TRUE) / sqrt(dplyr::n()),
        ci_low  = mean_y - 1.96 * se_y,
        ci_high = mean_y + 1.96 * se_y,
        .groups = "drop"
      )

    p <- ggplot2::ggplot(
      summary_df,
      ggplot2::aes(x = !!x_var, y = mean_y, fill = !!fill_var)
    ) +
      ggplot2::geom_col(position = ggplot2::position_dodge(0.8),
                        alpha = 0.8, width = 0.7) +
      ggplot2::scale_fill_manual(values = clinical_colors(
        dplyr::n_distinct(summary_df[[rlang::as_name(fill_var)]])
      ))
  }

  p +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = ci_low, ymax = ci_high),
      position  = ggplot2::position_dodge(0.8),
      width     = 0.2,
      linewidth = 0.5
    ) +
    ggplot2::labs(title = title, x = xlab, y = ylab) +
    theme_clinical()
}


#' Boxplot avec points individuels optionnels
#' @param data,x,y,fill Voir `plot_bar_ci()`.
#' @param show_points Afficher les points.
#' @param jitter_width Largeur du jitter.
#' @param title,xlab,ylab Titres.
#' @return Objet `ggplot`.
#' @export
plot_boxplot <- function(data, x, y, fill = NULL,
                         show_points = TRUE, jitter_width = 0.2,
                         title = NULL, xlab = NULL, ylab = NULL) {

  x_var    <- rlang::enquo(x)
  y_var    <- rlang::enquo(y)
  fill_var <- rlang::enquo(fill)

  if (rlang::quo_is_null(fill_var)) {
    p <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_var, y = !!y_var)) +
      ggplot2::geom_boxplot(fill = clinical_colors(1),
                            alpha = 0.6, outlier.shape = NA)
  } else {
    p <- ggplot2::ggplot(
      data,
      ggplot2::aes(x = !!x_var, y = !!y_var, fill = !!fill_var)
    ) +
      ggplot2::geom_boxplot(alpha = 0.6, outlier.shape = NA) +
      ggplot2::scale_fill_manual(values = clinical_colors(
        dplyr::n_distinct(data[[rlang::as_name(fill_var)]])
      ))
  }

  if (show_points) {
    p <- p + ggplot2::geom_jitter(width = jitter_width, height = 0,
                                  alpha = 0.5, size = 1.5)
  }

  p +
    ggplot2::labs(title = title, x = xlab, y = ylab) +
    theme_clinical()
}


#' Histogramme avec densit\u00e9 optionnelle
#' @param data,x,fill Voir `plot_bar_ci()`.
#' @param bins Nombre de bins.
#' @param show_density Superposer la courbe de densit\u00e9.
#' @param title,xlab,ylab Titres.
#' @return Objet `ggplot`.
#' @export
plot_histogram <- function(data, x, fill = NULL, bins = 30,
                           show_density = FALSE,
                           title = NULL, xlab = NULL, ylab = NULL) {

  x_var    <- rlang::enquo(x)
  fill_var <- rlang::enquo(fill)

  if (rlang::quo_is_null(fill_var)) {
    p <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_var)) +
      ggplot2::geom_histogram(bins = bins, fill = clinical_colors(1),
                              color = "white", alpha = 0.8)
  } else {
    p <- ggplot2::ggplot(data,
                         ggplot2::aes(x = !!x_var, fill = !!fill_var)) +
      ggplot2::geom_histogram(bins = bins, position = "identity",
                              color = "white", alpha = 0.6) +
      ggplot2::scale_fill_manual(values = clinical_colors(
        dplyr::n_distinct(data[[rlang::as_name(fill_var)]])
      ))
  }

  if (show_density) {
    p <- if (rlang::quo_is_null(fill_var)) {
      p + ggplot2::geom_density(
        ggplot2::aes(y = ggplot2::after_stat(count)),
        color = "#D62728", linewidth = 1
      )
    } else {
      p + ggplot2::geom_density(
        ggplot2::aes(y = ggplot2::after_stat(count), color = !!fill_var),
        linewidth = 1
      )
    }
  }

  p +
    ggplot2::labs(title = title, x = xlab, y = ylab) +
    theme_clinical()
}


# ---- 3. Graphiques cliniques sp\u00e9cialis\u00e9s -----------------------------

#' Forest plot (m\u00e9ta-analyse ou r\u00e9sultats multiples)
#'
#' @param data `data.frame` avec `name`, `estimate`, `ci_low`, `ci_high`.
#' @param null_value Valeur de r\u00e9f\u00e9rence (ligne verticale).
#' @param log_scale \u00c9chelle logarithmique.
#' @param title,xlab Titres.
#' @return Objet `ggplot`.
#' @export
plot_forest <- function(data, null_value = 1, log_scale = TRUE,
                        title = NULL, xlab = "Estimate (95% CI)") {

  required <- c("name", "estimate", "ci_low", "ci_high")
  if (!all(required %in% names(data))) {
    .rc_abort("data doit contenir: ", paste(required, collapse = ", "))
  }

  data$name <- factor(data$name, levels = rev(data$name))

  p <- ggplot2::ggplot(data, ggplot2::aes(x = estimate, y = name)) +
    ggplot2::geom_vline(xintercept = null_value, linetype = "dashed",
                        color = "#666666") +
    ggplot2::geom_errorbarh(
      ggplot2::aes(xmin = ci_low, xmax = ci_high),
      height = 0.2, linewidth = 0.7
    ) +
    ggplot2::geom_point(size = 3, color = clinical_colors(1)) +
    ggplot2::labs(title = title, x = xlab, y = NULL) +
    theme_clinical() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      axis.line.y        = ggplot2::element_blank(),
      axis.ticks.y       = ggplot2::element_blank()
    )

  if (log_scale) p <- p + ggplot2::scale_x_log10()
  p
}


#' Matrice de corr\u00e9lation
#'
#' @param data `data.frame` avec variables num\u00e9riques.
#' @param vars Variables \u00e0 inclure (`NULL` = toutes num\u00e9riques).
#' @param method `"pearson"`, `"spearman"`, `"kendall"`.
#' @param title Titre.
#' @return Objet `ggplot`.
#' @export
plot_correlation <- function(data, vars = NULL, method = "pearson", title = NULL) {
  if (is.null(vars)) vars <- names(data)[sapply(data, is.numeric)]

  cor_mat <- stats::cor(data[vars], use = "pairwise.complete.obs", method = method)

  cor_df <- as.data.frame(as.table(cor_mat))
  names(cor_df) <- c("Var1", "Var2", "Correlation")
  cor_df <- cor_df[as.numeric(cor_df$Var1) >= as.numeric(cor_df$Var2), ]

  ggplot2::ggplot(cor_df,
                  ggplot2::aes(x = Var1, y = Var2, fill = Correlation)) +
    ggplot2::geom_tile(color = "white") +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", Correlation)),
                       size = 3, color = "white") +
    ggplot2::scale_fill_gradient2(
      low = "#D73027", mid = "white", high = "#1A9850",
      midpoint = 0, limits = c(-1, 1)
    ) +
    ggplot2::labs(title = title, x = NULL, y = NULL) +
    theme_clinical() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      panel.grid  = ggplot2::element_blank()
    ) +
    ggplot2::coord_fixed()
}


#' R\u00e9sum\u00e9 graphique des donn\u00e9es manquantes
#'
#' @param data `data.frame`.
#' @param vars Variables \u00e0 analyser (`NULL` = toutes).
#' @param sort_by `"name"`, `"pct_missing"`, `"none"`.
#' @param threshold Seuil pour colorer en rouge (proportion).
#' @param title Titre.
#' @return Objet `ggplot`.
#' @export
plot_missing <- function(data, vars = NULL, sort_by = "pct_missing",
                         threshold = 0.1, title = "Missing Data Summary") {

  if (is.null(vars)) vars <- names(data)

  missing_df <- data.frame(
    variable    = vars,
    pct_missing = sapply(data[vars], function(x) mean(is.na(x))),
    n_missing   = sapply(data[vars], function(x) sum(is.na(x))),
    n_total     = nrow(data),
    stringsAsFactors = FALSE
  )

  if (sort_by == "pct_missing") {
    missing_df <- missing_df[order(missing_df$pct_missing, decreasing = TRUE), ]
  } else if (sort_by == "name") {
    missing_df <- missing_df[order(missing_df$variable), ]
  }

  missing_df$variable        <- factor(missing_df$variable,
                                       levels = rev(missing_df$variable))
  missing_df$above_threshold <- missing_df$pct_missing > threshold

  ggplot2::ggplot(
    missing_df,
    ggplot2::aes(x = pct_missing, y = variable, fill = above_threshold)
  ) +
    ggplot2::geom_col(alpha = 0.8) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%d/%d", n_missing, n_total)),
      hjust = -0.1, size = 3
    ) +
    ggplot2::scale_fill_manual(
      values = c("FALSE" = clinical_colors(1), "TRUE" = "#D62728"),
      guide  = "none"
    ) +
    ggplot2::scale_x_continuous(
      labels = scales::percent_format(accuracy = 1),
      expand = ggplot2::expansion(mult = c(0, 0.15))
    ) +
    ggplot2::geom_vline(xintercept = threshold, linetype = "dashed",
                        color = "#D62728") +
    ggplot2::labs(title = title, x = "% Missing", y = NULL) +
    theme_clinical() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}


