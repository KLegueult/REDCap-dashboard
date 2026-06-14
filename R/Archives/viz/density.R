# =============================================================================
# R/54_quack_density.R — Densité avec remplissage progressif par écart-type
# =============================================================================
#
# EXPORTE   : quack_density
# DÉPEND DE : ggplot2, dplyr, tibble, purrr, summarytools
# =============================================================================


#' Densité avec remplissage progressif selon l'écart à la moyenne
#'
#' Trace la densité empirique d'une variable numérique avec un remplissage
#' dont l'opacité décroît par paliers d'un écart-type autour de la moyenne.
#' Superpose la densité normale théorique (pointillés bleus) et les lignes
#' moyenne (continue) / médiane (pointillée).
#'
#' @param dataset Un `data.frame` ou `data.table`.
#' @param var Nom de la variable numérique.
#' @param ylim Limites Y optionnelles (ex. `c(0, 0.05)`).
#' @return Un objet `ggplot`.
#' @export
quack_density <- function(dataset, var, ylim = NULL) {

  color_fill   <- "#f04e28"
  color_mean   <- "#333"
  color_median <- "#000"

  x <- dataset[[var]]
  x <- x[!is.na(x)]
  d <- stats::density(x)

  mu     <- mean(x)
  med    <- stats::median(x)
  sd_val <- stats::sd(x)

  df <- data.frame(
    x       = d$x,
    y       = d$y,
    sd_band = floor(abs((d$x - mu) / sd_val))
  )
  df$sd_band <- pmin(df$sd_band, 3)

  alpha_levels <- c("0" = 0.8, "1" = 0.6, "2" = 0.3, "3" = 0.1)
  df$alpha <- as.numeric(alpha_levels[as.character(df$sd_band)])

  # Polygones segment-par-segment pour faire varier l'alpha en continu
  poly_df <- purrr::map_dfr(seq_len(nrow(df) - 1), function(i) {
    tibble::tibble(
      x        = c(df$x[i], df$x[i], df$x[i + 1], df$x[i + 1]),
      y        = c(0, df$y[i], df$y[i + 1], 0),
      alpha    = df$alpha[i],
      group_id = i
    )
  })

  # Label REDCap si présent
  x_label <- tryCatch(summarytools::label(dataset[[var]]), error = function(e) NULL)
  if (is.null(x_label) || is.na(x_label) || x_label == "") x_label <- var

  p <- ggplot2::ggplot() +
    ggplot2::geom_polygon(
      data = poly_df,
      ggplot2::aes(x = x, y = y, group = group_id, alpha = alpha),
      fill = color_fill, color = NA, linewidth = 0
    ) +
    ggplot2::geom_line(
      data = df, ggplot2::aes(x = x, y = y),
      color = color_fill, linewidth = 1
    ) +
    ggplot2::geom_vline(xintercept = mu,  color = color_mean,
                        linewidth = 1, linetype = "solid") +
    ggplot2::geom_vline(xintercept = med, color = color_median,
                        linewidth = 1, linetype = "dotted") +
    ggplot2::scale_alpha_continuous(range = c(0.1, 0.9), guide = "none")

  if (!is.null(ylim)) {
    p <- p + ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0))
    breaks <- pretty(ylim)
  } else {
    breaks <- pretty(c(0, max(df$y)))
  }

  p <- p + ggplot2::geom_hline(
    yintercept = breaks, color = "gray80", linewidth = 0.3, alpha = 0.4
  )

  p <- p +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.line.x = ggplot2::element_line(linewidth = 1, color = "black"),
      axis.line.y = ggplot2::element_line(linewidth = 1, color = "black"),
      panel.grid  = ggplot2::element_blank()
    ) +
    ggplot2::labs(
      title = paste("Distribution de", x_label),
      x = x_label,
      y = "Densité"
    )

  # Densité normale théorique en référence
  df_norm <- data.frame(
    x = df$x,
    y = stats::dnorm(df$x, mean = mu, sd = sd_val)
  )

  p <- p + ggplot2::geom_line(
    data = df_norm, ggplot2::aes(x = x, y = y),
    color = "blue", linewidth = 0.8, linetype = "dashed"
  )

  p
}
