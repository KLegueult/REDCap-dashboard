# =============================================================================
# R/50_stats_sampl.R — Statistiques SAMPL (guidelines SAMPL)
# =============================================================================
#
# EXPORTE   : sampl_mean_ci, sampl_median_iqr, sampl_prop_ci, sampl_cohens_d,
#             sampl_or_ci, sampl_r2_ci, sampl_compare_groups,
#             sampl_regression_table, print.sampl_table,
#             sampl_pvalue, sampl_format_coef
# DÉPEND DE : R/02_errors.R (.rc_abort) ; Suggests : sandwich
# RÉFÉRENCE : Lang TA, Altman DG. Int J Nurs Stud. 2015 (SAMPL guidelines)
# =============================================================================


# ---- 1. Descriptives avec IC95% --------------------------------------------

#' Moyenne avec IC95%
#'
#' @param x Vecteur num\u00e9rique.
#' @param digits Nombre de d\u00e9cimales.
#' @param na.rm Retirer les `NA`.
#' @return Cha\u00eene format\u00e9e.
#' @export
sampl_mean_ci <- function(x, digits = 2, na.rm = TRUE) {
  if (na.rm) x <- x[!is.na(x)]
  if (length(x) < 2) return(NA_character_)

  m  <- mean(x)
  se <- stats::sd(x) / sqrt(length(x))
  ci <- m + c(-1, 1) * stats::qt(0.975, df = length(x) - 1) * se

  sprintf("%.*f (IC95%% %.*f; %.*f)",
          digits, m, digits, ci[1], digits, ci[2])
}


#' M\u00e9diane avec IQR
#' @inheritParams sampl_mean_ci
#' @return Cha\u00eene format\u00e9e `"median [Q1; Q3]"`.
#' @export
sampl_median_iqr <- function(x, digits = 2, na.rm = TRUE) {
  if (na.rm) x <- x[!is.na(x)]
  if (length(x) < 1) return(NA_character_)

  med <- stats::median(x)
  q1  <- stats::quantile(x, 0.25)
  q3  <- stats::quantile(x, 0.75)

  sprintf("%.*f [%.*f; %.*f]",
          digits, med, digits, q1, digits, q3)
}


#' Proportion avec IC95% Wilson
#'
#' @param x Nombre de succ\u00e8s ou vecteur logique.
#' @param n Taille totale (si `x` est un nombre).
#' @param digits D\u00e9cimales pour le pourcentage.
#' @return Cha\u00eene format\u00e9e.
#' @export
sampl_prop_ci <- function(x, n = NULL, digits = 1) {
  if (is.logical(x)) {
    n <- length(x)
    x <- sum(x, na.rm = TRUE)
  }
  if (is.null(n) || n == 0) return(NA_character_)

  p      <- x / n
  z      <- stats::qnorm(0.975)
  denom  <- 1 + z^2 / n
  center <- (p + z^2 / (2 * n)) / denom
  margin <- z * sqrt((p * (1 - p) + z^2 / (4 * n)) / n) / denom
  ci_low  <- max(0, center - margin)
  ci_high <- min(1, center + margin)

  sprintf("%d/%d (%.*f%%, IC95%% %.*f; %.*f)",
          x, n, digits, 100 * p,
          digits, 100 * ci_low, digits, 100 * ci_high)
}


# ---- 2. Tailles d'effet ----------------------------------------------------

#' Cohen's d avec IC95%
#'
#' @param x Vecteur du groupe 1, ou formule `outcome ~ group`.
#' @param y Vecteur du groupe 2, ou `data.frame` si `x` est formule.
#' @param pooled Utiliser la SD pool\u00e9e (`TRUE`) ou la SD du groupe contr\u00f4le.
#' @param digits D\u00e9cimales.
#' @return Liste `d`, `ci_low`, `ci_high`, `n1`, `n2`, `interpretation`, `formatted`.
#' @export
sampl_cohens_d <- function(x, y = NULL, pooled = TRUE, digits = 2) {
  if (inherits(x, "formula") && is.data.frame(y)) {
    vars    <- all.vars(x)
    outcome <- vars[1]
    group   <- vars[2]
    data    <- y

    grps <- split(data[[outcome]], data[[group]])
    if (length(grps) != 2) .rc_abort("Cohen's d n\u00e9cessite exactement 2 groupes")
    x <- grps[[1]]
    y <- grps[[2]]
  }

  x <- x[!is.na(x)]; y <- y[!is.na(y)]

  n1 <- length(x); n2 <- length(y)
  m1 <- mean(x);   m2 <- mean(y)
  s1 <- stats::sd(x); s2 <- stats::sd(y)

  s_pooled <- if (pooled) {
    sqrt(((n1 - 1) * s1^2 + (n2 - 1) * s2^2) / (n1 + n2 - 2))
  } else s2

  d <- (m1 - m2) / s_pooled

  se_d <- sqrt((n1 + n2) / (n1 * n2) + d^2 / (2 * (n1 + n2)))
  ci   <- d + c(-1, 1) * stats::qnorm(0.975) * se_d

  abs_d <- abs(d)
  interp <- if (abs_d < 0.2) "n\u00e9gligeable"
            else if (abs_d < 0.5) "faible"
            else if (abs_d < 0.8) "mod\u00e9r\u00e9"
            else "fort"

  list(
    d              = d,
    ci_low         = ci[1],
    ci_high        = ci[2],
    n1             = n1,
    n2             = n2,
    interpretation = interp,
    formatted      = sprintf("d = %.*f (IC95%% %.*f; %.*f), effet %s",
                             digits, d, digits, ci[1], digits, ci[2], interp)
  )
}


#' Odds Ratio avec IC95% (r\u00e9gression logistique)
#'
#' @param model Mod\u00e8le `glm` binomial ou formule.
#' @param data `data.frame` si `model` est une formule.
#' @param exponentiate Retourner `OR` (`TRUE`) ou `\u03b2` (`FALSE`).
#' @param digits D\u00e9cimales.
#' @return `data.frame`.
#' @export
sampl_or_ci <- function(model, data = NULL, exponentiate = TRUE, digits = 2) {
  if (inherits(model, "formula")) {
    if (is.null(data)) .rc_abort("data requis si model est une formule")
    model <- stats::glm(model, data = data, family = stats::binomial)
  }

  coefs <- summary(model)$coefficients

  if (.is_installed("sandwich")) {
    vcov_robust <- sandwich::vcovHC(model, type = "HC3")
    se <- sqrt(diag(vcov_robust))
  } else {
    se <- coefs[, "Std. Error"]
  }

  estimate <- coefs[, "Estimate"]
  z        <- estimate / se
  p_value  <- 2 * stats::pnorm(-abs(z))

  ci_low  <- estimate - stats::qnorm(0.975) * se
  ci_high <- estimate + stats::qnorm(0.975) * se

  if (exponentiate) {
    estimate <- exp(estimate)
    ci_low   <- exp(ci_low)
    ci_high  <- exp(ci_high)
  }

  result <- data.frame(
    term     = rownames(coefs),
    estimate = estimate,
    ci_low   = ci_low,
    ci_high  = ci_high,
    p_value  = p_value,
    stringsAsFactors = FALSE
  )

  result$formatted <- sprintf(
    "%s = %.*f (IC95%% %.*f; %.*f), p %s",
    ifelse(exponentiate, "OR", "\u03b2"),
    digits, result$estimate,
    digits, result$ci_low,
    digits, result$ci_high,
    format.pval(result$p_value, digits = 3, eps = 0.001)
  )
  result
}


#' R\u00b2 avec IC95% par bootstrap
#'
#' @param model Mod\u00e8le `lm`.
#' @param n_boot Nombre de r\u00e9plications bootstrap.
#' @param digits D\u00e9cimales.
#' @return Liste `r2`, `ci_low`, `ci_high`, `formatted`.
#' @export
sampl_r2_ci <- function(model, n_boot = 1000, digits = 3) {
  r2_obs <- summary(model)$r.squared
  data   <- model$model
  form   <- stats::formula(model)

  set.seed(42)
  r2_boot <- replicate(n_boot, {
    idx    <- sample(nrow(data), replace = TRUE)
    m_boot <- stats::lm(form, data = data[idx, , drop = FALSE])
    summary(m_boot)$r.squared
  })

  ci <- stats::quantile(r2_boot, c(0.025, 0.975))

  list(
    r2        = r2_obs,
    ci_low    = ci[1],
    ci_high   = ci[2],
    formatted = sprintf("R\u00b2 = %.*f (IC95%% %.*f; %.*f)",
                        digits, r2_obs, digits, ci[1], digits, ci[2])
  )
}


# ---- 3. Comparaisons de groupes --------------------------------------------

#' Comparaison compl\u00e8te de deux groupes (format SAMPL)
#'
#' @param x Vecteur num\u00e9rique.
#' @param group Vecteur de groupes (2 niveaux).
#' @param paired Donn\u00e9es appari\u00e9es.
#' @param digits D\u00e9cimales.
#' @return Liste d\u00e9taill\u00e9e (descriptives, normalit\u00e9, test, diff\u00e9rence, effet).
#' @export
sampl_compare_groups <- function(x, group, paired = FALSE, digits = 2) {
  if (!is.factor(group)) group <- factor(group)
  levels_g <- levels(group)
  if (length(levels_g) != 2) .rc_abort("Exactement 2 groupes requis")

  g1 <- x[group == levels_g[1]]; g1 <- g1[!is.na(g1)]
  g2 <- x[group == levels_g[2]]; g2 <- g2[!is.na(g2)]

  desc1 <- list(n = length(g1), mean = mean(g1), sd = stats::sd(g1),
                median = stats::median(g1), iqr = stats::IQR(g1))
  desc2 <- list(n = length(g2), mean = mean(g2), sd = stats::sd(g2),
                median = stats::median(g2), iqr = stats::IQR(g2))

  norm1 <- if (length(g1) >= 3 && length(g1) <= 5000) stats::shapiro.test(g1)$p.value else NA
  norm2 <- if (length(g2) >= 3 && length(g2) <= 5000) stats::shapiro.test(g2)$p.value else NA
  is_normal <- !is.na(norm1) && !is.na(norm2) && norm1 > 0.05 && norm2 > 0.05

  if (is_normal) {
    test_result <- stats::t.test(g1, g2, paired = paired, var.equal = FALSE)
    test_name   <- if (paired) "t-test appari\u00e9" else "Welch t-test"
    stat_name   <- "t"
    stat_value  <- test_result$statistic
    df          <- test_result$parameter
  } else {
    if (paired) {
      test_result <- stats::wilcox.test(g1, g2, paired = TRUE, exact = FALSE)
      test_name   <- "Wilcoxon sign\u00e9"
    } else {
      test_result <- stats::wilcox.test(g1, g2, exact = FALSE)
      test_name   <- "Mann-Whitney U"
    }
    stat_name  <- "W"
    stat_value <- test_result$statistic
    df         <- NA
  }

  diff_mean <- mean(g1) - mean(g2)
  se_diff   <- sqrt(stats::var(g1) / length(g1) +
                    stats::var(g2) / length(g2))
  df_welch  <- (stats::var(g1) / length(g1) + stats::var(g2) / length(g2))^2 /
    ((stats::var(g1) / length(g1))^2 / (length(g1) - 1) +
     (stats::var(g2) / length(g2))^2 / (length(g2) - 1))
  ci_diff <- diff_mean + c(-1, 1) * stats::qt(0.975, df_welch) * se_diff

  d_result <- sampl_cohens_d(g1, g2, digits = digits)

  list(
    group1 = list(name = levels_g[1], stats = desc1),
    group2 = list(name = levels_g[2], stats = desc2),
    normality = list(
      group1_p       = norm1,
      group2_p       = norm2,
      assumed_normal = is_normal
    ),
    test = list(
      name      = test_name,
      statistic = stat_value,
      df        = df,
      p_value   = test_result$p.value
    ),
    difference = list(
      mean_diff = diff_mean,
      ci_low    = ci_diff[1],
      ci_high   = ci_diff[2]
    ),
    effect_size = d_result,
    formatted = list(
      descriptives = sprintf(
        "%s: %.*f \u00b1 %.*f (n=%d) vs %s: %.*f \u00b1 %.*f (n=%d)",
        levels_g[1], digits, desc1$mean, digits, desc1$sd, desc1$n,
        levels_g[2], digits, desc2$mean, digits, desc2$sd, desc2$n
      ),
      test = sprintf(
        "%s: %s = %.2f, p %s",
        test_name, stat_name, stat_value,
        format.pval(test_result$p.value, digits = 3, eps = 0.001)
      ),
      difference = sprintf(
        "\u0394 = %.*f (IC95%% %.*f; %.*f)",
        digits, diff_mean, digits, ci_diff[1], digits, ci_diff[2]
      ),
      effect = d_result$formatted
    )
  )
}


# ---- 4. Tableau de r\u00e9gression -------------------------------------------

#' Tableau de r\u00e9gression format SAMPL
#'
#' @param model Mod\u00e8le `lm` ou `glm`.
#' @param robust_se Utiliser des SE robustes HC3 (via `sandwich`).
#' @param exponentiate Exponentialiser (par d\u00e9faut TRUE pour `glm` binomial).
#' @param digits D\u00e9cimales.
#' @return Objet `sampl_table`.
#' @export
sampl_regression_table <- function(model, robust_se = TRUE,
                                   exponentiate = NULL, digits = 2) {

  is_glm_binomial <- inherits(model, "glm") &&
    stats::family(model)$family == "binomial"

  if (is.null(exponentiate)) exponentiate <- is_glm_binomial

  coefs <- stats::coef(model)

  if (robust_se && .is_installed("sandwich")) {
    vcov_mat <- sandwich::vcovHC(model, type = "HC3")
    se_type  <- "HC3"
  } else {
    vcov_mat <- stats::vcov(model)
    se_type  <- "classique"
  }
  se <- sqrt(diag(vcov_mat))

  if (inherits(model, "glm")) {
    z         <- coefs / se
    p_values  <- 2 * stats::pnorm(-abs(z))
    stat_name <- "z"
  } else {
    df_resid  <- stats::df.residual(model)
    t_stat    <- coefs / se
    p_values  <- 2 * stats::pt(-abs(t_stat), df = df_resid)
    stat_name <- "t"
    z         <- t_stat
  }

  ci_low  <- coefs - stats::qnorm(0.975) * se
  ci_high <- coefs + stats::qnorm(0.975) * se

  estimate_col <- if (exponentiate) "OR" else "\u03b2"
  if (exponentiate) {
    coefs   <- exp(coefs)
    ci_low  <- exp(ci_low)
    ci_high <- exp(ci_high)
  }

  result <- data.frame(
    Variable  = names(coefs),
    Estimate  = coefs,
    SE        = se,
    CI_low    = ci_low,
    CI_high   = ci_high,
    Statistic = z,
    p_value   = p_values,
    stringsAsFactors = FALSE
  )
  names(result)[2] <- estimate_col
  names(result)[6] <- stat_name

  result$SAMPL <- sprintf(
    "%.*f (IC95%% %.*f; %.*f), p %s",
    digits, result[[2]],
    digits, result$CI_low,
    digits, result$CI_high,
    format.pval(result$p_value, digits = 3, eps = 0.001)
  )

  attr(result, "se_type")       <- se_type
  attr(result, "exponentiated") <- exponentiate
  attr(result, "model_class")   <- class(model)[1]

  if (inherits(model, "lm") && !inherits(model, "glm")) {
    attr(result, "r_squared")     <- summary(model)$r.squared
    attr(result, "adj_r_squared") <- summary(model)$adj.r.squared
  }

  attr(result, "aic") <- stats::AIC(model)
  attr(result, "bic") <- stats::BIC(model)
  attr(result, "n")   <- stats::nobs(model)

  class(result) <- c("sampl_table", "data.frame")
  result
}


#' Imprimer un tableau SAMPL
#' @param x Objet `sampl_table`.
#' @param ... Arguments suppl\u00e9mentaires.
#' @export
print.sampl_table <- function(x, ...) {
  cat("Tableau de r\u00e9gression (format SAMPL)\n")
  cat(sprintf("Mod\u00e8le: %s | SE: %s | n = %d\n",
              attr(x, "model_class"),
              attr(x, "se_type"),
              attr(x, "n")))

  if (!is.null(attr(x, "r_squared"))) {
    cat(sprintf("R\u00b2 = %.3f (ajust\u00e9 = %.3f)\n",
                attr(x, "r_squared"),
                attr(x, "adj_r_squared")))
  }
  cat("\n")

  print.data.frame(x[, !names(x) %in% "SAMPL"], row.names = FALSE, ...)
  invisible(x)
}


# ---- 5. Utilitaires de formatage -------------------------------------------

#' Formater une p-value selon SAMPL
#'
#' @param p P-value.
#' @param digits D\u00e9cimales.
#' @param prefix Ajouter `"p = "` ou `"p < "`.
#' @export
sampl_pvalue <- function(p, digits = 3, prefix = TRUE) {
  if (is.na(p)) return(NA_character_)
  txt <- if (p < 0.001) "< 0.001" else sprintf("%.*f", digits, p)
  if (prefix) {
    txt <- if (p < 0.001) paste("p", txt) else paste("p =", txt)
  }
  txt
}


#' Formater un coefficient avec IC95% (+ p-value optionnelle)
#'
#' @param estimate Estimation ponctuelle.
#' @param ci_low,ci_high Bornes IC95%.
#' @param p_value P-value (optionnelle).
#' @param digits D\u00e9cimales.
#' @param symbol Symbole (`\u03b2`, `OR`, `HR`, ...).
#' @export
sampl_format_coef <- function(estimate, ci_low, ci_high, p_value = NULL,
                              digits = 2, symbol = "\u03b2") {
  base <- sprintf("%s = %.*f (IC95%% %.*f; %.*f)",
                  symbol, digits, estimate,
                  digits, ci_low, digits, ci_high)
  if (!is.null(p_value)) base <- paste0(base, ", ", sampl_pvalue(p_value))
  base
}
