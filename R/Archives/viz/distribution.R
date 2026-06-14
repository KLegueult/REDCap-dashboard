# =============================================================================
# R/53_quack_distribution.R — Analyse descriptive multi-variables (quack_*)
# =============================================================================
#
# EXPORTE   : quack_distribution5
# DÉPEND DE : data.table, e1071, knitr, kableExtra, glue, summarytools
# =============================================================================


#' Analyse descriptive — plusieurs variables (colonnes) + interprétations + tests suggérés
#'
#' @title Résumés univariés multi-variables (z-scores skew/kurtosis, MAD, GCV sous log)
#' @description
#' Calcule et affiche, pour un vecteur de variables numériques d'un `data.frame`/`data.table`,
#' des statistiques descriptives (quantiles, moyenne, écart-type, CV/GCV, asymétrie, kurtosis de Pearson,
#' intervalle 2.5–97.5 % et p-value du test de Shapiro–Wilk) **sur l'échelle affichée**
#' (brute ou `log10` selon `log_y`). Produit aussi un tableau d'**interprétations automatiques**
#' fondées sur des z-scores dépendant de `N` :
#'   - `Z_sk = skewness / sqrt(6/N)`
#'   - `Z_k  = (kurtosis − 3) / sqrt(24/N)`
#' et un indicateur robuste d'asymétrie `|mean − median| / MAD`.
#'
#' Sous `log_y = TRUE`, le **CV reporté est le GCV%** (Coefficient de Variation géométrique)
#' calculé via l'écart-type sur l'échelle log10.
#'
#' Deux tableaux sont produits (HTML/LaTeX via `knitr::kable()` + `kableExtra`), et un objet
#' liste est retourné pour réutilisation programmatique.
#'
#' @param dataset Un `data.frame` ou `data.table`.
#' @param vars    `character()` de noms de variables **numériques** à analyser.
#' @param log_y   `logical(1)` ou `logical(length(vars))`. Si `TRUE` pour une variable donnée,
#'                les valeurs `<= 0` sont exclues puis `log10()` est appliqué.
#' @param digits  Nombre de décimales par défaut pour les statistiques continues (hors cas integer).
#' @param show_interpretations `logical(1)`. Calculer le tableau d'interprétations (par défaut `TRUE`).
#' @param print_tables `logical(1)`. Imprimer les tableaux dans la console/sortie knitr (par défaut `TRUE`).
#'
#' @details
#' - Ajout d'une ligne `"N≤0 exclus (log)"` lorsqu'une variable est analysée en log10.
#' - Les variables de type `integer` **non log-transformées** sont formatées avec 0 décimale pour
#'   min/Q1/median/Q3/max/percentiles.
#' - **Interprétations dépendantes de N** via z-scores de skewness/kurtosis.
#' - **Asymétrie robuste** : `|mean − median| / MAD(vals)`.
#' - **CV** : sur l'échelle brute (CV classique) ; si `log_y=TRUE`, on affiche **GCV%**.
#' - Détection simple des variables de **comptage** (entiers, >=0, zéros fréquents) pour suggérer
#'   des modèles dédiés (Poisson/NegBin/ZI).
#' - Messages internes activables avec `options(quack.verbose = TRUE)`.
#'
#' @return
#' `list` avec :
#' - `raw` : table longue des statistiques brutes (une ligne par stat/variable).
#' - `wide`: tableau large formaté (statistiques).
#' - `metrics` : table des métriques calculées (z-scores, MAD, etc.).
#' - `interp_raw` : table longue des interprétations (ou `NULL`).
#' - `interp_wide`: tableau large des interprétations (ou `NULL`).
#' - `kable_stats` : objet kable du tableau de statistiques.
#' - `kable_interp`: objet kable du tableau d'interprétations (ou `NULL`).
#'
#' @section Dépendances:
#' Requiert `data.table`, `e1071`, `knitr`, `kableExtra`, `glue`, `summarytools`.
#'
#' @seealso [stats::shapiro.test()], [e1071::skewness()], [e1071::kurtosis()], [summarytools::label()]
#'
#' @examples
#' set.seed(42)
#' dat <- data.frame(
#'   taille  = rnorm(200, 170, 7),
#'   revenu  = rlnorm(200, 10, 0.6),
#'   comptes = as.integer(rpois(200, 3))
#' )
#' options(quack.verbose = TRUE)
#' res <- quack_distribution5(dat,
#'   vars = c("taille","revenu","comptes"),
#'   log_y = c(FALSE, TRUE, FALSE),
#'   digits = 2,
#'   show_interpretations = TRUE,
#'   print_tables = TRUE
#' )
#' # Accès programmatique :
#' res$wide
#' res$metrics
#' res$kable_stats
#' res$kable_interp
#'
#' @export
quack_distribution5 <- function(dataset, vars, log_y = FALSE, digits = 2,
                                show_interpretations = TRUE,
                                print_tables = TRUE) {
  # --- helpers --------------------------------------------------------------
  stopifnot(is.character(vars), length(vars) >= 1)
  if (length(log_y) == 1L) log_y <- rep(log_y, length(vars))
  if (length(log_y) != length(vars)) stop("`log_y` doit être de longueur 1 ou == length(vars).")

  .inform <- function(msg) {
    if (isTRUE(getOption("quack.verbose", FALSE))) {
      if (requireNamespace("cli", quietly = TRUE)) cli::cli_inform(msg) else message(msg)
    }
  }

  fmt_is_latex <- knitr::is_latex_output()
  is_docx <- identical(knitr::pandoc_to(), "docx")
  fmt <- if (is_docx) "pipe" else if (fmt_is_latex) "latex" else "html"

  na_fmt  <- function(x) if (fmt_is_latex) "\\textit{\\textcolor{gray}{NA}}" else "<span class='na-cell'>NA</span>"
  fmt_num <- function(v, d) ifelse(is.na(v), NA_character_, formatC(v, format = "f", digits = d))

  stats_order <- c("N","Nmiss","N≤0 exclus (log)",
                   "Min","Q1","Median","Q3","Max",
                   "Mean","Standard deviation",
                   "Skewness","Kurtosis",
                   "CV (%)","Perc. 2.5","Perc. 97.5",
                   "Shapiro p")
  int_stats    <- c("Min","Q1","Median","Q3","Max","Perc. 2.5","Perc. 97.5")
  interp_order <- c("Asymétrie (skewness)",
                    "Aplatissement (kurtosis)",
                    "Variation relative (CV)",
                    "Moyenne vs médiane",
                    "Normalité (Shapiro)",
                    "Tests suggérés")

  pretty_label <- function(v) {
    lab <- tryCatch(summarytools::label(dataset[[v]]), error = function(e) NULL)
    if (is.null(lab) || is.na(lab) || lab == "") v else lab
  }

  # Détection des variables integer (non log-transformées)
  is_int_var <- vapply(seq_along(vars), function(i) {
    v <- vars[i]
    if (!v %in% names(dataset)) stop(sprintf("Variable '%s' absente du dataset.", v))
    is.integer(dataset[[v]]) && !isTRUE(log_y[i])
  }, logical(1))
  names(is_int_var) <- vars

  # Préparation labels + suffixe (log10) + unicité
  label_map <- data.table::data.table(
    var = vars,
    base = vapply(vars, pretty_label, character(1)),
    is_log = log_y
  )
  label_map[, full := ifelse(is_log, paste0(base, " (log10)"), base)]
  label_map[, full_unique := make.unique(full)]

  .inform(sprintf("→ Analyse de %d variable(s). Log10 activé pour %d variable(s).",
                  length(vars), sum(log_y)))

  # --- 1) CALCUL stats + métriques ------------------------------------------
  raw_list     <- vector("list", length(vars))
  metrics_list <- vector("list", length(vars))

  for (i in seq_along(vars)) {
    v <- vars[i]; x <- dataset[[v]]
    if (!is.numeric(x)) stop(sprintf("Variable '%s' doit être numérique.", v))
    .inform(sprintf("   • Calculs pour '%s'%s ...", v, if (log_y[i]) " (log10)" else ""))

    valid_all   <- !is.na(x)
    n_nonpos_ex <- if (log_y[i]) sum(valid_all & x <= 0) else NA_integer_
    n_zero      <- sum(x == 0, na.rm = TRUE)

    valid <- valid_all & (!log_y[i] | x > 0)
    vals  <- if (log_y[i]) log10(x[valid]) else x[valid]
    N     <- length(vals)
    Nmiss <- sum(is.na(x))

    if (N < 1L) {
      raw_list[[i]] <- data.table::data.table(
        stat  = stats_order, var = v,
        value = as.numeric(c(0, Nmiss, n_nonpos_ex, rep(NA_real_, length(stats_order)-3)))
      )
      metrics_list[[i]] <- data.table::data.table(
        var = v, n = 0L, mean = NA_real_, median = NA_real_, sd = NA_real_,
        sk = NA_real_, krt = NA_real_, shap = NA_real_,
        cv_ratio = NA_real_, gcv_ratio = NA_real_, cv_used_ratio = NA_real_,
        mm_mad = NA_real_, z_sk = NA_real_, z_k = NA_real_,
        is_log = log_y[i],
        n_zero = n_zero, prop_zero = ifelse(sum(valid_all) == 0, NA_real_, n_zero / sum(valid_all)),
        is_count_like = is.integer(x) && all(x[valid_all] >= 0)
      )
    } else {
      q1   <- stats::quantile(vals, 0.25, names = FALSE)
      q3   <- stats::quantile(vals, 0.75, names = FALSE)
      m    <- base::mean(vals)
      s    <- stats::sd(vals)
      med  <- stats::median(vals)
      sk   <- tryCatch(e1071::skewness(vals, type = 3),      error = function(e) NA_real_)
      krt  <- tryCatch(e1071::kurtosis(vals, type = 3) + 3, error = function(e) NA_real_) # Pearson
      cv_ratio <- if (isTRUE(all.equal(m, 0))) NA_real_ else s / m
      gcv_ratio <- if (log_y[i]) {
        s10 <- stats::sd(vals)
        sln <- s10 * log(10)
        sqrt(exp(sln^2) - 1)
      } else NA_real_
      cv_used_ratio <- if (log_y[i]) gcv_ratio else cv_ratio

      p025 <- stats::quantile(vals, 0.025, names = FALSE)
      p975 <- stats::quantile(vals, 0.975, names = FALSE)
      shap <- if (N >= 3L && N <= 5000L) stats::shapiro.test(vals)$p.value else NA_real_

      madv <- stats::mad(vals)
      mm_mad <- if (!isTRUE(all.equal(madv, 0))) abs(m - med) / madv else NA_real_

      z_sk <- if (!is.na(sk)) sk / sqrt(6 / N) else NA_real_
      z_k  <- if (!is.na(krt)) (krt - 3) / sqrt(24 / N) else NA_real_

      raw_list[[i]] <- data.table::data.table(
        stat  = stats_order, var = v,
        value = as.numeric(c(
          N, Nmiss, n_nonpos_ex,
          min(vals), q1, med, q3, max(vals),
          m, s, sk, krt,
          100 * cv_used_ratio, p025, p975, shap
        ))
      )

      metrics_list[[i]] <- data.table::data.table(
        var = v, n = N, mean = m, median = med, sd = s,
        sk = sk, krt = krt, shap = shap,
        cv_ratio = cv_ratio, gcv_ratio = gcv_ratio, cv_used_ratio = cv_used_ratio,
        mm_mad = mm_mad, z_sk = z_sk, z_k = z_k,
        is_log = log_y[i],
        n_zero = n_zero, prop_zero = n_zero / sum(valid_all),
        is_count_like = is.integer(x) && all(x[valid_all] >= 0)
      )
    }
  }
  .inform("✓ Agrégation des résultats (listes → data.table)")

  raw_dt <- data.table::rbindlist(raw_list,  use.names = TRUE)
  met_dt <- data.table::rbindlist(metrics_list, use.names = TRUE)

  # --- 2) FORMATAGE des stats ------------------------------------------------
  .inform("→ Formatage des statistiques pour affichage")
  fmt_dt <- data.table::copy(raw_dt)
  fmt_dt[, integer_var := is_int_var[as.character(var)]]

  fmt_dt[, value_fmt := {
    s <- stat; v <- value; is_int <- integer_var
    out <- character(length(v))

    sel <- s %in% c("N","Nmiss","N≤0 exclus (log)")
    out[sel] <- ifelse(is.na(v[sel]), na_fmt(NA), sprintf("%d", round(v[sel], 0)))

    sel <- s %in% c("Skewness","Kurtosis")
    out[sel] <- fmt_num(v[sel], 2)

    sel <- s %in% "CV (%)"
    out[sel] <- fmt_num(v[sel], 1)

    sel <- s %in% c("Min","Q1","Median","Q3","Max","Mean","Standard deviation",
                    "Perc. 2.5","Perc. 97.5")
    out[sel] <- fmt_num(v[sel], digits)

    sel <- s == "Shapiro p"
    out[sel] <- ifelse(is.na(v[sel]), na_fmt(NA), format.pval(v[sel], digits = 3, eps = 1e-4))

    sel <- (stat %in% int_stats) & is_int
    out[sel] <- fmt_num(v[sel], 0)

    out[is.na(out) | out == "NA"] <- na_fmt(NA)
    out
  }]

  fmt_dt[, var := factor(var, levels = vars, ordered = TRUE)]
  wide_fmt <- data.table::dcast(fmt_dt, stat ~ var, value.var = "value_fmt")

  present_old <- intersect(names(wide_fmt), vars)
  present_new <- label_map[match(present_old, label_map$var), "full_unique"][["full_unique"]]
  data.table::setnames(wide_fmt, old = present_old, new = present_new)
  wide_fmt    <- data.table::setcolorder(wide_fmt, c("stat", present_new))

  wide_fmt[, stat := factor(stat, levels = stats_order, ordered = TRUE)]
  data.table::setorder(wide_fmt, stat)

  # --- 3) INTERPRÉTATIONS + TESTS SUGGÉRÉS ----------------------------------
  interp_long <- NULL
  interp_wide <- NULL

  if (isTRUE(show_interpretations)) {
    .inform("→ Calcul des interprétations et recommandations de tests")

    inter_dt <- data.table::copy(met_dt)

    inter_dt[, skew_int := data.table::fifelse(
      is.na(z_sk), NA_character_,
      data.table::fifelse(abs(z_sk) < 2, "Non",
                          data.table::fifelse(abs(z_sk) < 3, "Modérée", "Marquée")))]

    inter_dt[, kurt_int := data.table::fifelse(
      is.na(z_k), NA_character_,
      data.table::fifelse(abs(z_k) < 2, "Mésokurtique",
                          data.table::fifelse(z_k < 0, "Platykurtique", "Leptokurtique")))]

    inter_dt[, cv_int := data.table::fifelse(
      is.na(cv_used_ratio), NA_character_,
      data.table::fifelse(cv_used_ratio < 0.15, "Faible",
                          data.table::fifelse(cv_used_ratio <= 0.30, "Modérée", "Elevée")))]

    inter_dt[, mm_int := data.table::fifelse(
      is.na(mm_mad), NA_character_,
      data.table::fifelse(mm_mad < 0.20, "Proches",
                          data.table::fifelse(mm_mad < 0.50, "Ecart modéré", "Ecart important")))]

    inter_dt[, shap_int := data.table::fifelse(
      is.na(shap), NA_character_,
      data.table::fifelse(shap > 0.05, "Plausible",
                          data.table::fifelse(shap > 0.01, "Incertaine", "Improbable")))]

    suggest_tests <- function(zsk, zk, m, med, s, mm, is_log, is_count, pzero) {
      if (any(is.na(c(zsk, zk, m, med, s))) && is.na(mm)) return(NA_character_)

      if (isTRUE(is_count) && (isTRUE(pzero > 0.20) || isTRUE(m < 5))) {
        return("Données de comptage → Poisson/NegBin (évent. zero-inflated) ; tests exacts/GLM ; éviter t-tests/ANOVA classiques.")
      }
      if (abs(zsk) < 2 && abs(zk) < 2 && (is.na(mm) || mm < 0.20)) {
        return("Paramétriques plausibles → Welch t-test / ANOVA de Welch / régression (vérifier outliers).")
      }
      if (!is.na(zk) && zk > 2) {
        return("Queues lourdes/outliers → méthodes robustes (Welch, trimmed means, M-estimateurs), éventuellement tests à rangs.")
      }
      if (abs(zsk) >= 3 || (!is.na(mm) && mm >= 0.50)) {
        if (isTRUE(!is_log)) {
          return("Asymétrie forte → transformation Box–Cox/Yeo–Johnson ou méthodes robustes ; sinon non-paramétriques/quantiles.")
        } else {
          return("Asymétrie résiduelle (déjà en log) → méthodes robustes / non-paramétriques / quantiles ; diagnostic des outliers.")
        }
      }
      if (abs(zsk) >= 2 || (!is.na(mm) && mm >= 0.20)) {
        if (isTRUE(!is_log)) {
          return("Asymétrie modérée → envisager Box–Cox/Yeo–Johnson ; sinon méthodes robustes / tests à rangs.")
        } else {
          return("Asymétrie modérée (déjà en log) → préférer méthodes robustes / tests à rangs.")
        }
      }
      if (!is.na(zk) && zk < -2) {
        return("Distribution aplatie/multimodale → stratifier/explorer ; éviter la moyenne globale ; méthodes robustes conseillées.")
      }
      "Forme complexe → visualisations (hist/Q–Q), transformations, ou méthodes robustes."
    }

    inter_dt[, tests_int := mapply(
      suggest_tests, zsk = z_sk, zk = z_k, m = mean, med = median, s = sd, mm = mm_mad,
      is_log = is_log, is_count = is_count_like, pzero = prop_zero
    )]

    for (col in c("skew_int","kurt_int","cv_int","mm_int","shap_int","tests_int")) {
      inter_dt[[col]] <- ifelse(is.na(inter_dt[[col]]), na_fmt(NA), inter_dt[[col]])
    }

    interp_long <- data.table::melt(
      inter_dt,
      id.vars = "var",
      measure.vars = c("skew_int","kurt_int","cv_int","mm_int","shap_int","tests_int"),
      variable.name = "aspect", value.name = "texte"
    )

    map_aspect <- c(
      skew_int = "Asymétrie (skewness)",
      kurt_int = "Aplatissement (kurtosis)",
      cv_int   = "Variation relative (CV)",
      mm_int   = "Moyenne vs médiane",
      shap_int = "Normalité (Shapiro)",
      tests_int= "Tests suggérés"
    )

    interp_long[, aspect := map_aspect[aspect]]
    interp_long[, var := factor(var, levels = vars, ordered = TRUE)]
    interp_wide <- data.table::dcast(interp_long, aspect ~ var, value.var = "texte")

    present_old_i <- intersect(names(interp_wide), vars)
    present_new_i <- label_map[match(present_old_i, label_map$var), "full_unique"][["full_unique"]]
    data.table::setnames(interp_wide, old = present_old_i, new = present_new_i)

    interp_wide <- data.table::setcolorder(interp_wide, c("aspect", present_new_i))
    interp_wide[, aspect := factor(aspect, levels = interp_order, ordered = TRUE)]
    data.table::setorder(interp_wide, aspect)
  }

  # --- 4) CONSTRUCTION DES OBJETS KABLE -------------------------------------
  .inform("→ Génération des tableaux (kable + kableExtra)")
  col_labels <- label_map$full
  cap_stats <- if (length(vars) == 1L)
    glue::glue("Résumé statistique — {col_labels}") else
      glue::glue("Résumé statistique — {paste(col_labels, collapse = ', ')}")

  kable_stats  <- NULL
  kable_interp <- NULL

  if (is_docx) {
    kable_stats <- knitr::kable(wide_fmt, format = "pipe", caption = cap_stats)
    if (isTRUE(show_interpretations)) {
      kable_interp <- knitr::kable(interp_wide, format = "pipe",
                                   caption = "Interprétations (échelle affichée ; CV=CV%, log→GCV%)")
    }
  } else if (knitr::is_html_output()) {
    kable_stats <- knitr::kable(wide_fmt, format = "html", escape = FALSE,
                                caption = cap_stats,
                                align = c("l", rep("r", ncol(wide_fmt)-1))) |>
      kableExtra::kable_styling(full_width = FALSE, position = "center") |>
      kableExtra::scroll_box(width = "100%", height = "auto")
    if (isTRUE(show_interpretations)) {
      kable_interp <- knitr::kable(interp_wide, format = "html", escape = FALSE,
                                   caption = "Interprétations (échelle affichée ; CV=CV%, log→GCV%)",
                                   align = c("l", rep("l", ncol(interp_wide)-1))) |>
        kableExtra::kable_styling(full_width = FALSE, position = "center") |>
        kableExtra::scroll_box(width = "100%", height = "auto")
    }
  } else {
    kable_stats <- knitr::kable(wide_fmt, format = "latex", escape = FALSE,
                                caption = cap_stats,
                                align = c("l", rep("r", ncol(wide_fmt)-1))) |>
      kableExtra::kable_styling(full_width = FALSE, position = "center",
                                latex_options = c("hold_position","scale_down"))
    if (isTRUE(show_interpretations)) {
      kable_interp <- knitr::kable(interp_wide, format = "latex", escape = FALSE,
                                   caption = "Interprétations (échelle affichée ; CV=CV%, log→GCV%)",
                                   align = c("l", rep("l", ncol(interp_wide)-1))) |>
        kableExtra::kable_styling(full_width = FALSE, position = "center",
                                  latex_options = c("hold_position","scale_down"))
    }
  }

  # --- 5) IMPRESSION OPTIONNELLE ---------------------------------------------
  if (isTRUE(print_tables)) {
    print(kable_stats)
    if (!is.null(kable_interp)) print(kable_interp)
  }

  .inform("✓ Terminé")

  # --- 6) RETOUR DE L'OBJET RÉSULTAT ----------------------------------------
  structure(
    list(
      raw         = raw_dt,
      wide        = wide_fmt,
      metrics     = met_dt,
      interp_raw  = interp_long,
      interp_wide = interp_wide,
      kable_stats = kable_stats,
      kable_interp = kable_interp
    ),
    class = c("quack_distrib", "list")
  )
}

# Pour éviter les NOTES R CMD check liées à data.table (NSE)
if (getRversion() >= "2.15.1") {
  utils::globalVariables(c(
    "stat","var","value","integer_var","value_fmt","aspect","texte",
    "z_sk","z_k","mm_mad","cv_used_ratio","is_log","is_count_like","prop_zero"
  ))
}
