# =============================================================================
# R/52_tbl_one.R — Table 1 (SAMPL guidelines) via arsenal::tableby
# =============================================================================
#
# EXPORTE   : tbl_one, print.tbl_one_result, knit_print.tbl_one_result,
#             summary.tbl_one_result
# DÉPEND DE : arsenal, dplyr, kableExtra, knitr
# =============================================================================


#' Générer une table descriptive univariée avec `arsenal::tableby` (format SAMPL)
#'
#' Crée une table univariée (stats + tests) conforme aux guidelines SAMPL,
#' avec options pour IC95%, tailles d'effet (SMD), formatage IQR,
#' et export automatique en Word/PDF.
#'
#' @import arsenal
#' @import dplyr
#' @import kableExtra
#' @importFrom knitr is_latex_output kable
#'
#' @param data Un `data.frame` / `data.table` à analyser.
#'   (ancien nom `subset` conservé pour rétrocompatibilité).
#' @param formula Formule `outcome ~ variables` pour `arsenal::tableby`.
#' @param caption Légende du tableau (défaut : NULL).
#' @param test Activer les tests (`TRUE`).
#' @param cat.simplify Simplifier les catégories (`FALSE`).
#' @param total Afficher une colonne Total (`TRUE`).
#' @param total.pos Position du Total ("before" ou "after").
#' @param numeric.stats Statistiques numériques. Par défaut conforme SAMPL :
#'   `c("Nmiss", "meansd", "medianq1q3")` (IQR au lieu de range).
#' @param digits Décimales pour les stats numériques (2).
#' @param p_as_footnote Mettre les p-values en note de bas de page (`TRUE`).
#' @param width Largeur (HTML) : "auto" ou valeurs CSS.
#' @param verbose Afficher des messages d'étapes (`FALSE`).
#'
#' @param cat.test Test global pour variables catégorielles :
#'   `"chisq"` (par défaut) ou `"fe"` (Fisher).
#' @param force_tests \code{list}. Mapping variable -> test à forcer.
#' @param test.always Afficher les p-values même quand certains niveaux sont droppés.
#' @param cat.droplevels Droper les niveaux inusités (défaut `FALSE`).
#' @param simulate.p.value,B Passés à `tableby()` pour les tests simulés.
#'
#' @section Paramètres SAMPL:
#' @param show_ci95 Ajouter IC95\% pour les moyennes (`TRUE` par défaut).
#' @param show_smd Ajouter une colonne SMD (`FALSE` par défaut). Requiert 2 groupes.
#' @param smd_threshold Seuil pour SMD déséquilibrés (0.1 par défaut).
#' @param show_n_percent Format "n/N (xx\%)" pour catégorielles (`TRUE` par défaut).
#'
#' @section Export:
#' @param save Sauvegarder le tableau dans `save_dir` (`TRUE` par défaut).
#' @param save_dir Dossier de sauvegarde (défaut : `"outputs/tables"`).
#'   Créé automatiquement s'il n'existe pas.
#' @param save_formats Formats d'export : `c("docx", "pdf")` par défaut.
#'   Valeurs possibles : `"docx"`, `"pdf"`, `"html"`.
#' @param save_name Nom de base du fichier (sans extension).
#'   Si NULL, généré automatiquement depuis la formule et l'horodatage.
#'
#' @return Invisible : une liste de classe `"tbl_one_result"` contenant :
#'   \describe{
#'     \item{kable}{L'objet kable prêt à afficher}
#'     \item{data}{Le data.frame sous-jacent du tableau}
#'     \item{tableby}{L'objet `arsenal::tableby` brut}
#'     \item{saved_files}{Vecteur des chemins des fichiers sauvegardés (si `save = TRUE`)}
#'     \item{call}{L'appel de la fonction}
#'   }
#'   L'objet s'affiche automatiquement (méthode print/knit_print).
#'
#' @references
#' Lang TA, Altman DG. Basic Statistical Reporting for Articles Published in
#' Biomedical Journals: The SAMPL Guidelines. Science Editors' Handbook, 2013.
#'
#' @examples
#' # Usage standard
#' tbl_one(wdt, child_sexe ~ age + imc_z + pnns_gs2, caption = "Tableau 1")
#'
#' # Avec IC95% et SMD
#' tbl_one(wdt, groupe ~ age + score, show_ci95 = TRUE, show_smd = TRUE)
#'
#' # Sans sauvegarde
#' tbl_one(wdt, groupe ~ age, save = FALSE)
#'
#' # Export Word uniquement, nom personnalisé
#' tbl_one(wdt, groupe ~ age, save_formats = "docx", save_name = "table1_demo")
#'
#' @export
tbl_one <- function(data, formula,
                    caption = NULL,
                    test = TRUE, cat.simplify = FALSE,
                    total = TRUE, total.pos = "before",
                    numeric.stats = c("Nmiss", "meansd", "medianq1q3"),
                    digits = 2,
                    p_as_footnote = FALSE,
                    width = "auto",
                    verbose = FALSE,
                    # --- Tests ---
                    cat.test = c("chisq", "fe", "trend"),
                    force_tests = NULL,
                    test.always = FALSE,
                    cat.droplevels = FALSE,
                    simulate.p.value = NULL, B = NULL,
                    # --- SAMPL ---
                    show_ci95 = TRUE,
                    show_smd = FALSE,
                    smd_threshold = 0.1,
                    show_n_percent = TRUE,
                    # --- Export ---
                    save = TRUE,
                    save_dir = "outputs/tables",
                    save_formats = c("docx", "pdf", "html"),
                    save_name = NULL,
                    # --- Rétrocompatibilité ---
                    subset = NULL) {

  # Capturer l'appel
  .call <- match.call()

  # ============================================================================
  # 0. Fonctions utilitaires internes
  # ============================================================================

  .sup_unicode <- local({
    map_from <- "0123456789"
    map_to   <- "\u2070\u00B9\u00B2\u00B3\u2074\u2075\u2076\u2077\u2078\u2079"
    function(k) chartr(map_from, map_to,
                       paste0(strsplit(as.character(k), "")[[1]], collapse = ""))
  })

  .make_latex_safe <- function(x) {
    if (is.null(x)) return(x)
    x <- gsub("\\\\", "\\\\textbackslash{}", x)
    x <- gsub("([%&#$_{}])", "\\\\\\1", x, perl = TRUE)
    x <- gsub("\\^", "\\\\textasciicircum{}", x)
    x <- gsub("~", "\\\\textasciitilde{}", x, fixed = TRUE)
    x
  }

  .row_spec_safe <- function(kbl, rows, background = NULL, color = NULL, ...) {
    if (!length(rows)) return(kbl)
    args <- list(kbl, rows, ...)
    if (!is.null(background) && !anyNA(background) && nzchar(background))
      args$background <- background
    if (!is.null(color) && !anyNA(color) && nzchar(color))
      args$color <- color
    do.call(kableExtra::row_spec, args)
  }

  .inform <- function(...) if (isTRUE(verbose)) message("[tbl_one] ", ...)

  # ============================================================================
  # 0b. Fonctions SAMPL : IC95% et SMD
  # ============================================================================

  .mean_ci95 <- function(x, digits = 2) {
    x <- x[!is.na(x)]
    if (length(x) < 2) return(c(NA_real_, NA_real_))
    m  <- mean(x)
    se <- sd(x) / sqrt(length(x))
    ci <- m + c(-1, 1) * qt(0.975, df = length(x) - 1) * se
    round(ci, digits)
  }

  .calc_smd <- function(x, group, digits = 2) {
    if (!is.factor(group)) group <- factor(group)
    lvls <- levels(group)
    if (length(lvls) != 2)
      return(list(smd = NA, ci_low = NA, ci_high = NA, formatted = "\u2014"))

    g1 <- x[group == lvls[1] & !is.na(x)]
    g2 <- x[group == lvls[2] & !is.na(x)]
    n1 <- length(g1); n2 <- length(g2)
    if (n1 < 2 || n2 < 2)
      return(list(smd = NA, ci_low = NA, ci_high = NA, formatted = "\u2014"))

    s_pooled <- sqrt(((n1 - 1) * sd(g1)^2 + (n2 - 1) * sd(g2)^2) / (n1 + n2 - 2))
    if (s_pooled == 0)
      return(list(smd = NA, ci_low = NA, ci_high = NA, formatted = "\u2014"))

    d     <- (mean(g1) - mean(g2)) / s_pooled
    j     <- 1 - (3 / (4 * (n1 + n2) - 9))
    g_val <- d * j
    se_d  <- sqrt((n1 + n2) / (n1 * n2) + d^2 / (2 * (n1 + n2)))

    list(
      smd       = round(d, digits),
      hedges_g  = round(g_val, digits),
      ci_low    = round(d - 1.96 * se_d, digits),
      ci_high   = round(d + 1.96 * se_d, digits),
      formatted = sprintf("%.*f [%.*f; %.*f]",
                          digits, d, digits, d - 1.96 * se_d, digits, d + 1.96 * se_d)
    )
  }

  #' SMD catégoriel (Austin 2009) : max |SMD| parmi les niveaux
  .calc_smd_cat <- function(x, group, digits = 2) {
    if (!is.factor(group)) group <- factor(group)
    lvls <- levels(group)
    if (length(lvls) != 2) return("\u2014")
    if (!is.factor(x)) x <- factor(x)

    tab <- table(x, group)
    n1  <- sum(tab[, 1]); n2 <- sum(tab[, 2])
    if (n1 == 0 || n2 == 0) return("\u2014")

    smd_by_level <- sapply(seq_len(nrow(tab)), function(k) {
      p1 <- tab[k, 1] / n1; p2 <- tab[k, 2] / n2
      var_pooled <- (p1 * (1 - p1) + p2 * (1 - p2)) / 2
      if (var_pooled == 0) return(0)
      (p1 - p2) / sqrt(var_pooled)
    })

    max_smd <- max(abs(smd_by_level), na.rm = TRUE)
    if (is.infinite(max_smd) || is.na(max_smd)) return("\u2014")
    sprintf("%.*f", digits, max_smd)
  }

  # ============================================================================
  # 1. Validation des entrées
  # ============================================================================

  # Rétrocompatibilité : `subset` -> `data`
  if (missing(data) && !is.null(subset)) {
    data <- subset
    .inform("Argument 'subset' utilis\u00e9 (d\u00e9pr\u00e9ci\u00e9, pr\u00e9f\u00e9rer 'data').")
  }

  # --- Vérif data ---
  if (!is.data.frame(data)) {
    stop("`data` doit \u00eatre un data.frame (ou data.table, tibble).",
         call. = FALSE)
  }
  if (nrow(data) == 0) {
    stop("`data` est vide (0 lignes).", call. = FALSE)
  }

  # --- Vérif formula ---
  if (!inherits(formula, "formula")) {
    stop("`formula` doit \u00eatre une formule de type `y ~ x1 + x2 + ...`.",
         call. = FALSE)
  }

  # Détecter formule one-sided (~ .) vs two-sided (y ~ x1 + x2)
  formula_vars <- all.vars(formula)
  has_lhs <- length(formula) == 3L  # two-sided: y ~ x

  if (has_lhs && length(formula_vars) < 2) {
    stop("La formule doit contenir au moins un outcome et une variable explicative.",
         call. = FALSE)
  }
  if (!has_lhs && length(formula_vars) == 0) {
    stop("La formule doit contenir au moins une variable (ex: `~ .` ou `~ x1 + x2`).",
         call. = FALSE)
  }

  # Vérifier que les noms de variables existent (hors "." et wrappers fe(), chisq()…)
  plain_vars <- setdiff(formula_vars, ".")
  missing_vars <- setdiff(plain_vars, names(data))
  if (length(missing_vars)) {
    stop(sprintf("Variable(s) absente(s) du data.frame : %s",
                 paste0("`", missing_vars, "`", collapse = ", ")),
         call. = FALSE)
  }

  # --- Vérif save_formats ---
  save_formats <- match.arg(save_formats,
                            choices = c("docx", "pdf", "html"),
                            several.ok = TRUE)

  cat.test <- match.arg(cat.test)

  # --- Vérif numérique ---
  stopifnot(
    "`digits` doit \u00eatre un entier positif" =
      is.numeric(digits) && length(digits) == 1 && digits >= 0,
    "`smd_threshold` doit \u00eatre num\u00e9rique positif" =
      is.numeric(smd_threshold) && length(smd_threshold) == 1 && smd_threshold > 0
  )

  is_latex <- knitr::is_latex_output()
  is_html  <- !is_latex

  # --- Variable de groupement ---
  if (has_lhs) {
    outcome_var  <- formula_vars[1]
    outcome_data <- data[[outcome_var]]

    if (all(is.na(outcome_data))) {
      stop(sprintf("La variable de groupement `%s` ne contient que des NA.",
                   outcome_var), call. = FALSE)
    }

    n_groups <- length(unique(na.omit(outcome_data)))

    if (n_groups < 2 && isTRUE(test)) {
      warning(sprintf(
        "La variable `%s` n'a qu'un seul niveau : tests d\u00e9sactiv\u00e9s.",
        outcome_var), call. = FALSE)
      test <- FALSE
    }
  } else {
    # Formule one-sided (~ . ou ~ x1 + x2) : pas de groupement
    outcome_var  <- NULL
    outcome_data <- NULL
    n_groups     <- 0
    if (isTRUE(test)) {
      .inform("Formule one-sided : tests d\u00e9sactiv\u00e9s (pas de variable de groupement).")
      test <- FALSE
    }
  }

  if (show_smd && n_groups != 2) {
    if (n_groups == 0) {
      .inform("Formule one-sided : SMD d\u00e9sactiv\u00e9 (pas de groupement).")
    } else {
      warning("SMD requiert exactement 2 groupes. show_smd d\u00e9sactiv\u00e9.",
              call. = FALSE)
    }
    show_smd <- FALSE
  }

  # ============================================================================
  # 2. Envelopper les tests forcés dans la formule
  # ============================================================================

  wrap_formula_tests <- function(formula, mapping) {
    if (is.null(mapping) || !length(mapping)) return(formula)
    tt  <- terms(formula)
    rhs <- attr(tt, "term.labels")
    if (!length(rhs)) return(formula)

    is_call <- grepl("\\(", rhs)
    rhs_new <- rhs

    for (nm in names(mapping)) {
      test_nm <- tolower(mapping[[nm]])
      if (!test_nm %in% c("fe", "chisq", "trend")) {
        warning(sprintf("Test inconnu ignor\u00e9 pour `%s` : '%s'", nm, mapping[[nm]]),
                call. = FALSE)
        next
      }
      idx <- which(rhs == nm & !is_call)
      if (length(idx) == 0) {
        warning(sprintf(
          "force_tests : variable `%s` non trouv\u00e9e dans la formule.",
          nm), call. = FALSE)
        next
      }
      rhs_new[idx] <- sprintf("%s(%s)", test_nm, nm)
    }

    lhs <- deparse(formula[[2L]])
    as.formula(paste(lhs, "~", paste(rhs_new, collapse = " + ")),
               env = environment(formula))
  }

  formula2 <- tryCatch(
    wrap_formula_tests(formula, force_tests),
    error = function(e) {
      .inform("force_tests ignor\u00e9 (", conditionMessage(e), ")")
      formula
    }
  )

  # ============================================================================
  # 3. Configuration tableby avec labels SAMPL
  # ============================================================================

  .inform("Construction des param\u00e8tres `tableby.control`\u2026")

  stats_labels <- list(
    meansd      = if (show_ci95) "Moyenne (ET) [IC95%]" else "Moyenne (ET)",
    medianq1q3  = "M\u00e9diane [Q1; Q3]",
    medianrange = "M\u00e9diane (min; max)",
    q1q3        = "Q1; Q3",
    range       = "Min; Max",
    Nmiss       = "Donn\u00e9es manquantes",
    Nmiss2      = "Manquants",
    sum         = "n"
  )

  ctrl <- arsenal::tableby.control(
    cat.stats      = c("Nmiss", "countpct"),
    numeric.stats  = numeric.stats,
    stats.labels   = stats_labels,
    digits         = digits,
    digits.p       = 3,
    digits.pct     = 1,
    digits.count   = 0,
    cat.simplify   = cat.simplify,
    test           = test,
    total          = total,
    total.pos      = total.pos,
    cat.test       = cat.test,
    test.always    = test.always,
    cat.droplevels = cat.droplevels
  )

  # ============================================================================
  # 4. Appel tableby
  # ============================================================================

  .inform("Calcul `arsenal::tableby`\u2026")

  if (!is.null(simulate.p.value) &&
      !(is.logical(simulate.p.value) && length(simulate.p.value) == 1L)) {
    stop("`simulate.p.value` doit \u00eatre TRUE/FALSE ou NULL.", call. = FALSE)
  }
  if (!is.null(B) &&
      !(is.numeric(B) && length(B) == 1L && is.finite(B) && B > 0)) {
    stop("`B` doit \u00eatre un entier positif (ou NULL).", call. = FALSE)
  }
  if (!is.null(B) && is.null(simulate.p.value)) {
    warning("`B` est fourni mais `simulate.p.value` est NULL : `B` sera ignor\u00e9.")
  }

  args_tb <- list(formula = formula2, data = data, control = ctrl)
  if (!is.null(simulate.p.value)) args_tb$simulate.p.value <- simulate.p.value
  if (!is.null(B))                args_tb$B                <- B

  tbl <- tryCatch(
    do.call(arsenal::tableby, args_tb),
    error = function(e) {
      stop(sprintf("Erreur dans arsenal::tableby : %s", conditionMessage(e)),
           call. = FALSE)
    }
  )

  # ============================================================================
  # 5. Résumé et extraction des notes
  # ============================================================================

  .inform("G\u00e9n\u00e9ration du r\u00e9sum\u00e9\u2026")
  st <- summary(tbl, text = FALSE, pfootnote = FALSE)

  notes <- unique(unlist(lapply(st$object, function(x) x[["test"]])))
  notes <- notes[!is.na(notes) & nzchar(notes)]

  tab_df <- as.data.frame(st)

  if (!is_latex) {
    pcol <- ncol(tab_df)
    tab_df[[pcol]] <- gsub("^\\s*<\\s*", "&lt; ", tab_df[[pcol]], perl = TRUE)
  }

  first_raw <- tab_df[[1L]]
  tab_df[[1L]] <- gsub("\\*\\*(.*?)\\*\\*", "\\1", tab_df[[1L]])

  # ============================================================================
  # 6. Normalisation HTML/LaTeX
  # ============================================================================

  if (is_latex) {
    tab_df[] <- lapply(tab_df, function(x) gsub("<[^>]+>", "", x, perl = TRUE))
    tab_df[[1L]] <- gsub("&nbsp;", "~", tab_df[[1L]], fixed = TRUE)
  } else {
    tab_df[[1L]] <- gsub("&nbsp;", "\u00A0", tab_df[[1L]], fixed = TRUE)
    tab_df[] <- lapply(tab_df, function(col)
      ifelse(col == "NA", "<span class='na-cell'>NA</span>", col))
  }

  missing_rows <- which(grepl("Donn\u00e9es manquantes|Manquants",
                              tab_df[[1L]], fixed = FALSE))
  indent_pat <- "^(\\s+|&nbsp;|\\x{00A0})+"
  var_rows   <- setdiff(
    which(!grepl(indent_pat, first_raw, perl = TRUE)),
    missing_rows
  )

  tab_df[] <- lapply(tab_df, function(col) {
    if (is_html) {
      gsub("\\^(\\d+)\\^", "<sup>\\1</sup>", col, perl = TRUE)
    } else if (is_latex) {
      gsub("\\^(\\d+)\\^", "^{\\\\scriptsize \\1}", col, perl = TRUE)
    } else col
  })

  # ============================================================================
  # 7. SAMPL : Format n/N (%) pour catégorielles
  # ============================================================================

  if (show_n_percent) {
    .inform("Conversion au format n/N (%)\u2026")

    col_totals <- sapply(names(tab_df), function(cn) {
      m <- regmatches(cn, regexec("\\(N\\s*=\\s*(\\d+)\\)", cn,
                                  ignore.case = TRUE))[[1]]
      if (length(m) >= 2) as.integer(m[2]) else NA_integer_
    })

    count_pct_pattern <- "^\\s*(\\d+)\\s*\\(([\\d.]+)\\s*%\\s*\\)\\s*$"
    data_cols_np <- 2:(ncol(tab_df) - if (test) 1 else 0)

    for (row_idx in seq_len(nrow(tab_df))) {
      if (row_idx %in% var_rows || row_idx %in% missing_rows) next
      for (col_idx in data_cols_np) {
        cell_val <- as.character(tab_df[row_idx, col_idx])
        mr <- regmatches(cell_val,
                         regexec(count_pct_pattern, cell_val, perl = TRUE))[[1]]
        if (length(mr) >= 3) {
          N_val <- col_totals[col_idx]
          if (!is.na(N_val)) {
            tab_df[row_idx, col_idx] <- sprintf("%s/%d (%s%%)",
                                                mr[2], N_val, mr[3])
          }
        }
      }
    }
  }

  # ============================================================================
  # 8. SAMPL : IC95% aux moyennes
  # ============================================================================

  if (show_ci95) {
    .inform("Ajout des IC95% aux moyennes\u2026")

    mean_pattern <- "moyenne\\s*\\(|mean\\s*\\("
    mean_rows <- which(grepl(mean_pattern, tab_df[[1L]],
                             ignore.case = TRUE, perl = TRUE))

    if (length(mean_rows) > 0) {
      # Résoudre les variables prédictives selon le type de formule
      if (has_lhs) {
        predictor_vars <- formula_vars[-1]
      } else if ("." %in% formula_vars) {
        predictor_vars <- setdiff(names(data), if (!is.null(outcome_var)) outcome_var else character(0))
      } else {
        predictor_vars <- formula_vars
      }

      var_labels <- setNames(
        vapply(predictor_vars, function(v) {
          lbl <- attr(data[[v]], "label")
          if (is.null(lbl) || !nzchar(lbl)) v else as.character(lbl)
        }, character(1)),
        predictor_vars
      )

      data_cols_ci <- 2:(ncol(tab_df) - if (test) 1 else 0)
      col_names_ci <- names(tab_df)[data_cols_ci]

      group_levels <- if (is.null(outcome_data)) {
        character(0)
      } else if (is.factor(outcome_data)) {
        levels(outcome_data)
      } else {
        unique(na.omit(outcome_data))
      }

      for (mr_idx in mean_rows) {
        parent_idx <- max(var_rows[var_rows < mr_idx], na.rm = TRUE)
        if (is.infinite(parent_idx)) next

        var_label_display <- trimws(gsub("\u00A0|&nbsp;", " ",
                                         tab_df[[1L]][parent_idx]))

        var_name <- NULL
        for (pv in predictor_vars) {
          lbl_clean <- trimws(gsub("\u00A0|&nbsp;", " ", var_labels[pv]))
          if (tolower(lbl_clean) == tolower(var_label_display) ||
              tolower(pv) == tolower(var_label_display)) {
            var_name <- pv
            break
          }
        }

        if (is.null(var_name) || !is.numeric(data[[var_name]])) next

        for (i in seq_along(data_cols_ci)) {
          col_idx <- data_cols_ci[i]
          col_name_clean <- col_names_ci[i]
          col_name_clean <- gsub("\\s*\\(N\\s*=\\s*\\d+\\)\\s*", "",
                                 col_name_clean, ignore.case = TRUE)
          col_name_clean <- gsub("\u00A0|&nbsp;", " ", col_name_clean)
          col_name_clean <- trimws(col_name_clean)

          if (tolower(col_name_clean) %in%
              c("total", "overall", "all", "ensemble")) {
            grp_data <- data[[var_name]]
          } else if (is.null(outcome_data)) {
            # One-sided formula : toutes les données
            grp_data <- data[[var_name]]
          } else {
            grp_match <- which(
              tolower(as.character(group_levels)) == tolower(col_name_clean))
            if (length(grp_match) == 0) {
              grp_match <- which(
                grepl(col_name_clean, as.character(group_levels),
                      ignore.case = TRUE) |
                  sapply(as.character(group_levels), function(lvl)
                    grepl(lvl, col_name_clean, ignore.case = TRUE))
              )
            }
            if (length(grp_match) == 0) {
              grp_data <- data[[var_name]][outcome_data == col_name_clean]
            } else {
              grp_data <- data[[var_name]][
                outcome_data == group_levels[grp_match[1]]]
            }
          }

          grp_data <- grp_data[!is.na(grp_data)]
          if (length(grp_data) < 2) next

          ci <- .mean_ci95(grp_data, digits = digits)
          current_val <- trimws(as.character(tab_df[mr_idx, col_idx]))

          if (!is.na(ci[1]) && !grepl("\\[", current_val)) {
            tab_df[mr_idx, col_idx] <- sprintf(
              "%s [%.*f; %.*f]", current_val, digits, ci[1], digits, ci[2])
          }
        }
      }
    }
  }

  # ============================================================================
  # 9. SAMPL : Colonne SMD
  # ============================================================================

  smd_values <- NULL

  if (show_smd && n_groups == 2 && !is.null(outcome_data)) {
    .inform("Calcul des SMD\u2026")

    predictor_vars <- if (has_lhs) formula_vars[-1]
    else if ("." %in% formula_vars) setdiff(names(data), character(0))
    else formula_vars
    smd_col <- rep("", nrow(tab_df))

    for (i in seq_along(var_rows)) {
      vr <- var_rows[i]
      var_name_display <- tab_df[[1L]][vr]

      var_name <- NULL
      for (pv in predictor_vars) {
        lbl <- attr(data[[pv]], "label")
        if (!is.null(lbl) &&
            grepl(gsub("[^[:alnum:]]", ".", lbl),
                  var_name_display, ignore.case = TRUE)) {
          var_name <- pv; break
        }
        if (grepl(pv, var_name_display, ignore.case = TRUE)) {
          var_name <- pv; break
        }
      }

      if (!is.null(var_name)) {
        var_data <- data[[var_name]]
        if (is.numeric(var_data)) {
          smd_result <- .calc_smd(var_data, outcome_data, digits = digits)
          smd_col[vr] <- smd_result$formatted
          smd_values  <- c(smd_values, smd_result$smd)
        } else {
          smd_col[vr] <- .calc_smd_cat(var_data, outcome_data, digits = digits)
          smd_val <- suppressWarnings(
            as.numeric(gsub("\\[.*", "", smd_col[vr])))
          smd_values <- c(smd_values, smd_val)
        }
      }
    }

    pcol_before <- ncol(tab_df)
    if (test) {
      tab_df <- cbind(
        tab_df[, 1:(pcol_before - 1), drop = FALSE],
        SMD = smd_col,
        tab_df[, pcol_before, drop = FALSE]
      )
    } else {
      tab_df$SMD <- smd_col
    }
  }

  # ============================================================================
  # 10. Arrondi pour variables integer
  # ============================================================================

  starts <- var_rows
  ends   <- c(var_rows[-1] - 1L, nrow(tab_df))

  .norm_lbl <- function(x) {
    x <- gsub("\u00A0|&nbsp;", " ", x)
    x <- gsub("[\u2010\u2011\u2012\u2013\u2014\u2212]", "-", x)
    x <- gsub("\\s+", " ", trimws(x))
    tolower(x)
  }

  .names      <- names(data)
  .names_norm <- .norm_lbl(.names)

  safe_label <- function(x) {
    val <- attr(x, "label", exact = TRUE)
    if (is.null(val) || length(val) == 0L) return(NA_character_)
    as.character(val[[1L]])
  }

  .lab_attr <- vapply(data, safe_label,
                      FUN.VALUE = character(1), USE.NAMES = FALSE)
  .lab_norm <- .norm_lbl(ifelse(is.na(.lab_attr), "", .lab_attr))

  resolve_varname <- function(display_label) {
    s <- .norm_lbl(display_label)
    i <- match(s, .names_norm)
    if (!is.na(i)) return(.names[i])
    j <- match(s, .lab_norm)
    if (!is.na(j)) return(.names[j])
    NA_character_
  }

  round_nums_in_string <- function(x) {
    if (is.na(x) || !nzchar(x)) return(x)
    if (is_html && grepl("na-cell", x, fixed = TRUE)) return(x)
    m <- gregexpr("(-?\\d+(?:[\\.,]\\d+)?)", x, perl = TRUE)
    if (all(m[[1]] == -1)) return(x)
    toks <- regmatches(x, m)[[1]]
    repl <- vapply(toks, function(tok) {
      num <- suppressWarnings(as.numeric(gsub(",", ".", tok, fixed = TRUE)))
      if (is.na(num)) tok
      else sub("\\.0+$", "", formatC(round(num, 0), format = "f", digits = 0))
    }, character(1))
    regmatches(x, m) <- list(repl)
    x
  }

  for (b in seq_along(starts)) {
    varname <- resolve_varname(tab_df[[1L]][starts[b]])
    if (!is.na(varname) && is.integer(data[[varname]])) {
      rows_b <- starts[b]:ends[b]
      labs   <- .norm_lbl(tab_df[[1L]][rows_b])
      is_median <- grepl("^m[e\u00e9]diane", labs, perl = TRUE)
      is_quart  <- grepl("^(quartiles|q1)", labs, perl = TRUE)
      target_rows <- rows_b[is_median | is_quart]
      if (length(target_rows)) {
        for (r in target_rows) {
          for (cc in 2:ncol(tab_df)) {
            if (!names(tab_df)[cc] %in% c("SMD", "p value")) {
              tab_df[r, cc] <- round_nums_in_string(tab_df[r, cc])
            }
          }
        }
      }
    }
  }

  # ============================================================================
  # 11. P-values formatées avec notes
  # ============================================================================

  pv <- tryCatch(arsenal::pvalue(tbl), error = function(e) NULL)

  if (!is.null(pv) && length(var_rows)) {
    if (is.data.frame(pv)) {
      pv_num <- suppressWarnings(as.numeric(pv[[1L]]))
    } else if (is.matrix(pv)) {
      pv_num <- suppressWarnings(as.numeric(pv[, 1L]))
    } else {
      pv_num <- suppressWarnings(as.numeric(pv))
    }

    fmt_p <- vapply(pv_num, function(p) {
      if (is.na(p)) return("NA")
      if (p < 1e-3) {
        if (is_html) "&lt; 0.001" else "< 0.001"
      } else {
        sprintf("%.3f", p)
      }
    }, character(1))

    tests <- vapply(st$object, function(o) {
      t <- o[["test"]]
      if (is.null(t) || !nzchar(t)) NA_character_ else as.character(t)
    }, character(1))
    note_idx <- match(tests, notes)

    vals <- vapply(seq_along(var_rows), function(i) {
      ptxt <- fmt_p[i]
      if (identical(ptxt, "NA")) {
        if (is_html) "<span class='na-cell'>NA</span>" else "NA"
      } else if (isTRUE(p_as_footnote) && !is.na(note_idx[i])) {
        paste0(ptxt, .sup_unicode(note_idx[i]))
      } else {
        ptxt
      }
    }, character(1))

    p_col_idx <- which(names(tab_df) == "p value")
    if (length(p_col_idx) == 0) p_col_idx <- ncol(tab_df)

    tab_df[var_rows, p_col_idx] <- vals
  }

  # ============================================================================
  # 12. Rendu kable
  # ============================================================================

  .inform("Rendu kable\u2026")

  kbl <- knitr::kable(
    tab_df,
    caption  = caption,
    format   = if (is_latex) "latex" else "html",
    escape   = is_latex
  )

  # Styling HTML : full_width = TRUE garantit que le <tfoot> colspan

  # s'étend sur toute la largeur du tableau
  if (is_html) {
    kbl <- kbl |>
      kableExtra::kable_styling(
        bootstrap_options = c("striped", "condensed"),
        full_width        = TRUE
      )
  }

  bg_var   <- if (is_html) "#f2f2f2" else NULL
  bg_miss  <- if (is_html) "#FFFAF9" else NULL
  col_miss <- if (is_html) "#f04e28" else NULL


  kbl <- kbl |>
    .row_spec_safe(var_rows,     bold   = TRUE, background = bg_var) |>
    .row_spec_safe(missing_rows, italic = TRUE, background = bg_miss,
                   color = col_miss)

  # SMD > seuil
  if (show_smd && !is.null(smd_values)) {
    notes <- c(notes, sprintf(
      "SMD : Standardized Mean Difference (|SMD| > %.1f indique un d\u00e9s\u00e9quilibre). Pour les variables cat\u00e9gorielles : SMD max parmi les niveaux.",
      smd_threshold
    ))
  }

  # Notes de bas de page
  .footnotes_pending <- FALSE
  if (length(notes)) {
    if (is_latex) {
      notes_safe <- .make_latex_safe(
        gsub("<[^>]+>", "", notes, perl = TRUE))
      kbl <- kbl |>
        kableExtra::footnote(
          general            = paste0(seq_along(notes_safe), ". ",
                                      notes_safe, collapse = " \\par "),
          general_title      = "",
          footnote_as_chunk  = FALSE
        )
    } else {
      # HTML : on injecte le <tfoot> APRÈS toutes les opérations kableExtra
      # (voir bloc "Injection footnotes HTML" plus bas)
      .footnotes_pending <- TRUE
    }
  }

  # Largeurs (HTML)
  ncol_tab <- ncol(tab_df)
  if (identical(width, "auto") && is_html) {
    kbl <- kbl |> kableExtra::column_spec(1, width = "150px")
    if (isTRUE(test)) {
      kbl <- kbl |> kableExtra::column_spec(ncol_tab, width = "60px")
    }
    if (show_smd) {
      smd_col_idx <- which(names(tab_df) == "SMD")
      if (length(smd_col_idx)) {
        kbl <- kbl |> kableExtra::column_spec(smd_col_idx, width = "100px")
      }
    }
    data_cols_w <- setdiff(
      2:(ncol_tab - if (test) 1 else 0),
      which(names(tab_df) == "SMD"))
    if (length(data_cols_w) > 0) {
      kbl <- kbl |> kableExtra::column_spec(data_cols_w, width = "120px")
    }
  }

  # --------------------------------------------------------------------------
  # Injection footnotes HTML (après toutes les opérations kableExtra)
  # --------------------------------------------------------------------------
  if (isTRUE(.footnotes_pending) && is_html && length(notes)) {
    ncol_foot <- ncol(tab_df)
    notes_text <- paste0(
      seq_along(notes), ". ", notes,
      collapse = "<br/>"
    )
    tfoot_html <- paste0(
      "\n<tfoot><tr><td style=\"padding: 0.3em 0.5em; ",
      "font-size: 80%; font-style: italic; ",
      "border-top: 1px solid #999; ",
      "text-align: left;\" colspan=\"", ncol_foot, "\">",
      notes_text,
      "</td></tr></tfoot>"
    )
    kbl_str <- sub("</table>", paste0(tfoot_html, "\n</table>"),
                   as.character(kbl), fixed = TRUE)
    kbl <- structure(kbl_str,
                     format = "html",
                     class  = class(kbl))
  }

  # ============================================================================
  # 13. Sauvegarde (Word, PDF, HTML)
  # ============================================================================

  saved_files <- character(0)

  if (isTRUE(save)) {
    .inform("Sauvegarde des fichiers\u2026")

    # Créer le dossier
    if (!dir.exists(save_dir)) {
      dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)
      .inform(sprintf("  Dossier cr\u00e9\u00e9 : %s", save_dir))
    }

    # Nom de base
    if (is.null(save_name) || !nzchar(save_name)) {
      # Générer depuis la formule
      f_str <- gsub("[^[:alnum:]_]+", "_", deparse(formula, width.cutoff = 60)[1])
      f_str <- gsub("_+", "_", f_str)
      f_str <- gsub("^_|_$", "", f_str)
      if (nchar(f_str) > 60) f_str <- substr(f_str, 1, 60)
      save_name <- paste0("tbl_one_", f_str, "_", format(Sys.time(), "%Y%m%d"))
    }

    base_path <- file.path(save_dir, save_name)

    # ------------------------------------------------------------------
    # Préparer un data.frame « propre » pour l'export (sans HTML)
    # ------------------------------------------------------------------
    .clean_for_export <- function(df) {
      df[] <- lapply(df, function(col) {
        col <- gsub("<[^>]+>", "", col, perl = TRUE)
        col <- gsub("&lt;", "<", col, fixed = TRUE)
        col <- gsub("&nbsp;", " ", col, fixed = TRUE)
        col <- gsub("\u00A0", " ", col, fixed = TRUE)
        col
      })
      df
    }

    tab_clean <- .clean_for_export(tab_df)

    # Nettoyer pour flextable : reset row names, noms de colonnes valides
    rownames(tab_clean) <- NULL
    # S'assurer que la première colonne a un nom non vide
    if (is.na(names(tab_clean)[1]) || !nzchar(names(tab_clean)[1])) {
      names(tab_clean)[1] <- "Variable"
    }

    # Borner les indices de lignes pour les exports
    n_clean <- nrow(tab_clean)
    var_rows_safe     <- var_rows[var_rows <= n_clean]
    missing_rows_safe <- missing_rows[missing_rows <= n_clean]

    # ------------------------------------------------------------------
    # Export DOCX via flextable + officer
    # ------------------------------------------------------------------
    if ("docx" %in% save_formats) {
      docx_ok <- requireNamespace("flextable", quietly = TRUE) &&
        requireNamespace("officer", quietly = TRUE)

      if (!docx_ok) {
        warning(
          "Export DOCX impossible : installer `flextable` et `officer`.\n",
          "  install.packages(c('flextable', 'officer'))",
          call. = FALSE
        )
      } else {
        tryCatch({
          ft <- flextable::flextable(tab_clean)
          ft <- flextable::set_table_properties(ft, layout = "autofit")
          ft <- flextable::fontsize(ft, size = 9, part = "all")
          ft <- flextable::font(ft, fontname = "Calibri", part = "all")

          # Gras pour les lignes variables
          if (length(var_rows_safe)) {
            ft <- flextable::bold(ft, i = var_rows_safe, part = "body")
            ft <- flextable::bg(ft, i = var_rows_safe, bg = "#f2f2f2",
                                part = "body")
          }

          # Italique + couleur pour données manquantes
          if (length(missing_rows_safe)) {
            ft <- flextable::italic(ft, i = missing_rows_safe, part = "body")
            ft <- flextable::color(ft, i = missing_rows_safe, color = "#f04e28",
                                   part = "body")
          }

          # En-tête gras
          ft <- flextable::bold(ft, part = "header")
          ft <- flextable::bg(ft, bg = "#4472C4", part = "header")
          ft <- flextable::color(ft, color = "white", part = "header")

          # Bordures
          std_border <- officer::fp_border(color = "#D9D9D9", width = 0.5)
          ft <- flextable::border_outer(ft, border = std_border)
          ft <- flextable::border_inner(ft, border = std_border)

          # Caption
          if (!is.null(caption)) {
            ft <- flextable::set_caption(ft, caption = caption)
          }

          # Notes de bas de page
          if (length(notes)) {
            notes_clean <- gsub("<[^>]+>", "", notes, perl = TRUE)
            footer_text <- paste0(seq_along(notes_clean), ". ",
                                  notes_clean, collapse = "\n")
            ft <- flextable::add_footer_lines(ft, values = footer_text)
            ft <- flextable::fontsize(ft, size = 7, part = "footer")
            ft <- flextable::italic(ft, part = "footer")
          }

          # Écrire dans un document Word
          doc <- officer::read_docx()

          # Titre
          if (!is.null(caption)) {
            doc <- officer::body_add_par(doc, caption,
                                         style = "heading 2")
          }

          doc <- flextable::body_add_flextable(doc, ft)

          # Métadonnées
          doc <- officer::body_add_par(
            doc,
            sprintf("G\u00e9n\u00e9r\u00e9 le %s par tbl_one()",
                    format(Sys.time(), "%d/%m/%Y \u00e0 %H:%M")),
            style = "Normal"
          )

          out_docx <- paste0(base_path, ".docx")
          print(doc, target = out_docx)
          saved_files <- c(saved_files, out_docx)
          .inform(sprintf("  DOCX : %s", out_docx))
        }, error = function(e) {
          warning(sprintf("Erreur export DOCX : %s", conditionMessage(e)),
                  call. = FALSE)
        })
      }
    }

    # ------------------------------------------------------------------
    # Export PDF via rmarkdown (temporaire) ou save_kable
    # ------------------------------------------------------------------
    if ("pdf" %in% save_formats) {
      out_pdf <- paste0(base_path, ".pdf")

      # Méthode 1 : rmarkdown si disponible (meilleure qualité)
      rmd_ok <- requireNamespace("rmarkdown", quietly = TRUE)

      # Fallback : kableExtra::save_kable (défini ici pour être accessible partout)
      .try_save_kable_pdf <- function(kbl, path, verbose) {
        tryCatch({
          if (requireNamespace("kableExtra", quietly = TRUE)) {
            kableExtra::save_kable(kbl, file = path)
            if (file.exists(path)) {
              .inform(sprintf("  PDF (save_kable) : %s", path))
              saved_files <<- c(saved_files, path)
            }
          }
        }, error = function(e) {
          warning(sprintf("Erreur export PDF : %s\n  Installer rmarkdown + tinytex ou webshot2.",
                          conditionMessage(e)), call. = FALSE)
        })
      }

      if (rmd_ok) {
        tryCatch({
          # Vérifier que tinytex ou une installation LaTeX existe
          has_latex <- requireNamespace("tinytex", quietly = TRUE) &&
            tinytex::is_tinytex() ||
            nzchar(Sys.which("pdflatex")) ||
            nzchar(Sys.which("xelatex"))

          if (!has_latex) {
            warning(
              "Export PDF impossible : aucune installation LaTeX d\u00e9tect\u00e9e.\n",
              "  Installer tinytex : tinytex::install_tinytex()",
              call. = FALSE
            )
          } else {
            # Créer un Rmd temporaire
            tmp_rmd <- tempfile(fileext = ".Rmd")

            # Préparer le tableau pour LaTeX
            kbl_pdf <- knitr::kable(
              .clean_for_export(tab_df),
              caption = caption,
              format  = "latex",
              escape  = TRUE,
              booktabs = TRUE
            ) |>
              kableExtra::kable_styling(
                latex_options = c("striped", "hold_position", "scale_down"),
                font_size = 9
              )

            if (length(notes)) {
              notes_clean <- gsub("<[^>]+>", "", notes, perl = TRUE)
              kbl_pdf <- kbl_pdf |>
                kableExtra::footnote(
                  general           = paste0(seq_along(notes_clean), ". ",
                                             notes_clean, collapse = " "),
                  general_title     = "",
                  footnote_as_chunk = TRUE
                )
            }

            rmd_content <- paste0(
              "---\n",
              "output:\n",
              "  pdf_document:\n",
              "    latex_engine: xelatex\n",
              "    keep_tex: false\n",
              "geometry: margin=1.5cm\n",
              "header-includes:\n",
              "  - \\usepackage{booktabs}\n",
              "  - \\usepackage{longtable}\n",
              "  - \\usepackage{array}\n",
              "  - \\usepackage{multirow}\n",
              "  - \\usepackage[table]{xcolor}\n",
              "  - \\usepackage{float}\n",
              "---\n\n",
              "```{r echo=FALSE, results='asis'}\n",
              "cat(knitr::knit_print(kbl_pdf))\n",
              "```\n"
            )

            writeLines(rmd_content, tmp_rmd)

            rmarkdown::render(
              input       = tmp_rmd,
              output_file = basename(out_pdf),
              output_dir  = dirname(out_pdf),
              envir       = new.env(parent = environment()),
              quiet       = !verbose
            )

            unlink(tmp_rmd)
            if (file.exists(out_pdf)) {
              saved_files <- c(saved_files, out_pdf)
              .inform(sprintf("  PDF : %s", out_pdf))
            }
          }
        }, error = function(e) {
          warning(sprintf("Erreur export PDF via rmarkdown : %s",
                          conditionMessage(e)), call. = FALSE)
          # Fallback : save_kable (nécessite webshot2)
          .try_save_kable_pdf(kbl, out_pdf, verbose)
        })
      } else {
        .try_save_kable_pdf(kbl, out_pdf, verbose)
      }
    }

    # ------------------------------------------------------------------
    # Export HTML (bonus)
    # ------------------------------------------------------------------
    if ("html" %in% save_formats) {
      out_html <- paste0(base_path, ".html")
      tryCatch({
        kableExtra::save_kable(kbl, file = out_html, self_contained = TRUE)
        saved_files <- c(saved_files, out_html)
        .inform(sprintf("  HTML : %s", out_html))
      }, error = function(e) {
        warning(sprintf("Erreur export HTML : %s", conditionMessage(e)),
                call. = FALSE)
      })
    }

    # Résumé
    if (length(saved_files)) {
      message(sprintf("[tbl_one] %d fichier(s) sauvegard\u00e9(s) dans '%s/' :",
                      length(saved_files), save_dir))
      for (f in saved_files) message("  \u2714 ", f)
    }
  }

  # ============================================================================
  # 14. Objet retourné
  # ============================================================================

  result <- structure(
    list(
      kable       = kbl,
      data        = tab_df,
      tableby     = tbl,
      formula     = formula,
      saved_files = saved_files,
      notes       = notes,
      call        = .call
    ),
    class = "tbl_one_result"
  )

  .inform("Termin\u00e9.")
  return(result)
}


# ==============================================================================
# Méthodes S3 pour tbl_one_result
# ==============================================================================

#' @export
print.tbl_one_result <- function(x, ...) {
  print(x$kable)
  invisible(x)
}

#' @export
knit_print.tbl_one_result <- function(x, ...) {
  knitr::knit_print(x$kable, ...)
}

#' @export
summary.tbl_one_result <- function(object, ...) {
  cat("--- tbl_one_result ---\n")
  cat("Formule :", deparse(object$formula), "\n")
  cat("Dimensions tableau :", nrow(object$data), "lignes x",
      ncol(object$data), "colonnes\n")
  if (length(object$notes)) {
    cat("Notes :\n")
    for (i in seq_along(object$notes)) {
      cat(sprintf("  %d. %s\n", i, object$notes[i]))
    }
  }
  if (length(object$saved_files)) {
    cat("Fichiers sauvegard\u00e9s :\n")
    for (f in object$saved_files) cat("  \u2714", f, "\n")
  }
  invisible(object)
}
