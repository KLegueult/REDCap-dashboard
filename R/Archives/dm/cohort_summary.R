# =============================================================================
# R/dm/cohort_summary.R — Synthèse descriptive d'une cohorte
# =============================================================================
# EXPORTE   : cohort_summary
# DÉPEND DE : prepare_analysis_dataset, descriptive_table, gtsummary (suggéré),
#             quack_density (suggéré pour les distributions)
#
# Orchestre les éléments d'un rapport descriptif standardisé pour une cohorte
# (`main` ou nom d'un fichier `config/<name>.yml`). Renvoie une liste prête à
# être consommée par un template Quarto :
#   - n_records, flowchart_pdf
#   - vars (dependent / interest / adjustment / missing)
#   - table1 (gtsummary, groupé par dependent si défini, sinon overall)
#   - distributions (list de ggplots, une par variable numérique)
#   - missing (audit data.table : variable, n_missing, pct_missing)
# =============================================================================


#' Synthèse descriptive d'une cohorte
#'
#' @param project Sortie de `import_redcap_project()`.
#' @param cohort `"main"` (défaut, lit `CONFIG$analysis$variables` si défini)
#'   ou nom d'une sous-cohorte (lit `config/<cohort>.yml > variables`).
#' @return Liste `cohort`, `n_records`, `flowchart_pdf`, `vars`, `table1`,
#'   `distributions`, `missing`, `diagnostics`. Le slot `diagnostics`
#'   contient les éventuels problèmes rencontrés (variables introuvables,
#'   variables 100 % NA, constantes, erreurs de `tbl_summary()`, etc.).
#' @export
cohort_summary <- function(project, cohort = "main") {

  if (!inherits(project, "redcap_project")) {
    stop("`project` doit être un `redcap_project`.", call. = FALSE)
  }

  # ---- 0) Conteneur de diagnostics QC --------------------------------------
  diagnostics <- list(
    prepare_error  = NULL,   # erreur de prepare_analysis_dataset()
    vars_missing   = character(),  # vars YAML absentes du dataset wide
    qc_issues      = data.table::data.table(
      variable = character(),
      issue    = character(),
      detail   = character()
    ),
    table1_error   = NULL,   # message d'erreur tbl_summary() le cas échéant
    table1_dropped = character()  # vars dropées par le QC avant tbl_summary
  )

  # ---- 1) Récupération des données et de la config de la cohorte ----------
  if (identical(cohort, "main")) {
    cohort_data   <- project$data
    flowchart_pdf <- .cohort_flowchart_pdf("main")
    flowchart_full <- project$selection$flowchart_full
    cfg_vars <- if (exists("CONFIG", envir = .GlobalEnv))
      get("CONFIG", envir = .GlobalEnv)$analysis$variables else NULL
    n_records <- if (length(cohort_data))
      data.table::uniqueN(cohort_data[[1]][[1]]) else 0L
  } else {
    sub <- project$selection[[cohort]]
    if (is.null(sub)) {
      stop(sprintf("Sous-cohorte '%s' introuvable dans project$selection",
                   cohort), call. = FALSE)
    }
    cohort_data   <- sub$data
    flowchart_pdf <- .cohort_flowchart_pdf(cohort)
    flowchart_full <- sub$flowchart_full
    yml_path <- file.path("config", paste0(cohort, ".yml"))
    cfg_vars <- if (file.exists(yml_path))
      yaml::read_yaml(yml_path)$variables else NULL
    n_records <- length(sub$ids %||% character())
  }

  # ---- 1bis) Tableau des exclusions par critère ---------------------------
  # Pour chaque critère du flowchart : nombre exclus, % exclus, liste des
  # record_id exclus (utile pour vérification clinique). Si la list-column
  # `ids_exclus` n'est pas dispo (anciennes runs targets), on ne fournit que
  # le résumé numérique.
  exclusions_table <- if (!is.null(flowchart_full) &&
                          data.table::is.data.table(flowchart_full) &&
                          nrow(flowchart_full) > 0L) {
    .build_exclusions_table(flowchart_full)
  } else {
    NULL
  }

  vars_dep <- cfg_vars$dependent  %||% character()
  vars_int <- cfg_vars$interest   %||% character()
  vars_adj <- cfg_vars$adjustment %||% character()
  vars_all <- unique(c(vars_dep, vars_int, vars_adj))

  # ---- 2) Dataset à plat ---------------------------------------------------

  dt_name <- if (identical(cohort, "main")) {
    "dt_analyse"
  } else {
    paste0("dt_", cohort)
  }

  dt <- NULL

  # 1) Priorité au dataset analytique déjà chargé par targets : dt_sophie, dt_chloe...
  if (exists(dt_name, envir = .GlobalEnv, inherits = FALSE)) {
    dt <- get(dt_name, envir = .GlobalEnv)
  }

  # 2) Fallback possible pour la cohorte main
  if (is.null(dt) && identical(cohort, "main")) {
    for (candidate in c("dt_main", "dt_analyse", "dt_analysis")) {
      if (exists(candidate, envir = .GlobalEnv, inherits = FALSE)) {
        dt <- get(candidate, envir = .GlobalEnv)
        break
      }
    }
  }

  # 3) Dernier recours : reconstruction depuis project$selection[[cohort]]$data
  if (is.null(dt)) {
    dt <- tryCatch(
      prepare_analysis_dataset(cohort_data),
      error = function(e) {
        msg <- conditionMessage(e)
        diagnostics$prepare_error <<- msg
        warning(
          sprintf(
            "[cohort_summary:%s] prepare_analysis_dataset() a échoué : %s",
            cohort, msg
          ),
          call. = FALSE
        )
        NULL
      }
    )
  }

  if (!is.null(dt)) {
    dt <- data.table::as.data.table(dt)

    # Les fichiers YAML peuvent référencer un nom parent (`var`) pour les
    # checkboxes (`var___code`) et pour les variables répétées pivotées
    # (`var_i1`, `var_ev_event`, etc.) : on le remplace par tous ses enfants
    # présents dans le dataset.
    vars_dep <- .redcap_expand_checkbox_vars(vars_dep, names(dt))
    vars_int <- .redcap_expand_checkbox_vars(vars_int, names(dt))
    vars_adj <- .redcap_expand_checkbox_vars(vars_adj, names(dt))
    vars_all <- unique(c(vars_dep, vars_int, vars_adj))
  }

  fallback_all <- length(vars_all) == 0
  meta_cols    <- c("record_id", "redcap_event_name",
                    "redcap_repeat_instrument", "redcap_repeat_instance",
                    "redcap_data_access_group", "redcap_form_name",
                    "redcap_form_instance")

  # ---- Mode fallback (pas de `variables:` défini) ------------------------
  # On décrit chaque formulaire de la cohorte indépendamment (pas de
  # wide-merge). Plus robuste pour les projets avec beaucoup de formulaires
  # et plus lisible (1 sous-section par formulaire).
  if (fallback_all) {
    by_form <- list()
    for (form_name in names(cohort_data)) {
      form_dt <- cohort_data[[form_name]]
      if (!is.data.frame(form_dt) || !nrow(form_dt)) next
      form_dt <- data.table::as.data.table(form_dt)

      describable <- setdiff(
        names(form_dt),
        c(meta_cols, paste0(form_name, "_complete"))
      )
      if (!length(describable)) next

      desc <- tryCatch(
        descriptive_table(form_dt, vars = describable),
        error = function(e) NULL
      )
      if (is.null(desc)) next

      by_form[[form_name]] <- list(
        n_rows = nrow(form_dt),
        n_cols = length(describable),
        table  = desc
      )
    }

    return(list(
      cohort        = cohort,
      n_records     = n_records,
      flowchart_pdf = flowchart_pdf,
      vars          = list(dependent = vars_dep, interest = vars_int,
                           adjustment = vars_adj, missing = character()),
      fallback         = TRUE,
      by_form          = by_form,
      table1           = NULL,
      distributions    = list(),
      missing          = NULL,
      diagnostics      = diagnostics,
      exclusions_table = exclusions_table,
      qc_data          = .build_qc_data(cohort_data)
    ))
  }

  # ---- Mode standard : nécessite un wide dataset --------------------------
  if (is.null(dt) || !nrow(dt)) {
    diagnostics$qc_issues <- rbind(
      diagnostics$qc_issues,
      data.table::data.table(
        variable = NA_character_,
        issue    = "dataset_vide",
        detail   = sprintf(
          "Dataset wide vide ou nul (nrow=%s, dt_null=%s). Le tableau 1 ne peut pas être construit.",
          if (is.null(dt)) "NA" else nrow(dt), is.null(dt)
        )
      )
    )
    return(list(
      cohort = cohort, n_records = n_records,
      flowchart_pdf = flowchart_pdf,
      vars = list(dependent = vars_dep, interest = vars_int,
                  adjustment = vars_adj, missing = vars_all),
      fallback = FALSE, by_form = list(),
      table1 = NULL, distributions = list(), missing = NULL,
      diagnostics = diagnostics,
      exclusions_table = exclusions_table,
      qc_data = .build_qc_data(cohort_data)
    ))
  }

  vars_present <- intersect(vars_all, names(dt))
  vars_missing <- setdiff(vars_all, vars_present)
  diagnostics$vars_missing <- vars_missing
  if (!fallback_all && length(vars_missing)) {
    warning(sprintf(
      "[cohort_summary:%s] variables introuvables: %s", cohort,
      paste(vars_missing, collapse = ", ")), call. = FALSE)
  }

  # ---- 3) Table 1 (gtsummary) ----------------------------------------------
  table1 <- NULL
  if (length(vars_present) && requireNamespace("gtsummary", quietly = TRUE)) {
    sub_dt <- dt[, vars_present, with = FALSE]
    by_var <- intersect(vars_dep, vars_present)
    by_var <- if (length(by_var)) by_var[1] else NULL

    # --- Pré-flight QC : identifier les variables qui font planter
    #     `gtsummary::tbl_summary()` et les retirer en amont. Chaque éviction
    #     est tracée dans `diagnostics$qc_issues` pour pouvoir être affichée
    #     dans le rapport Quarto.
    qc <- .qc_table1_inputs(sub_dt, by_var = by_var)
    if (nrow(qc$issues)) {
      diagnostics$qc_issues <- rbind(diagnostics$qc_issues, qc$issues)
    }
    if (length(qc$drop)) {
      diagnostics$table1_dropped <- qc$drop
      sub_dt <- sub_dt[, setdiff(names(sub_dt), qc$drop), with = FALSE]
      vars_present <- setdiff(vars_present, qc$drop)
      if (!is.null(by_var) && by_var %in% qc$drop) by_var <- NULL
    }

    # Active les tests statistiques uniquement quand la variable dépendante
    # définit exactement deux groupes (comparaison binaire).
    n_groups <- if (!is.null(by_var))
      length(unique(stats::na.omit(sub_dt[[by_var]]))) else 0L
    add_tests <- !is.null(by_var) && n_groups == 2L

    # Seuil de significativité : lu depuis CONFIG$analysis$alpha (config.yml)
    # avec fallback 0.05 si absent ou invalide.
    alpha <- tryCatch({
      a <- get("CONFIG", envir = .GlobalEnv)$analysis$alpha
      a <- suppressWarnings(as.numeric(a))
      if (length(a) != 1L || is.na(a) || a <= 0 || a >= 1) 0.05 else a
    }, error = function(e) 0.05)

    # Formatage HTML-safe : gtsummary::style_pvalue() émet ">0.9" / "<0.001",
    # que Quarto interprète comme un blockquote markdown. On force les
    # entités HTML pour préserver l'affichage en cellule.
    .pv_fmt <- function(x) {
      vapply(x, function(p) {
        if (is.na(p))     return(NA_character_)
        if (p < 0.001)    return("&lt;0.001")
        if (p > 0.9)      return("&gt;0.9")
        if (p < 0.01)     return(formatC(p, digits = 3, format = "f"))
        if (p < 0.1)      return(formatC(p, digits = 2, format = "f"))
        formatC(p, digits = 1, format = "f")
      }, character(1))
    }

    table1 <- tryCatch({

      # Pour chaque variable numérique : 3 lignes (titre + médiane [Q1; Q3]
      # + moyenne (ET)). Le type "continuous2" demande à gtsummary d'afficher
      # plusieurs statistiques sous l'en-tête de la variable.
      #
      # ⚠ gtsummary classe par défaut les variables avec < ~10 valeurs uniques
      # comme « catégorielles », même si elles sont numériques (cas typique :
      # scores IIEF5/IPSS observés sur peu de patients). Pour éviter qu'un
      # score continu ne soit confondu avec une variable ordinale, on force
      # explicitement TOUTES les variables `is.numeric() & !is.logical() &
      # !is.ordered()` en continuous2.
      numeric_force <- names(sub_dt)[
        vapply(sub_dt, function(x) {
          is.numeric(x) && !is.logical(x) && !is.ordered(x)
        }, logical(1))
      ]
      cont_type <- if (length(numeric_force)) {
        list(gtsummary::all_of(numeric_force) ~ "continuous2")
      } else {
        list(gtsummary::all_continuous() ~ "continuous2")
      }
      cont_statistic <- list(
        gtsummary::all_continuous2() ~ c(
          "{median} ({p25}; {p75})",
          "{mean} ({sd})"
        )
      )

      tbl <- if (!is.null(by_var)) {
        gtsummary::tbl_summary(
          sub_dt, by = by_var, missing = "ifany",
          type = cont_type, statistic = cont_statistic
        ) |>
          gtsummary::add_overall() |>
          gtsummary::add_n()
      } else {
        gtsummary::tbl_summary(
          sub_dt, missing = "ifany",
          type = cont_type, statistic = cont_statistic
        )
      }

      # gtsummary::add_p() choisit automatiquement le test adapté :
      #   - Wilcoxon-Mann-Whitney pour les numériques ;
      #   - χ² (Fisher si effectifs attendus < 5) pour les catégorielles ;
      #   - Cochran-Armitage (test de tendance) pour les facteurs ORDONNÉS,
      #     cliniquement plus puissant et plus informatif (ISUP, pTNM, ASA,
      #     Clavien, AMICO, corpulence, etc.).
      # Les libellés des tests sont stockés dans la colonne `stat_test_lbl`
      # et exploités plus bas pour les notes de bas de tableau.
      if (add_tests) {
        # Identification des facteurs ordonnés présents (hors variable `by`)
        ordered_vars <- names(sub_dt)[
          vapply(sub_dt, is.ordered, logical(1))
        ]
        ordered_vars <- setdiff(ordered_vars, by_var)

        test_spec <- if (length(ordered_vars)) {
          list(gtsummary::all_of(ordered_vars) ~ .cochran_armitage_test)
        } else {
          NULL
        }

        tbl <- tbl |> gtsummary::add_p(
          test = test_spec,
          pvalue_fun = .pv_fmt
        )

        # `gtsummary::add_p()` ne sait pas nommer automatiquement les tests
        # custom : pour les variables ordonnées traitées par Cochran-Armitage,
        # on renseigne explicitement `test_name` dans le table_body pour que
        # la note de bas de tableau / la traçabilité statistique soit lisible.
        if (length(ordered_vars) &&
            "test_name" %in% names(tbl$table_body)) {
          tbl$table_body$test_name[
            tbl$table_body$variable %in% ordered_vars &
              is.na(tbl$table_body$test_name)
          ] <- "Cochran-Armitage trend test"
        }

        # Supprime la note auto-générée par `add_p()` qui agrège tous
        # les tests dans un seul footnote d'en-tête (`p-value^N`).
        # Remplacée ci-dessous par des notes individuelles par cellule.
        tbl <- tryCatch(
          tbl |> gtsummary::modify_footnote_header(
            footnote = NA, columns = "p.value", replace = TRUE
          ),
          error = function(e) tbl
        )

        # Une note par test, attachée aux cellules p-value concernées.
        # `modify_footnote_body()` (gtsummary v2) déduplique les notes
        # identiques, numérote automatiquement et insère un `<sup>N</sup>`
        # à côté de chaque p-value en plus de lister les libellés au pied
        # du tableau.
        if ("stat_test_lbl" %in% names(tbl$table_body)) {
          lbls <- tbl$table_body$stat_test_lbl
          tests_used <- unique(lbls[!is.na(lbls) & nzchar(lbls)])
          for (test_name in tests_used) {
            tbl <- tryCatch(
              tbl |> gtsummary::modify_footnote_body(
                footnote = test_name,
                columns  = "p.value",
                rows = !is.na(stat_test_lbl) &
                  stat_test_lbl == test_name &
                  !is.na(p.value)
              ),
              error = function(e) tbl
            )
          }
        }
      }

      tbl <- tbl |>
        gtsummary::modify_table_styling(
          columns = label,
          rows = row_type == "label",
          text_format = "bold"
        )

      if (requireNamespace("gt", quietly = TRUE)) {
        gt_tbl <- tbl |>
          gtsummary::as_gt() |>

          # Options générales du tableau
          gt::tab_options(
            table.font.size = gt::px(12),
            data_row.padding = gt::px(5),

            table.border.top.color = "#2F2F2F",
            table.border.bottom.color = "#2F2F2F",

            column_labels.font.weight = "bold",
            column_labels.border.bottom.color = "#2F2F2F",
            column_labels.border.bottom.width = gt::px(2),

            table_body.hlines.color = "#E7E1DA",
            table_body.hlines.width = gt::px(1),

            # Indices numériques (1, 2, ...) à côté des p-values pour
            # référencer les tests listés en bas de tableau.
            footnotes.marks = "numbers",

            # Empêche Quarto de re-traiter le HTML de gt en markdown :
            # sans ça, le bloc <style> de gt est cassé en `<p>` et la
            # CSS du tableau n'est pas appliquée. Permet aussi à nos
            # `<sup>N</sup>` injectés par modify_footnote_body d'être
            # rendus comme HTML brut dans les cellules.
            quarto.disable_processing = TRUE
          ) |>

          # Lignes principales des variables
          gt::tab_style(
            style = list(
              gt::cell_text(
                color = "#2B2B2B",
                weight = "bold"
              ),
              gt::cell_fill(
                color = "#FFF7F2"
              ),
              gt::cell_borders(
                sides = "top",
                color = "#E85D3A",
                weight = gt::px(2)
              )
            ),
            locations = gt::cells_body(
              rows = row_type == "label"
            )
          ) |>

          # Lignes Unknown / données manquantes
          gt::tab_style(
            style = list(
              gt::cell_text(
                color = "#3F625F",
                style = "italic"
              ),
              gt::cell_fill(
                color = "#EEF6F5"
              ),
              gt::cell_borders(
                sides = c("top", "bottom"),
                color = "#C9DEDB",
                weight = gt::px(1)
              )
            ),
            locations = gt::cells_body(
              rows = row_type == "missing"
            )
          )

        # Les styles ci-dessous touchent la colonne `p.value` qui n'existe
        # que si `add_p()` a été appelé (cas d'une variable dépendante à
        # 2 groupes). Sans ce garde-fou, `cells_body(columns = "p.value")`
        # plante avec "Column `p.value` doesn't exist", ce qui fait
        # remonter `table1 = NULL` côté `cohort_summary()`.
        if (add_tests) {
          gt_tbl <- gt_tbl |>
            # Colonne p-value : police monospace + fond neutre.
            gt::tab_style(
              style = list(
                gt::cell_text(
                  font   = "ui-monospace, SFMono-Regular, Menlo, Consolas, monospace",
                  size   = gt::px(12),
                  color  = "#3A3A3A"
                ),
                gt::cell_fill(color = "#F5F7FA"),
                gt::cell_borders(
                  sides = "left",
                  color = "#D7DCE3",
                  weight = gt::px(1)
                )
              ),
              locations = gt::cells_body(
                columns = "p.value",
                rows    = !is.na(p.value)
              )
            ) |>
            # Mise en avant des p-values significatives (p < alpha).
            gt::tab_style(
              style = list(
                gt::cell_text(weight = "bold", color = "#0B6E4F"),
                gt::cell_fill(color  = "#D1F2E8")
              ),
              locations = gt::cells_body(
                columns = "p.value",
                rows    = !is.na(p.value) & p.value < alpha
              )
            )
        }

        gt_tbl

      } else {
        tbl
      }

    }, error = function(e) {
      msg <- conditionMessage(e)
      diagnostics$table1_error <<- msg
      warning(sprintf(
        "[cohort_summary:%s] tbl_summary a échoué: %s",
        cohort, msg
      ), call. = FALSE)
      NULL
    })
  } else if (length(vars_present) == 0L) {
    diagnostics$qc_issues <- rbind(
      diagnostics$qc_issues,
      data.table::data.table(
        variable = NA_character_,
        issue    = "aucune_variable_presente",
        detail   = "Aucune variable du YAML n'a été trouvée dans le dataset wide. Vérifier les noms (effet des suffixes `_i1`, `_ev_…`, `___code`)."
      )
    )
  } else if (!requireNamespace("gtsummary", quietly = TRUE)) {
    diagnostics$table1_error <- "Le package `gtsummary` n'est pas installé."
  }

  # ---- 4) Distributions (numériques de interest/adjustment) ----------------
  distributions <- list()
  candidates <- intersect(c(vars_int, vars_adj), names(dt))
  if (length(candidates)) {
    is_num <- vapply(candidates, function(v) {
      x <- dt[[v]]; is.numeric(x) && !is.logical(x)
    }, logical(1))
    numeric_vars <- candidates[is_num]
    if (length(numeric_vars) && exists("quack_density", mode = "function")) {
      for (v in numeric_vars) {
        distributions[[v]] <- tryCatch(quack_density(dt, v),
                                        error = function(e) NULL)
      }
    }
  }

  # ---- 5) Audit des manquantes --------------------------------------------
  missing_tbl <- if (length(vars_present)) {
    n <- nrow(dt)
    data.table::data.table(
      variable    = vars_present,
      label       = vapply(vars_present, function(v) {
        lab <- attr(dt[[v]], "label", exact = TRUE)
        if (is.null(lab) || is.na(lab) || !nzchar(lab)) NA_character_
        else as.character(lab)
      }, character(1)),
      n_missing   = vapply(vars_present, function(v) sum(is.na(dt[[v]])),
                           integer(1)),
      pct_missing = vapply(vars_present, function(v)
        round(100 * sum(is.na(dt[[v]])) / n, 1), numeric(1))
    )[order(-pct_missing)]
  } else NULL

  list(
    cohort           = cohort,
    n_records        = n_records,
    flowchart_pdf    = flowchart_pdf,
    vars             = list(
      dependent  = vars_dep,
      interest   = vars_int,
      adjustment = vars_adj,
      missing    = vars_missing
    ),
    fallback         = FALSE,
    by_form          = list(),
    table1           = table1,
    distributions    = distributions,
    missing          = missing_tbl,
    diagnostics      = diagnostics,
    exclusions_table = exclusions_table,
    qc_data          = .build_qc_data(cohort_data)
  )
}


# =============================================================================
# .qc_table1_inputs() — Contrôle qualité préalable à `gtsummary::tbl_summary()`
# =============================================================================
# Identifie les variables susceptibles de faire planter `tbl_summary()` :
#   - 100 % de NA               : gtsummary ne sait pas inférer le type
#   - constante                 : aucune information à résumer
#   - variable trop diluée      : >99 % NA, souvent une instance `_i2+` quasi
#                                  vide d'un formulaire répété
#   - type non supporté         : listes, dates difficiles à formater, etc.
#   - facteur sans niveau utile : 0 ou 1 niveau observé
#
# Renvoie une liste `list(issues = data.table, drop = character())` :
#   - `issues` : 1 ligne par anomalie (`variable`, `issue`, `detail`)
#   - `drop`   : variables à retirer du dataset avant `tbl_summary()`
#
# On ne droppe PAS la variable `by_var` même si elle est problématique :
# elle est conservée pour que le message d'erreur soit explicite plutôt
# que silencieux.
# =============================================================================
.qc_table1_inputs <- function(sub_dt, by_var = NULL) {
  empty_issues <- data.table::data.table(
    variable = character(),
    issue    = character(),
    detail   = character()
  )

  if (!nrow(sub_dt) || !ncol(sub_dt)) {
    return(list(issues = empty_issues, drop = character()))
  }

  n   <- nrow(sub_dt)
  out <- empty_issues
  drop <- character()

  # Seuil de "trop dilué" pour les instances pivotées d'un formulaire répété
  # (`var_i2`, `var_i3`, ...) : par défaut on retire au-delà de 99 % de NA.
  too_diluted_pct <- 99

  for (v in names(sub_dt)) {
    x <- sub_dt[[v]]
    n_miss <- sum(is.na(x))
    pct_miss <- if (n > 0) 100 * n_miss / n else 0

    # 100 % NA : impossible de résumer
    if (n_miss == n) {
      out <- rbind(out, data.table::data.table(
        variable = v,
        issue    = "100pct_NA",
        detail   = "Variable entièrement manquante — non résumable par tbl_summary()."
      ))
      if (!identical(v, by_var)) drop <- c(drop, v)
      next
    }

    # Constante (une seule valeur observée, hors NA)
    uniq_vals <- unique(stats::na.omit(x))
    if (length(uniq_vals) <= 1L) {
      out <- rbind(out, data.table::data.table(
        variable = v,
        issue    = "constante",
        detail   = sprintf(
          "Une seule valeur observée (%s) — tbl_summary() peut renvoyer une ligne vide ou planter.",
          paste0(utils::head(as.character(uniq_vals), 3), collapse = ", ")
        )
      ))
      if (!identical(v, by_var)) drop <- c(drop, v)
      next
    }

    # Instance pivotée très diluée (`*_i2`, `*_i3`, etc. à >99 % NA)
    is_pivoted <- grepl("_i[0-9]+$", v)
    if (is_pivoted && pct_miss >= too_diluted_pct) {
      out <- rbind(out, data.table::data.table(
        variable = v,
        issue    = "instance_diluee",
        detail   = sprintf(
          "Instance pivotée >%s%% manquante (%.1f%%) — retirée pour éviter une table illisible.",
          too_diluted_pct, pct_miss
        )
      ))
      if (!identical(v, by_var)) drop <- c(drop, v)
      next
    }

    # Type non supporté
    if (is.list(x) && !inherits(x, c("POSIXt", "Date"))) {
      out <- rbind(out, data.table::data.table(
        variable = v,
        issue    = "type_non_supporte",
        detail   = sprintf(
          "Colonne de type list/%s — non gérée par tbl_summary().",
          paste(class(x), collapse = "/")
        )
      ))
      if (!identical(v, by_var)) drop <- c(drop, v)
      next
    }

    # Facteur sans niveau utile
    if (is.factor(x)) {
      lv_obs <- length(unique(stats::na.omit(as.character(x))))
      if (lv_obs <= 1L) {
        out <- rbind(out, data.table::data.table(
          variable = v,
          issue    = "facteur_sans_niveau",
          detail   = sprintf(
            "Facteur avec %d niveau observé (sur %d définis) — peu informatif.",
            lv_obs, length(levels(x))
          )
        ))
        if (!identical(v, by_var)) drop <- c(drop, v)
      }
    }
  }

  list(issues = out, drop = unique(drop))
}


#' Retrouver le PDF de flowchart d'une cohorte depuis un rapport Quarto.
#'
#' `cohort_summary()` peut être appelé depuis la racine du projet (`execute-dir:
#' project`) ou depuis un sous-dossier `qmd/`. On cherche donc le PDF à partir
#' du répertoire courant et des répertoires parents qui ressemblent à la racine
#' du projet, puis on renvoie un chemin absolu utilisable par `include_graphics`.
#' @keywords internal
.cohort_flowchart_pdf <- function(cohort) {
  rel <- file.path("outputs", cohort, "flowchart.pdf")

  candidates <- unique(c(
    rel,
    file.path(getwd(), rel),
    if (exists("root", envir = .GlobalEnv, inherits = FALSE)) {
      file.path(get("root", envir = .GlobalEnv), rel)
    } else {
      character()
    },
    unlist(lapply(.candidate_project_roots(), function(d) file.path(d, rel)),
           use.names = FALSE)
  ))

  hit <- candidates[file.exists(candidates)]
  if (length(hit)) {
    return(normalizePath(hit[[1]], winslash = "/", mustWork = TRUE))
  }

  NULL
}


.candidate_project_roots <- function(markers = c("_targets.R", "renv.lock",
                                                 ".git", "_quarto.yml")) {
  here <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  roots <- character()

  repeat {
    if (any(file.exists(file.path(here, markers)))) {
      roots <- c(roots, here)
    }

    parent <- normalizePath(file.path(here, ".."), winslash = "/",
                            mustWork = TRUE)
    if (identical(parent, here)) break
    here <- parent
  }

  roots
}


# =============================================================================
# .cochran_armitage_test() — Test de tendance pour variables ordinales
# =============================================================================
# Test de Cochran-Armitage adapté aux comparaisons à 2 groupes (R1 vs R0,
# PTE naïve vs PTE post-HIFU, etc.). Plus puissant et cliniquement plus
# informatif que le χ² classique pour les variables ordinales : il teste
# directement si la fréquence du groupe "positif" augmente (ou diminue)
# de manière linéaire à travers les niveaux ordonnés de la variable.
#
# Variables typiquement concernées : ISUP, stade pTNM, classe ASA, score
# de Clavien-Dindo, classification d'Amico, PI-RADS, corpulence.
#
# Signature compatible avec `gtsummary::add_p(test = list(... ~ fn))` v2.
# Retourne un tibble (statistic, p.value, method) attendu par gtsummary.
# Implémentation basée sur `stats::prop.trend.test()` (équivalent du
# Cochran-Armitage dans le cas binaire).
# =============================================================================
.cochran_armitage_test <- function(data, variable, by, ...) {
  fail <- function(reason) {
    dplyr::tibble(
      statistic = NA_real_,
      p.value   = NA_real_,
      method    = paste0("Cochran-Armitage (", reason, ")")
    )
  }

  x_var  <- data[[variable]]
  by_var <- data[[by]]

  ok     <- !is.na(x_var) & !is.na(by_var)
  x_var  <- x_var[ok]
  by_var <- by_var[ok]

  if (!length(x_var)) {
    return(fail("aucune observation"))
  }

  # Force l'ordre des niveaux si la variable n'est pas déjà un facteur ordonné.
  if (!is.ordered(x_var)) {
    x_var <- factor(x_var, ordered = TRUE)
  }

  by_lvl <- unique(as.character(by_var))
  if (length(by_lvl) != 2L) {
    return(fail("requiert 2 groupes"))
  }

  tab <- table(x_var, by_var)
  if (nrow(tab) < 2L) {
    return(fail("< 2 niveaux observés"))
  }

  # On teste la tendance de la proportion du 2ᵉ niveau de `by` (le groupe
  # "positif" par convention, ex: R1 si `by` = marge_clean).
  successes <- tab[, 2L]
  totals    <- rowSums(tab)

  res <- tryCatch(
    suppressWarnings(stats::prop.trend.test(successes, totals)),
    error = function(e) NULL
  )

  if (is.null(res) || !is.finite(res$p.value)) {
    return(fail("calcul impossible"))
  }

  dplyr::tibble(
    statistic = unname(as.numeric(res$statistic)),
    p.value   = as.numeric(res$p.value),
    method    = "Cochran-Armitage trend test"
  )
}


# =============================================================================
# .build_exclusions_table() — Tableau des record_id exclus par critère
# =============================================================================
# À partir de la table flowchart complète (avec la list-column `ids_exclus`),
# construit deux objets prêts à être affichés côté Quarto :
#   - `summary` : résumé par critère (étape, libellé, effectifs, % exclus,
#                 cumul) — adapté à l'affichage en kable.
#   - `details` : pour chaque critère ayant exclu ≥ 1 patient, liste
#                 explicite des record_id concernés (en chaîne tronquée +
#                 vecteur complet utilisable en CSV).
#
# Permet aux cliniciens d'aller vérifier directement les record_id exclus
# à une étape donnée du flowchart.
# =============================================================================
.build_exclusions_table <- function(flowchart_full) {
  fc <- data.table::as.data.table(flowchart_full)

  has_ids <- "ids_exclus" %in% names(fc)

  # Résumé : colonnes communes pour kable
  cols_keep <- intersect(
    c("etape", "type", "label",
      "n_avant", "n_exclus", "pct_exclus", "n_apres",
      "cum_exclus", "pct_cum_exclus"),
    names(fc)
  )
  summary_dt <- fc[, ..cols_keep]

  details_list <- list()
  if (has_ids) {
    for (i in seq_len(nrow(fc))) {
      ids <- as.character(unlist(fc$ids_exclus[[i]]))
      ids <- ids[!is.na(ids) & nzchar(ids)]
      if (!length(ids)) next
      label <- as.character(fc$label[i])
      details_list[[label]] <- list(
        etape       = as.integer(fc$etape[i]),
        label       = label,
        n_exclus    = length(ids),
        ids_exclus  = ids,
        ids_apercu  = paste(utils::head(ids, 20), collapse = ", ")
      )
    }
  }

  list(
    summary = summary_dt,
    details = details_list,
    has_ids = has_ids
  )
}


# =============================================================================
# .build_qc_data() — Audit qualité des données d'une cohorte
# =============================================================================
# Détecte automatiquement les anomalies courantes dans le dataset d'une
# cohorte (avant la mise en wide), pour alimenter la section "Contrôle
# qualité" du rapport descriptif :
#   - chronologie des dates incohérente (sortie < chirurgie, anapath <
#     chirurgie, biopsie < IRM, récidive < chirurgie) ;
#   - dates non parsables (texte présent mais non interprétable comme date) ;
#   - patients sans aucune date opératoire alors qu'une PTE est rapportée ;
#   - effectifs et pourcentage des anomalies par type.
#
# Renvoie une liste de tibbles, une par type d'anomalie, prête à être
# affichée en kable. Chaque tibble contient les record_id concernés pour
# permettre la vérification directe dans REDCap.
# =============================================================================
.build_qc_data <- function(cohort_data) {
  out <- list()

  # ---- Helpers internes --------------------------------------------------
  to_date_safe <- function(x) {
    if (is.null(x) || !length(x)) return(as.Date(character(0)))
    if (inherits(x, "Date") || inherits(x, "POSIXt")) return(as.Date(x))
    suppressWarnings(as.Date(as.character(x)))
  }

  to_num_safe <- function(x) {
    if (is.null(x) || !length(x)) return(numeric(0))
    suppressWarnings(as.numeric(as.character(x)))
  }

  today <- Sys.Date()

  # Récupération des principales tables
  diag  <- if ("diagnostic"     %in% names(cohort_data)) data.table::as.data.table(cohort_data$diagnostic)     else NULL
  incl  <- if ("inclusion"      %in% names(cohort_data)) data.table::as.data.table(cohort_data$inclusion)      else NULL
  prost <- if ("prostatectomie" %in% names(cohort_data)) data.table::as.data.table(cohort_data$prostatectomie) else NULL
  bilan <- if ("bilan_preop"    %in% names(cohort_data)) data.table::as.data.table(cohort_data$bilan_preop)    else NULL
  suivi <- if ("suivi"          %in% names(cohort_data)) data.table::as.data.table(cohort_data$suivi)          else NULL

  # ==========================================================================
  # 1. COHÉRENCE TEMPORELLE
  # ==========================================================================

  # 1.1 Biopsie avant IRM (diagnostic)
  if (!is.null(diag) && all(c("record_id", "irm_date", "biopsie_date")
                            %in% names(diag))) {
    irm <- to_date_safe(diag$irm_date)
    bx  <- to_date_safe(diag$biopsie_date)
    bad <- which(!is.na(irm) & !is.na(bx) & bx < irm)
    if (length(bad)) {
      out$biopsie_avant_irm <- data.table::data.table(
        record_id    = as.character(diag$record_id[bad]),
        irm_date     = irm[bad],
        biopsie_date = bx[bad],
        delai_jours  = as.integer(bx[bad] - irm[bad])
      )[order(delai_jours)]
    }
  }

  # 1.2 Sortie avant chirurgie (prostatectomie)
  if (!is.null(prost) && "record_id" %in% names(prost)) {
    chir <- to_date_safe(prost$chir_date)

    if ("sortie_date" %in% names(prost)) {
      sortie <- to_date_safe(prost$sortie_date)
      bad <- which(!is.na(chir) & !is.na(sortie) & sortie < chir)
      if (length(bad)) {
        out$sortie_avant_chir <- data.table::data.table(
          record_id   = as.character(prost$record_id[bad]),
          chir_date   = chir[bad],
          sortie_date = sortie[bad],
          delai_jours = as.integer(sortie[bad] - chir[bad])
        )[order(delai_jours)]
      }
    }

    # 1.3 Anapath avant chirurgie
    if ("anapath_date" %in% names(prost)) {
      anap <- to_date_safe(prost$anapath_date)
      bad <- which(!is.na(chir) & !is.na(anap) & anap < chir)
      if (length(bad)) {
        out$anapath_avant_chir <- data.table::data.table(
          record_id    = as.character(prost$record_id[bad]),
          chir_date    = chir[bad],
          anapath_date = anap[bad],
          delai_jours  = as.integer(anap[bad] - chir[bad])
        )[order(delai_jours)]
      }
    }

    # 1.4 Date opératoire dans le futur
    bad <- which(!is.na(chir) & chir > today)
    if (length(bad)) {
      out$chir_dans_le_futur <- data.table::data.table(
        record_id = as.character(prost$record_id[bad]),
        chir_date = chir[bad],
        depasse_de_jours = as.integer(chir[bad] - today)
      )[order(-depasse_de_jours)]
    }
  }

  # 1.5 Récidive avant chirurgie (suivi)
  if (!is.null(suivi) && all(c("record_id", "suivi_date_2", "suivi_recidive")
                              %in% names(suivi)) &&
      !is.null(prost) && "chir_date" %in% names(prost)) {
    suivi_rec <- suivi[
      as.character(suivi_recidive) == "Oui" & !is.na(suivi_date_2)
    ]
    if (nrow(suivi_rec)) {
      chir_lookup <- prost[, .(record_id,
                               chir_date = to_date_safe(chir_date))]
      merged <- merge(
        suivi_rec[, .(record_id,
                      suivi_date = to_date_safe(suivi_date_2))],
        chir_lookup,
        by = "record_id", all.x = TRUE
      )
      bad <- merged[!is.na(suivi_date) & !is.na(chir_date) &
                    suivi_date < chir_date]
      if (nrow(bad)) {
        bad[, delai_jours := as.integer(suivi_date - chir_date)]
        data.table::setorder(bad, delai_jours)
        out$recidive_avant_chir <- bad
      }
    }
  }

  # 1.6 Suivi dans le futur
  if (!is.null(suivi) && "suivi_date_2" %in% names(suivi)) {
    sdt <- to_date_safe(suivi$suivi_date_2)
    bad <- which(!is.na(sdt) & sdt > today)
    if (length(bad)) {
      out$suivi_dans_le_futur <- data.table::data.table(
        record_id  = as.character(suivi$record_id[bad]),
        suivi_date = sdt[bad],
        depasse_de_jours = as.integer(sdt[bad] - today)
      )[order(-depasse_de_jours)]
    }
  }

  # ==========================================================================
  # 2. DATES NON PARSABLES ou IMPOSSIBLES
  # ==========================================================================

  # 2.1 Date de naissance non parsable
  if (!is.null(incl) && "ddn_dmy" %in% names(incl)) {
    raw    <- as.character(incl$ddn_dmy)
    parsed <- suppressWarnings(lubridate::dmy(raw, quiet = TRUE))
    bad <- which(!is.na(raw) & nzchar(raw) & is.na(parsed))
    if (length(bad)) {
      out$ddn_non_parsable <- data.table::data.table(
        record_id = as.character(incl$record_id[bad]),
        ddn_dmy   = raw[bad]
      )
    }

    # 2.2 DDN dans le futur ou très ancienne (< 1900)
    bad <- which(!is.na(parsed) &
                 (parsed > today | parsed < as.Date("1900-01-01")))
    if (length(bad)) {
      out$ddn_impossible <- data.table::data.table(
        record_id = as.character(incl$record_id[bad]),
        ddn       = parsed[bad]
      )
    }
  }

  # ==========================================================================
  # 3. VALEURS NUMÉRIQUES ABERRANTES (range checks)
  # ==========================================================================

  range_checks <- list()

  # 3.1 PSA préopératoire (typiquement 0-100 ng/mL, valeurs > 200 suspectes)
  if (!is.null(diag) && "depistage_psa" %in% names(diag)) {
    psa <- to_num_safe(diag$depistage_psa)
    bad <- which(!is.na(psa) & (psa < 0 | psa > 200))
    if (length(bad)) {
      range_checks$psa_aberrant <- data.table::data.table(
        record_id     = as.character(diag$record_id[bad]),
        variable      = "depistage_psa",
        valeur        = psa[bad],
        plage_attendue = "[0, 200] ng/mL"
      )
    }
  }

  # 3.2 Volume prostatique IRM (typiquement 10-200 mL, > 300 très improbable)
  if (!is.null(diag) && "irm_volume_prostate" %in% names(diag)) {
    vol <- to_num_safe(diag$irm_volume_prostate)
    bad <- which(!is.na(vol) & (vol < 5 | vol > 300))
    if (length(bad)) {
      range_checks$volume_prostate_aberrant <- data.table::data.table(
        record_id     = as.character(diag$record_id[bad]),
        variable      = "irm_volume_prostate",
        valeur        = vol[bad],
        plage_attendue = "[5, 300] mL"
      )
    }
  }

  # 3.3 IMC (typiquement 15-60)
  if (!is.null(bilan) && "patient_imc" %in% names(bilan)) {
    imc <- to_num_safe(bilan$patient_imc)
    bad <- which(!is.na(imc) & (imc < 10 | imc > 60))
    if (length(bad)) {
      range_checks$imc_aberrant <- data.table::data.table(
        record_id     = as.character(bilan$record_id[bad]),
        variable      = "patient_imc",
        valeur        = imc[bad],
        plage_attendue = "[10, 60] kg/m²"
      )
    }
  }

  # 3.4 Hémoglobine J1 (typiquement 8-18 g/dL)
  if (!is.null(prost) && "ae_hbj1" %in% names(prost)) {
    hb <- to_num_safe(prost$ae_hbj1)
    bad <- which(!is.na(hb) & (hb < 4 | hb > 22))
    if (length(bad)) {
      range_checks$hb_j1_aberrant <- data.table::data.table(
        record_id     = as.character(prost$record_id[bad]),
        variable      = "ae_hbj1",
        valeur        = hb[bad],
        plage_attendue = "[4, 22] g/dL"
      )
    }
  }

  # 3.5 Durée opératoire (typiquement 90-600 min)
  if (!is.null(prost) && "chir_temps_2" %in% names(prost)) {
    dur <- to_num_safe(prost$chir_temps_2)
    bad <- which(!is.na(dur) & (dur < 30 | dur > 720))
    if (length(bad)) {
      range_checks$duree_op_aberrante <- data.table::data.table(
        record_id     = as.character(prost$record_id[bad]),
        variable      = "chir_temps_2",
        valeur        = dur[bad],
        plage_attendue = "[30, 720] min"
      )
    }
  }

  # 3.6 Pertes sanguines (>5000 mL très improbable)
  if (!is.null(prost) && "hemorragie" %in% names(prost)) {
    hem <- to_num_safe(prost$hemorragie)
    bad <- which(!is.na(hem) & (hem < 0 | hem > 5000))
    if (length(bad)) {
      range_checks$hemorragie_aberrante <- data.table::data.table(
        record_id     = as.character(prost$record_id[bad]),
        variable      = "hemorragie",
        valeur        = hem[bad],
        plage_attendue = "[0, 5000] mL"
      )
    }
  }

  # 3.7 IIEF5 hors 5-25
  if (!is.null(diag) && "depistage_iief5" %in% names(diag)) {
    iief <- to_num_safe(diag$depistage_iief5)
    bad <- which(!is.na(iief) & (iief < 5 | iief > 25))
    if (length(bad)) {
      range_checks$iief5_hors_plage <- data.table::data.table(
        record_id     = as.character(diag$record_id[bad]),
        variable      = "depistage_iief5",
        valeur        = iief[bad],
        plage_attendue = "[5, 25]"
      )
    }
  }

  # 3.8 IPSS hors 0-35
  if (!is.null(diag) && "depistage_ipss" %in% names(diag)) {
    ipss <- to_num_safe(diag$depistage_ipss)
    bad <- which(!is.na(ipss) & (ipss < 0 | ipss > 35))
    if (length(bad)) {
      range_checks$ipss_hors_plage <- data.table::data.table(
        record_id     = as.character(diag$record_id[bad]),
        variable      = "depistage_ipss",
        valeur        = ipss[bad],
        plage_attendue = "[0, 35]"
      )
    }
  }

  # Consolider tous les range_checks dans une seule table pour l'affichage
  if (length(range_checks)) {
    out$valeurs_aberrantes <- data.table::rbindlist(range_checks,
                                                    use.names = TRUE)
  }

  # ==========================================================================
  # 4. COHÉRENCE INTER-VARIABLES
  # ==========================================================================

  # 4.1 Marges localisées (apex/base/circ) mais marge_clean = Negatives
  if (!is.null(prost) &&
      all(c("record_id", "marge_clean", "anapath_mesure_4___a",
            "anapath_mesure_4___b", "anapath_mesure_4___l")
          %in% names(prost))) {
    has_local <- (.is_true_val(prost$anapath_mesure_4___a) |
                  .is_true_val(prost$anapath_mesure_4___b) |
                  .is_true_val(prost$anapath_mesure_4___l))
    bad <- which(has_local &
                 as.character(prost$marge_clean) == "Negatives")
    if (length(bad)) {
      out$marges_localisees_incoherent <- data.table::data.table(
        record_id    = as.character(prost$record_id[bad]),
        marge_clean  = as.character(prost$marge_clean[bad]),
        apex_pos     = .is_true_val(prost$anapath_mesure_4___a[bad]),
        base_pos     = .is_true_val(prost$anapath_mesure_4___b[bad]),
        circ_pos     = .is_true_val(prost$anapath_mesure_4___l[bad])
      )
    }
  }

  # 4.2 Ganglions positifs déclarés mais curage = Non
  if (!is.null(prost) && "record_id" %in% names(prost)) {
    pn1_col <- if ("pn1" %in% names(prost)) prost$pn1 else NULL
    curage_col <- if ("curage___1" %in% names(prost))
      prost$curage___1 else if ("curage" %in% names(prost))
      prost$curage else NULL
    if (!is.null(pn1_col) && !is.null(curage_col)) {
      bad <- which(.is_true_val(pn1_col) & !.is_true_val(curage_col))
      if (length(bad)) {
        out$pn1_sans_curage <- data.table::data.table(
          record_id = as.character(prost$record_id[bad]),
          pn1       = .is_true_val(pn1_col[bad]),
          curage    = as.character(curage_col[bad])
        )
      }
    }
  }

  # 4.3 pT3b déclaré mais envahissement VS = FALSE (incohérence dérivée)
  if (!is.null(prost) &&
      all(c("anapath_tnm", "anapath_env_vs") %in% names(prost))) {
    is_pt3b <- as.character(prost$anapath_tnm) == "pT3b"
    env_vs  <- prost$anapath_env_vs
    bad <- which(is_pt3b & !.is_true_val(env_vs) & !is.na(env_vs))
    if (length(bad)) {
      out$pt3b_sans_env_vs <- data.table::data.table(
        record_id      = as.character(prost$record_id[bad]),
        anapath_tnm    = as.character(prost$anapath_tnm[bad]),
        anapath_env_vs = as.character(env_vs[bad])
      )
    }
  }

  # 4.4 Décès déclaré mais date de décès manquante
  if (!is.null(suivi) &&
      all(c("record_id", "suivi_deces", "suivi_deces_date") %in% names(suivi))) {
    bad <- which(as.character(suivi$suivi_deces) == "Oui" &
                 (is.na(suivi$suivi_deces_date) |
                  !nzchar(as.character(suivi$suivi_deces_date))))
    if (length(bad)) {
      out$deces_sans_date <- data.table::data.table(
        record_id    = as.character(suivi$record_id[bad]),
        suivi_deces  = "Oui",
        suivi_deces_date = "(manquante)"
      )
      out$deces_sans_date <- unique(out$deces_sans_date, by = "record_id")
    }
  }

  # ==========================================================================
  # 5. DONNÉES CRITIQUES MANQUANTES
  # ==========================================================================

  manquants <- list()

  # 5.1 record_id dupliqués dans inclusion
  if (!is.null(incl) && "record_id" %in% names(incl)) {
    dup_ids <- incl$record_id[duplicated(incl$record_id)]
    if (length(dup_ids)) {
      manquants$record_id_doublons <- data.table::data.table(
        record_id = unique(as.character(dup_ids)),
        type      = "Doublon dans inclusion"
      )
    }
  }

  # 5.2 Patients avec anapath_date mais sans chir_date (incohérent)
  if (!is.null(prost) &&
      all(c("chir_date", "anapath_date") %in% names(prost))) {
    chir <- to_date_safe(prost$chir_date)
    anap <- to_date_safe(prost$anapath_date)
    bad <- which(!is.na(anap) & is.na(chir))
    if (length(bad)) {
      manquants$anapath_sans_chir_date <- data.table::data.table(
        record_id    = as.character(prost$record_id[bad]),
        anapath_date = anap[bad],
        chir_date    = "(manquante)"
      )
    }
  }

  if (length(manquants)) {
    out$donnees_critiques_manquantes <- data.table::rbindlist(
      lapply(manquants, function(d) {
        d[, type := if ("type" %in% names(d)) type else
          paste(setdiff(names(d), "record_id"), collapse = " + ")]
        d[, .(record_id, type)]
      }),
      use.names = TRUE
    )
  }

  out
}


# Helper interne réutilisé : conversion robuste vers logique
.is_true_val <- function(x) {
  if (is.null(x) || !length(x)) return(logical(0))
  !is.na(x) & (
    x == TRUE |
      as.character(x) %in% c("1", "true", "TRUE", "True", "oui", "Oui", "yes", "Yes")
  )
}
