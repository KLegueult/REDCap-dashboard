# R/26_redcap_projects.R
# ============================================================================
# Import du projet REDCap (mono-projet)
# ============================================================================

#' Importer le projet REDCap (pipeline complet + infos projet)
#'
#' Retourne une structure organisée:
#'   - `data`         : un data.table par formulaire (un seul tableau par form).
#'                      Non-répétés: 1 ligne par record. Répétés: N lignes.
#'                      **Filtré** par `CONFIG$analysis$criteres` si défini.
#'   - `metadata`     : `dictionary` (data dictionary enrichi: types inférés,
#'                      checkboxes expandées, labels de colonnes), `choices_map`
#'   - `project_info` : project, instance, pi, dates, structure (longitudinal,
#'                      events, formulaires répétés/non répétés, surveys...),
#'                      users, roles, dags, activity
#'   - `selection`    : `ids` retenus + `flowchart` (slim) si critères appliqués,
#'                      sinon `NULL`
#'
#' Le cache stocke les données **brutes** (post-typage / labels / CALCTEXT).
#' Le hook métier `main_dm()` (s'il est défini en globalenv via
#' `targets::tar_source("analysis")`) et les critères de
#' `CONFIG$analysis$criteres` sont réappliqués à chaque appel: leurs
#' changements prennent effet sans `refresh = TRUE`.
#'
#' @param refresh Si TRUE, ignore le cache et refait l'import depuis l'API
#' @param apply_criteria Si TRUE (défaut), filtre les data via
#'   `selection_subjects()` et expose la cohorte / le flowchart sur `$selection`
#' @return Liste de classe `redcap_project`
#' @export
import_redcap_project <- function(refresh = FALSE, apply_criteria = TRUE) {

  cache_dir  <- file.path(CONFIG$paths$data_root %||% "data", "redcap_cache")
  cache_file <- file.path(cache_dir, "redcap.rds")
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

  # ---- 1) Construction (ou chargement) de la base non-filtrée ----
  if (!refresh && file.exists(cache_file)) {
    .msg("Projet chargé depuis le cache", "read")
    out <- readRDS(cache_file)
  } else {
    out <- tryCatch({
      .msg("Import REDCap", "info")

      .msg("Récupération des informations projet...", "info")
      project_info <- .fetch_redcap_info()

      result   <- redcap_import_full(split_repeating = FALSE, refresh = refresh)
      typed    <- result$data$typed
      meta_exp <- result$metadata$expanded

      # Détecte les formulaires répétés depuis les données
      # (split_repeating=FALSE -> result$repeating_instruments est NULL)
      repeating <- character()
      if ("redcap_repeat_instrument" %in% names(typed)) {
        vals <- unique(as.character(typed$redcap_repeat_instrument))
        repeating <- vals[!is.na(vals) & nzchar(vals)]
      }

      forms_data <- split_by_form(typed, meta_exp, repeating)
      forms_data <- .attach_field_labels(forms_data, meta_exp)
      forms_data <- dm_apply_calctext_factors(forms_data, meta_exp)

      project_info$structure <- list(
        is_longitudinal           = isTRUE(result$is_longitudinal),
        events                    = result$events,
        repeating_instruments     = repeating,
        non_repeating_instruments = setdiff(names(forms_data), repeating),
        surveys_enabled                     = isTRUE(project_info$flags$surveys_enabled),
        scheduling_enabled                  = isTRUE(project_info$flags$scheduling_enabled),
        randomization_enabled               = isTRUE(project_info$flags$randomization_enabled),
        has_repeating_instruments_or_events = isTRUE(project_info$flags$has_repeating_instruments_or_events)
      )
      project_info$flags <- NULL

      core <- list(
        status = "ok",
        error  = NULL,
        data   = forms_data,
        metadata = list(
          dictionary  = .tidy_dictionary(meta_exp),
          choices_map = result$choices_map
        ),
        project_info = project_info,
        selection    = NULL
      )
      class(core) <- c("redcap_project", "list")

      saveRDS(core, cache_file)

      .msg(sprintf("OK - %d records, %d formulaires, %d variables",
                   data.table::uniqueN(typed[[1]]),
                   length(forms_data),
                   nrow(meta_exp)), "read")
      core
    },
    error = function(e) {
      .msg(sprintf("ERREUR - %s", conditionMessage(e)), "warn")
      list(status = "error", error = conditionMessage(e))
    })
  }

  # ---- 2) Hook DM métier + critères principaux + sous-cohortes ----
  # Rejoués à chaque appel: les modifs de analysis/<projet>/dm.R, de
  # CONFIG$analysis$criteres et des fichiers config/<cohort>.yml sont prises
  # en compte sans `refresh = TRUE`.
  if (identical(out$status, "ok")) {
    out <- .apply_main_dm(out)
    if (isTRUE(apply_criteria)) {
      out <- .apply_selection(out)
      out <- .apply_subcohorts(out)
    }
    out <- .apply_variable_drops(out)
  }

  out
}

# Extrait `variables$drop` d'une configuration YAML et normalise la liste de
# colonnes à retirer des données exposées. Les valeurs manquantes, vides ou
# dupliquées sont ignorées.
.config_drop_variables <- function(cfg) {
  drop <- cfg$variables$drop %||% NULL
  if (is.null(drop)) return(character())

  drop <- as.character(unlist(drop, use.names = FALSE))
  unique(drop[!is.na(drop) & nzchar(drop)])
}

# Retire une liste de colonnes de tous les data.frames/data.tables d'une liste
# de formulaires REDCap, en laissant intacts les éléments non tabulaires.
.drop_variables_from_forms <- function(forms_data, drop_vars) {
  drop_vars <- unique(as.character(drop_vars %||% character()))
  drop_vars <- drop_vars[!is.na(drop_vars) & nzchar(drop_vars)]
  if (!length(drop_vars) || !is.list(forms_data)) return(forms_data)

  lapply(forms_data, function(dt) {
    if (!is.data.frame(dt)) return(dt)

    cols <- intersect(drop_vars, names(dt))
    if (!length(cols)) return(dt)

    dt <- data.table::as.data.table(data.table::copy(dt))
    dt[, (cols) := NULL]
    dt
  })
}

# Applique les exclusions déclarées dans `variables$drop` :
#   - config/config.yml > analysis > variables > drop sur `project$data` et
#     comme base commune des sous-cohortes ;
#   - config/<cohorte>.yml > variables > drop uniquement sur la sous-cohorte.
# Les critères ont déjà été évalués à ce stade, ce qui permet d'utiliser une
# colonne dans un filtre tout en l'excluant ensuite des jeux de données exposés.
.apply_variable_drops <- function(project) {
  if (!identical(project$status, "ok")) return(project)

  cfg_main <- if (exists("CONFIG", envir = .GlobalEnv)) {
    get("CONFIG", envir = .GlobalEnv)$analysis
  } else NULL

  main_drop <- .config_drop_variables(cfg_main)
  if (length(main_drop)) {
    project$data <- .drop_variables_from_forms(project$data, main_drop)
    if (!is.null(project$selection)) {
      sub_names <- setdiff(names(project$selection), c("ids", "flowchart"))
      for (name in sub_names) {
        if (!is.null(project$selection[[name]]$data)) {
          project$selection[[name]]$data <- .drop_variables_from_forms(
            project$selection[[name]]$data, main_drop
          )
        }
      }
    }
    .msg(sprintf("variables$drop principal appliqué (%d colonne%s)",
                 length(main_drop), if (length(main_drop) > 1) "s" else ""),
         "read")
  }

  config_dir <- "config"
  if (is.null(project$selection) || !dir.exists(config_dir)) return(project)

  yml_files <- list.files(config_dir, pattern = "\\.ya?ml$",
                          full.names = TRUE, recursive = FALSE)
  yml_files <- yml_files[basename(yml_files) != "config.yml"]
  if (!length(yml_files)) return(project)

  for (yml in yml_files) {
    name <- tools::file_path_sans_ext(basename(yml))
    if (is.null(project$selection[[name]]$data)) next

    cfg <- tryCatch(yaml::read_yaml(yml), error = function(e) NULL)
    drop <- .config_drop_variables(cfg)
    if (!length(drop)) next

    project$selection[[name]]$data <- .drop_variables_from_forms(
      project$selection[[name]]$data, drop
    )
    .msg(sprintf("variables$drop cohorte '%s' appliqué (%d colonne%s)",
                 name, length(drop), if (length(drop) > 1) "s" else ""),
         "read")
  }

  project
}

# Applique le hook DM projet (`main_dm`) sur project$data si la fonction est
# définie en globalenv (chargée par `targets::tar_source("analysis")`).
# `main_dm` reçoit `project$data` (named list) et retourne la liste modifiée
# (formulaires recodés + tables dérivées).
.apply_main_dm <- function(project) {
  if (!exists("main_dm", mode = "function", envir = .GlobalEnv)) return(project)
  fn <- get("main_dm", envir = .GlobalEnv)

  new_data <- tryCatch(
    fn(project$data),
    error = function(e) {
      .msg(sprintf("main_dm() ignoré: %s", conditionMessage(e)), "warn")
      NULL
    }
  )
  if (is.null(new_data) || !is.list(new_data)) return(project)

  added <- setdiff(names(new_data), names(project$data))
  project$data <- new_data
  if (length(added)) {
    .msg(sprintf("main_dm() appliqué (+%d table%s dérivée%s: %s)",
                 length(added),
                 if (length(added) > 1) "s" else "",
                 if (length(added) > 1) "s" else "",
                 paste(added, collapse = ", ")), "read")
  } else {
    .msg("main_dm() appliqué", "read")
  }
  project
}

# Filtre `forms_data` par les critères CONFIG$analysis$criteres et expose la
# cohorte sur `$selection`. Pass-through silencieux si aucun critère défini.
.apply_selection <- function(project) {
  criteres <- if (exists("CONFIG", envir = .GlobalEnv)) {
    get("CONFIG", envir = .GlobalEnv)$analysis$criteres
  } else NULL

  if (is.null(criteres) || length(criteres) == 0) return(project)

  sel <- tryCatch(
    selection_subjects(project, criteres = criteres,
                       out_pdf  = "outputs/main/flowchart.pdf",
                       save_pdf = TRUE, verbose = FALSE),
    error = function(e) {
      .msg(sprintf("Critères non appliqués: %s", conditionMessage(e)), "warn")
      NULL
    }
  )
  if (is.null(sel)) return(project)

  flowchart_slim <- sel$flowchart$table$slim
  if (is.null(flowchart_slim) || nrow(flowchart_slim) == 0) {
    return(project)
  }

  # Table complète avec list-column `ids_exclus` (utilisée par cohort_summary
  # pour produire le tableau des record_id exclus à chaque étape)
  flowchart_full <- sel$flowchart$table$full

  ids_keep <- as.character(sel$ids)
  n_before <- if (length(project$data))
    data.table::uniqueN(project$data[[1]][[1]]) else 0L

  project$data <- lapply(project$data, function(dt) {
    id_col <- names(dt)[1]
    dt[as.character(dt[[id_col]]) %in% ids_keep, ]
  })

  project$selection <- list(
    ids            = ids_keep,
    flowchart      = flowchart_slim,
    flowchart_full = flowchart_full
  )

  .msg(sprintf("Critères appliqués: %d/%d records retenus",
               length(ids_keep), n_before), "read")

  project
}

# Auto-discovery des sous-cohortes : pour chaque `config/<name>.yml`
# (autre que `config.yml`), applique les critères et expose
# `project$selection[[<name>]]` avec `ids`, `flowchart` et `data`
# (= project$data filtré par les ids retenus).
.apply_subcohorts <- function(project) {
  config_dir <- "config"
  if (!dir.exists(config_dir)) return(project)

  yml_files <- list.files(config_dir, pattern = "\\.ya?ml$",
                          full.names = TRUE, recursive = FALSE)
  yml_files <- yml_files[basename(yml_files) != "config.yml"]
  if (!length(yml_files)) return(project)

  if (is.null(project$selection)) project$selection <- list()

  for (yml in yml_files) {
    name <- tools::file_path_sans_ext(basename(yml))
    cfg  <- tryCatch(yaml::read_yaml(yml), error = function(e) NULL)
    criteres <- cfg$criteres
    if (is.null(criteres) || !length(criteres)) next

    sel <- tryCatch(
      selection_subjects(project, criteres = criteres,
                         out_pdf  = file.path("outputs", name, "flowchart.pdf"),
                         save_pdf = TRUE, verbose = FALSE),
      error = function(e) {
        .msg(sprintf("Sous-cohorte '%s' : %s", name, conditionMessage(e)), "warn")
        NULL
      }
    )
    if (is.null(sel)) next

    fc_slim <- sel$flowchart$table$slim
    if (is.null(fc_slim) || nrow(fc_slim) == 0) next

    # Table complète avec list-column `ids_exclus`
    fc_full <- sel$flowchart$table$full

    ids_keep <- as.character(sel$ids)
    sub_data <- lapply(project$data, function(dt) {
      id_col <- names(dt)[1]
      dt[as.character(dt[[id_col]]) %in% ids_keep, ]
    })

    project$selection[[name]] <- list(
      ids            = ids_keep,
      flowchart      = fc_slim,
      flowchart_full = fc_full,
      data           = sub_data
    )

    .msg(sprintf("Sous-cohorte '%s' : %d records",
                 name, length(ids_keep)), "read")
  }

  project
}

#' Afficher un résumé des informations projet
#' @export
print_project_info <- function(project) {
  if (is.null(project$project_info)) {
    message("Aucune information projet disponible")
    return(invisible(NULL))
  }

  info <- project$project_info

  cat("\n")
  cat("═══════════════════════════════════════════════════════════════\n")
  cat("                  INFORMATIONS PROJET REDCap                   \n")
  cat("═══════════════════════════════════════════════════════════════\n\n")

  cat(sprintf("📋 Titre       : %s\n", info$project$project_title))
  cat(sprintf("🔢 ID          : %s\n", info$project$project_id))
  cat(sprintf("🌐 Version     : %s\n", info$instance$redcap_version))
  cat(sprintf("📊 Statut      : %s\n", info$project$statut))
  cat(sprintf("🎯 Objectif    : %s\n", info$project$objectif))
  cat(sprintf("🌍 Langue      : %s\n", info$project$project_language))

  cat("\n")
  cat(sprintf("👤 PI          : %s (%s)\n", info$pi$name, info$pi$email))

  cat("\n")
  cat(sprintf("📅 Création    : %s (%s)\n",
              info$dates$creation_date, info$dates$creation_ago))
  cat(sprintf("🚀 Production  : %s (%s)\n",
              info$dates$production_date, info$dates$production_ago))

  cat("\n")
  cat("⚙️  Caractéristiques :\n")
  cat(sprintf("   - Longitudinal           : %s\n",
              ifelse(isTRUE(info$structure$is_longitudinal), "Oui", "Non")))
  cat(sprintf("   - Surveys                : %s\n",
              ifelse(isTRUE(info$structure$surveys_enabled), "Oui", "Non")))
  cat(sprintf("   - Repeating instruments  : %s\n",
              ifelse(isTRUE(info$structure$has_repeating_instruments_or_events), "Oui", "Non")))
  if (length(info$structure$repeating_instruments)) {
    cat(sprintf("   - Formulaires répétés    : %s\n",
                paste(info$structure$repeating_instruments, collapse = ", ")))
  }
  if (length(info$structure$events)) {
    cat(sprintf("   - Events                 : %s\n",
                paste(info$structure$events, collapse = ", ")))
  }

  cat("\n")
  cat(sprintf("👥 Utilisateurs : %d\n", info$users$count))
  if (info$users$count > 0) {
    perm_types <- table(sapply(info$users$list, function(u) u$permission_type))
    if (length(perm_types) > 0) {
      cat(sprintf("   - Via rôles      : %d\n", perm_types["role"] %||% 0))
      cat(sprintf("   - Permissions directes : %d\n", perm_types["direct"] %||% 0))
    }

    cat("\n")
    for (user_key in head(names(info$users$list), 5)) {
      u <- info$users$list[[user_key]]

      perm_txt <- if (u$has_role && !is.na(u$role_label)) {
        sprintf(" [Rôle: %s]", u$role_label)
      } else if (u$permission_type == "direct") {
        sprintf(" [Permissions directes: %d forms]", u$n_forms)
      } else ""

      dag_txt <- if (!is.null(u$data_access_group)) {
        sprintf(" (DAG: %s)", u$data_access_group$display_name)
      } else ""

      exp_txt <- if (!is.na(u$expiration)) {
        sprintf(" [Expire: %s]", u$expiration)
      } else ""

      cat(sprintf("   - %s%s%s%s\n", user_key, perm_txt, dag_txt, exp_txt))
    }
    if (info$users$count > 5) {
      cat(sprintf("   ... (+%d autres)\n", info$users$count - 5))
    }
  }

  cat(sprintf("\n🔑 Rôles        : %d\n", info$roles$count))
  if (info$roles$count > 0) {
    for (role in info$roles$list) {
      n_users_with_role <- sum(sapply(info$users$list, function(u) {
        !is.na(u$user_role) && u$user_role == role$unique_role_name
      }))
      cat(sprintf("   - %s (%d utilisateurs)\n", role$role_label, n_users_with_role))
    }
  }

  cat(sprintf("\n🏢 DAGs         : %d\n", info$dags$count))
  if (info$dags$count > 0) {
    for (dag in info$dags$list) {
      n_users_in_dag <- sum(sapply(info$users$list, function(u) {
        !is.null(u$data_access_group) && u$data_access_group$unique_name == dag$unique_group_name
      }))
      cat(sprintf("   - %s (%d utilisateurs, ID: %d)\n",
                  dag$data_access_group_name, n_users_in_dag,
                  dag$data_access_group_id))
    }
  }

  if (!is.null(info$activity) && isTRUE(info$activity$available)) {
    cat("\n")
    cat(sprintf("📈 Activité récente (%d jours) :\n", info$activity$days))
    cat(sprintf("   - Total événements   : %d\n", info$activity$n_events))
    cat(sprintf("   - Utilisateurs actifs : %d\n", info$activity$n_users))
    cat(sprintf("   - Records touchés    : %d\n", info$activity$n_records_touched))

    if (!is.null(info$activity$top_actions) && nrow(info$activity$top_actions) > 0) {
      cat("   Actions principales :\n")
      for (i in 1:min(3, nrow(info$activity$top_actions))) {
        act <- info$activity$top_actions[i, ]
        cat(sprintf("      • %-20s : %d\n", act$action, act$count))
      }
    }
  }

  cat("\n")
  cat(sprintf("🔗 URL         : %s\n", info$project$project_url))
  cat("═══════════════════════════════════════════════════════════════\n\n")

  invisible(info)
}

#' Lister les utilisateurs par rôle
#' @export
list_users_by_role <- function(project) {
  if (is.null(project$project_info$users$list)) {
    message("Aucun utilisateur disponible")
    return(invisible(NULL))
  }

  users <- project$project_info$users$list

  by_role <- list()
  for (user_key in names(users)) {
    u <- users[[user_key]]
    role <- if (!is.na(u$role_label)) u$role_label else "Sans rôle"

    if (is.null(by_role[[role]])) by_role[[role]] <- character()
    by_role[[role]] <- c(by_role[[role]], user_key)
  }

  cat("\n👥 Utilisateurs par rôle\n")
  cat("═══════════════════════════════════════\n\n")

  for (role in sort(names(by_role))) {
    cat(sprintf("🔑 %s (%d)\n", role, length(by_role[[role]])))
    for (username in by_role[[role]]) {
      u <- users[[username]]
      dag_txt <- if (!is.null(u$data_access_group)) {
        sprintf(" [DAG: %s]", u$data_access_group$display_name)
      } else ""
      cat(sprintf("   - %s (%s)%s\n", username, u$email, dag_txt))
    }
    cat("\n")
  }

  invisible(by_role)
}

#' Lister les utilisateurs par DAG
#' @export
list_users_by_dag <- function(project) {
  if (is.null(project$project_info$users$list)) {
    message("Aucun utilisateur disponible")
    return(invisible(NULL))
  }

  users <- project$project_info$users$list

  by_dag <- list()
  for (user_key in names(users)) {
    u <- users[[user_key]]
    dag <- if (!is.null(u$data_access_group)) {
      u$data_access_group$display_name
    } else "Sans DAG"

    if (is.null(by_dag[[dag]])) by_dag[[dag]] <- character()
    by_dag[[dag]] <- c(by_dag[[dag]], user_key)
  }

  cat("\n🏢 Utilisateurs par DAG\n")
  cat("═══════════════════════════════════════\n\n")

  for (dag in sort(names(by_dag))) {
    cat(sprintf("📊 %s (%d)\n", dag, length(by_dag[[dag]])))
    for (username in by_dag[[dag]]) {
      u <- users[[username]]
      role_txt <- if (!is.na(u$role_label)) sprintf(" [%s]", u$role_label) else ""
      cat(sprintf("   - %s (%s)%s\n", username, u$email, role_txt))
    }
    cat("\n")
  }

  invisible(by_dag)
}

#' Résumé des permissions utilisateurs
#' @export
summarize_user_permissions <- function(project) {
  if (is.null(project$project_info$users$list)) {
    message("Aucun utilisateur disponible")
    return(invisible(NULL))
  }

  users <- project$project_info$users$list

  cat("\n📊 Résumé des permissions utilisateurs\n")
  cat("═══════════════════════════════════════\n\n")

  perm_types <- table(sapply(users, function(u) u$permission_type))
  cat("Type de permissions :\n")
  cat(sprintf("  - Via rôles          : %d (%.1f%%)\n",
              perm_types["role"] %||% 0,
              100 * (perm_types["role"] %||% 0) / length(users)))
  cat(sprintf("  - Permissions directes : %d (%.1f%%)\n",
              perm_types["direct"] %||% 0,
              100 * (perm_types["direct"] %||% 0) / length(users)))
  cat(sprintf("  - Aucune permission   : %d (%.1f%%)\n\n",
              perm_types["none"] %||% 0,
              100 * (perm_types["none"] %||% 0) / length(users)))

  n_forms_vec <- sapply(users, function(u) u$n_forms)
  cat("Accès aux formulaires :\n")
  cat(sprintf("  - Moyenne : %.1f forms/user\n", mean(n_forms_vec)))
  cat(sprintf("  - Médiane : %.0f forms\n", median(n_forms_vec)))
  cat(sprintf("  - Min-Max : %d - %d forms\n\n", min(n_forms_vec), max(n_forms_vec)))

  export_perm <- table(sapply(users, function(u) u$data_export))
  cat("Permissions export de données :\n")
  export_labels <- c("Aucune", "Données déidentifiées", "Données complètes", "Données complètes + fichiers")
  for (i in 0:3) {
    count <- export_perm[as.character(i)] %||% 0
    if (count > 0) {
      cat(sprintf("  - %s : %d\n", export_labels[i + 1], count))
    }
  }

  cat("\nUtilisateurs avec expiration définie :\n")
  with_exp <- sum(sapply(users, function(u) !is.na(u$expiration)))
  cat(sprintf("  - %d/%d (%.1f%%)\n", with_exp, length(users), 100 * with_exp / length(users)))

  invisible(list(
    by_permission_type = perm_types,
    forms_stats        = summary(n_forms_vec),
    export_permissions = export_perm
  ))
}

#' Analyser l'activité récente du projet
#' @export
analyze_project_activity <- function(days = 30) {

  cat(sprintf("\n📊 Analyse de l'activité - %d derniers jours\n\n", days))

  logs <- redcap_export_logs(begin_time = Sys.time() - days * 24 * 3600)

  if (is.null(logs) || nrow(logs) == 0) {
    message("Aucune activité trouvée")
    return(invisible(NULL))
  }

  summarize_logs(logs)
  invisible(logs)
}

#' Exporter les logs vers un fichier
#' @export
export_project_logs <- function(begin_time = NULL,
                                end_time = NULL,
                                output_file = NULL,
                                ...) {

  logs <- redcap_export_logs(begin_time = begin_time, end_time = end_time, ...)

  if (is.null(logs) || nrow(logs) == 0) {
    message("Aucun log à exporter")
    return(invisible(NULL))
  }

  if (is.null(output_file)) {
    timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
    output_file <- sprintf("logs_%s.csv", timestamp)
  }

  write.csv(logs, output_file, row.names = FALSE)
  message(sprintf("✅ Logs exportés : %s (%d lignes)", output_file, nrow(logs)))

  invisible(logs)
}

# =============================================================================
# Labels REDCap attachés aux colonnes (gtsummary, flextable, Hmisc, finalfit...)
# =============================================================================

# Met en forme le dictionnaire de variables pour la sortie publique:
#   - drop des colonnes redondantes (`field_type_redcap` = doublon de `field_type`)
#   - réordonne pour mettre la transformation REDCap -> R en tête
#   - attache un label FR sur chaque colonne (lisible dans View(), gtsummary...)
.tidy_dictionary <- function(metadata_expanded) {
  md <- data.table::as.data.table(metadata_expanded)

  if ("field_type_redcap" %in% names(md)) md[, field_type_redcap := NULL]

  priority <- c(
    "field_name", "form_name", "field_label",
    "field_type", "field_type_r",
    "field_role", "validation_type",
    "choice_code", "choice_label"
  )
  ordered <- c(intersect(priority, names(md)),
               setdiff(names(md), priority))
  data.table::setcolorder(md, ordered)

  col_labels <- list(
    field_name        = "Nom du champ (REDCap)",
    form_name         = "Formulaire d'appartenance",
    field_label       = "Libellé affiché du champ",
    field_type        = "Type REDCap brut (text, radio, checkbox, ...)",
    field_type_r      = "Type R inféré (character, integer, factor, Date, ...)",
    field_role        = "Rôle: 'free_text' ou 'coded'",
    validation_type   = "Validation REDCap nettoyée (date_ymd, integer, ...)",
    choice_code       = "Code de la modalité (checkbox expandée)",
    choice_label      = "Libellé de la modalité (checkbox expandée)",
    select_choices_or_calculations             = "Choix ou formule de calcul (REDCap brut)",
    text_validation_type_or_show_slider_number = "Validation/slider (REDCap brut)",
    text_validation_min                        = "Min de validation",
    text_validation_max                        = "Max de validation",
    field_note        = "Note du champ",
    field_annotation  = "Annotations REDCap (@CALCTEXT, @HIDDEN, ...)",
    branching_logic   = "Logique de branchement REDCap",
    required_field    = "Champ obligatoire",
    identifier        = "Marqué comme identifiant",
    section_header    = "En-tête de section",
    matrix_group_name = "Nom du groupe matrix",
    matrix_ranking    = "Ranking matrix",
    custom_alignment  = "Alignement personnalisé",
    question_number   = "Numéro de question"
  )
  for (col in intersect(names(md), names(col_labels))) {
    data.table::setattr(md[[col]], "label", col_labels[[col]])
  }

  md
}

# Pour les checkboxes expandées, combine `field_label` (la question) avec
# `choice_label` (l'option) -> "Antécédents : Diabète".
.attach_field_labels <- function(forms_data, metadata_expanded) {
  md <- metadata_expanded
  has_choice <- "choice_label" %in% names(md)

  fl <- ifelse(is.na(md$field_label), "", trimws(md$field_label))
  cl <- if (has_choice) ifelse(is.na(md$choice_label), "", trimws(md$choice_label))
        else rep("", nrow(md))

  labels <- ifelse(nzchar(cl) & nzchar(fl),
                   paste0(fl, " : ", cl),
                   ifelse(nzchar(cl), cl, fl))

  label_map <- setNames(labels, md$field_name)
  label_map <- label_map[nzchar(label_map)]

  for (form in names(forms_data)) {
    dt <- forms_data[[form]]
    for (v in intersect(names(dt), names(label_map))) {
      data.table::setattr(dt[[v]], "label", unname(label_map[[v]]))
    }
  }
  forms_data
}

# =============================================================================
# Méthodes S3 pour `redcap_project`
# =============================================================================

#' @export
print.redcap_project <- function(x, ...) {
  if (identical(x$status, "error")) {
    cat("<redcap_project> [ERREUR]\n  ", x$error %||% "", "\n", sep = "")
    return(invisible(x))
  }

  s     <- x$project_info$structure
  proj  <- x$project_info$project
  forms <- x$data %||% list()

  n_records <- if (length(forms)) data.table::uniqueN(forms[[1]][[1]]) else 0L
  n_rep     <- length(s$repeating_instruments)
  n_nrep    <- length(s$non_repeating_instruments)

  cat("<redcap_project>\n")
  cat(sprintf("  Titre        : %s\n", proj$project_title %||% "?"))
  cat(sprintf("  Records      : %d\n", n_records))
  cat(sprintf("  Formulaires  : %d (%d non-répétés, %d répétés)\n",
              length(forms), n_nrep, n_rep))
  cat(sprintf("  Variables    : %d\n",
              nrow(x$metadata$dictionary %||% data.frame())))
  cat(sprintf("  Longitudinal : %s%s\n",
              ifelse(isTRUE(s$is_longitudinal), "oui", "non"),
              if (length(s$events))
                sprintf(" (%d events)", length(s$events)) else ""))

  if (!is.null(x$selection)) {
    fc <- x$selection$flowchart
    if (!is.null(fc) && nrow(fc) > 0) {
      n0 <- fc$n_avant[1]
      n1 <- length(x$selection$ids)
      cat(sprintf("  Cohorte      : %d/%d records (critères appliqués)\n", n1, n0))
    }
    sub_names <- setdiff(names(x$selection), c("ids", "flowchart"))
    if (length(sub_names)) {
      cat("  Sous-cohortes:\n")
      for (nm in sub_names) {
        sub <- x$selection[[nm]]
        cat(sprintf("    %s : %d records\n", nm, length(sub$ids %||% character())))
      }
    }
  }

  if (length(forms)) {
    cat("\n  Formulaires:\n")
    rep_set <- s$repeating_instruments %||% character()
    name_w  <- max(nchar(names(forms)))
    for (nm in names(forms)) {
      d   <- forms[[nm]]
      tag <- if (nm %in% rep_set) "  [répété]" else ""
      cat(sprintf("    %-*s  %d × %d%s\n",
                  name_w, nm, nrow(d), ncol(d), tag))
    }
  }
  invisible(x)
}

#' @export
summary.redcap_project <- function(object, ...) {
  print(object)
  pi <- object$project_info
  if (is.null(pi)) return(invisible(object))

  cat(sprintf("\n  Version REDCap : %s\n",
              pi$instance$redcap_version %||% "?"))
  cat(sprintf("  Utilisateurs   : %d\n", pi$users$count %||% 0L))
  cat(sprintf("  Rôles          : %d\n", pi$roles$count %||% 0L))
  cat(sprintf("  DAGs           : %d\n", pi$dags$count %||% 0L))

  invisible(object)
}

#' @export
`$.redcap_project` <- function(x, name) {
  v <- NextMethod()
  if (!is.null(v)) return(v)
  d <- .subset2(x, "data")
  if (!is.null(d) && name %in% names(d)) return(d[[name]])
  NULL
}

#' @export
`[[.redcap_project` <- function(x, i, ...) {
  v <- NextMethod()
  if (!is.null(v)) return(v)
  if (is.character(i) && length(i) == 1L) {
    d <- .subset2(x, "data")
    if (!is.null(d) && i %in% names(d)) return(d[[i]])
  }
  NULL
}
