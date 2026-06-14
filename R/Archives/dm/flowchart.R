selection_subjects <- function(
    data        = NULL,
    criteres    = NULL,
    out_pdf     = "outputs/flowchart/flowchart.pdf",
    pdf_width   = 8.5,
    pdf_height  = 11,
    verbose     = TRUE,
    save_pdf    = TRUE,
    config_path = "config/config.yml",
    section     = "analysis",
    key         = "criteres",
    data_redcap = NULL
) {
  # Compatibilité ascendante : ancien nom du dataset
  if (is.null(data) && !is.null(data_redcap)) data <- data_redcap
  # ── Dépendances ────────────────────────────────────────────────────────
  for (pkg in c("data.table", "yaml", "rlang", "consort", "grid", "targets")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop(sprintf("Package requis non installé : %s", pkg), call. = FALSE)
    }
  }
  `%||%` <- rlang::`%||%`

  # ── Normalisation de l'entrée ─────────────────────────────────────────
  # Accepte: redcap_project (sortie de import_redcap_project) | liste nommée
  # de data.tables (project$data). Toujours converti en `forms_list`.
  if (inherits(data, "redcap_project")) data <- data$data
  if (!is.list(data) || is.data.frame(data) || is.null(names(data))) {
    stop("`data` doit être un `redcap_project` ou une liste nommée de data.tables.",
         call. = FALSE)
  }
  forms_list <- lapply(data, data.table::as.data.table)

  # ── Helpers internes ───────────────────────────────────────────────────
  read_criteres <- function(path, section, key) {
    cfg <- yaml::read_yaml(path)

    crit_raw <- cfg[[section]][[key]]
    if (is.null(crit_raw) || !is.list(crit_raw)) {
      stop(sprintf("Aucun critère trouvé dans cfg[['%s']][['%s']].", section, key), call. = FALSE)
    }

    crit <- lapply(crit_raw, function(x) {
      if (is.null(x$label) || is.null(x$expr)) {
        stop("Chaque critère doit avoir au moins 'label' et 'expr' dans le YAML.", call. = FALSE)
      }
      x$type <- x$type %||% "inclusion"
      x$expr <- rlang::parse_expr(x$expr)
      x
    })

    labs <- vapply(crit, `[[`, character(1), "label")
    names(crit) <- make.unique(labs)
    crit
  }

  apply_flowchart <- function(dt, criteres) {
    if (!"record_id" %in% names(dt)) {
      stop("La table 'dt' doit contenir une colonne record_id.")
    }

    current <- data.table::copy(dt)
    N0 <- nrow(current)

    log <- data.table::data.table(
      etape      = 0L,
      type       = "source",
      label      = "Total des enregistrements",
      n_avant    = N0,
      n_exclus   = 0L,
      n_apres    = N0,
      ids_exclus = list(character(0))   # <-- nouveau (list-column)
    )

    for (i in seq_along(criteres)) {
      crit    <- criteres[[i]]
      n_avant <- nrow(current)
      type    <- crit$type %||% "inclusion"

      ids_avant <- as.character(current$record_id)

      mask <- current[, eval(crit$expr)]
      mask[is.na(mask)] <- FALSE

      # ids exclus à cette étape (ordre conservé, uniques)
      ids_exclus_i <- unique(ids_avant[!mask])

      current <- current[mask]
      n_apres  <- nrow(current)
      n_exclus <- n_avant - n_apres

      log <- data.table::rbindlist(
        list(log, data.table::data.table(
          etape      = as.integer(i),
          type       = type,
          label      = crit$label,
          n_avant    = n_avant,
          n_exclus   = n_exclus,
          n_apres    = n_apres,
          ids_exclus = list(ids_exclus_i)  # <-- nouveau
        )),
        use.names = TRUE
      )
    }

    log[, pct_exclus := round(100 * data.table::fifelse(n_avant == 0L, 0, n_exclus / n_avant), 1)]
    log[, cum_exclus := cumsum(data.table::fifelse(is.na(n_exclus), 0L, n_exclus))]
    log[, pct_cum_exclus := round(100 * (1 - n_apres / N0), 1)]

    # optionnel mais pratique pour contrôler
    log[, n_ids_exclus := lengths(ids_exclus)]

    list(
      cohorte   = current,
      flowchart = log,
      ids       = current$record_id
    )
  }

  extract_vars <- function(expr) {
    # garde la logique simple : variables = all.vars - quelques constantes/fonctions évidentes
    all_names <- all.vars(expr)
    setdiff(all_names, c("TRUE", "FALSE", "NA", "is.na"))
  }

  save_consort_pdf <- function(g, file, width, height) {
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)

    # Évite de conserver un ancien PDF ouvert/caché
    if (file.exists(file)) unlink(file)

    # Construire directement le grob consort
    grob <- consort::build_grid(g)

    grDevices::cairo_pdf(
      filename = file,
      width    = width,
      height   = height,
      onefile  = FALSE
    )

    on.exit(grDevices::dev.off(), add = TRUE)

    grid::grid.newpage()
    grid::grid.draw(grob)

    invisible(file)
  }

  # ── 1) Critères ────────────────────────────────────────────────────────
  # Sources, par priorité décroissante:
  #   1. argument `criteres`
  #   2. CONFIG global (CONFIG[[section]][[key]] -> ex: CONFIG$analysis$criteres)
  #   3. YAML `config_path`
  # Si toujours rien -> pass-through : tous les sujets inclus.
  if (is.null(criteres) && exists("CONFIG", envir = .GlobalEnv)) {
    cfg_obj  <- get("CONFIG", envir = .GlobalEnv)
    criteres <- cfg_obj[[section]][[key]]
  }

  if (!is.null(criteres)) {
    criteres <- lapply(criteres, function(x) {
      if (is.null(x$label) || is.null(x$expr)) {
        stop("Chaque critère doit avoir 'label' et 'expr'.", call. = FALSE)
      }
      x$type <- x$type %||% "inclusion"
      if (is.character(x$expr)) x$expr <- rlang::parse_expr(x$expr)
      x
    })
    labs <- vapply(criteres, `[[`, character(1), "label")
    names(criteres) <- make.unique(labs)
  } else if (file.exists(config_path)) {
    criteres <- tryCatch(
      read_criteres(config_path, section, key),
      error = function(e) NULL
    )
  } else {
    criteres <- NULL
  }

  # Aucun critère défini → inclure tous les sujets sans flowchart
  if (is.null(criteres) || length(criteres) == 0) {
    message("[flowchart] Aucun critère défini — tous les sujets sont inclus.")
    first_with_id <- Find(function(dt) "record_id" %in% names(dt), forms_list)
    all_ids <- if (!is.null(first_with_id))
      as.character(unique(first_with_id$record_id)) else character(0)
    return(list(
      ids      = all_ids,
      cohorte  = list(patients = NULL, selected = NULL),
      flowchart = list(
        table = data.table::data.table(),
        slim  = data.table::data.table()
      ),
      pdf_path = NULL
    ))
  }

  vars_needed <- unique(unlist(lapply(criteres, function(c) extract_vars(c$expr))))
  if (verbose) {
    cat("Variables requises par les critères :\n")
    cat(paste(" ", vars_needed, collapse = "\n"), "\n\n")
  }

  # ── 2) Forçages explicites (form) ──────────────────────────────────────
  forced_list <- lapply(criteres, function(c) {
    if (!is.null(c$form)) {
      data.table::data.table(variable = extract_vars(c$expr), form_name = c$form)
    } else NULL
  })
  forced_list <- Filter(Negate(is.null), forced_list)

  forced <- if (length(forced_list) > 0) {
    data.table::rbindlist(forced_list, use.names = TRUE, fill = TRUE)
  } else {
    data.table::data.table(variable = character(), form_name = character())
  }

  vars_forced <- if (nrow(forced) > 0) forced$variable else character()

  # ── 3) Détection auto des variables (par formulaire) ──────────────────
  # Note: `redcap_data_access_group` n'est PAS ignoré -> peut servir de critère
  # de filtrage par centre (DAG).
  cols_ignore <- c(
    "record_id", "redcap_event_name",
    "redcap_repeat_instance", "redcap_repeat_instrument"
  )

  vars_to_find <- setdiff(vars_needed, vars_forced)
  var_location_auto <- data.table::data.table(variable = character(), form_name = character())

  for (form_name in names(forms_list)) {
    form_cols <- setdiff(names(forms_list[[form_name]]), cols_ignore)
    matched   <- intersect(vars_to_find, form_cols)
    if (length(matched) > 0) {
      var_location_auto <- data.table::rbindlist(
        list(var_location_auto,
             data.table::data.table(variable = matched, form_name = form_name)),
        use.names = TRUE
      )
    }
  }

  var_location <- data.table::rbindlist(list(forced, var_location_auto),
                                        use.names = TRUE, fill = TRUE)
  var_location <- var_location[!duplicated(variable)]

  vars_missing <- setdiff(vars_needed, var_location$variable)
  if (length(vars_missing) > 0) {
    warning(
      "Variable(s) introuvable(s) dans les formulaires : ",
      paste(vars_missing, collapse = ", "),
      "\n  → À calculer après la jointure, avant apply_flowchart().",
      call. = FALSE
    )
  }

  if (verbose) {
    cat("── Mapping variable → formulaire ────────────────────\n")
    var_location[, source := data.table::fifelse(variable %in% vars_forced, "(forcé)", "(auto)")]
    print(var_location, row.names = FALSE)
    cat("─────────────────────────────────────────────────────\n\n")
  }

  # ── 4) Construire table patient (selection) ────────────────────────────
  # On part de TOUS les record_id présents dans n'importe quel formulaire
  # (union), puis on left-join les forms requis. Ainsi, un record absent
  # du formulaire contenant une variable (ex. `record_status` quand le form
  # n'est pas mappé pour cet event) reste dans la table avec la variable à
  # NA — ce qui permet aux critères type `is.na(record_status) | ...` de
  # rattraper ces lignes.
  all_ids <- unique(unlist(lapply(forms_list, function(d) {
    if ("record_id" %in% names(d)) as.character(d$record_id) else character(0)
  })))
  selection <- data.table::data.table(record_id = all_ids)

  forms_needed <- var_location[, unique(form_name)]

  for (fname in forms_needed) {
    form_data <- forms_list[[fname]]
    if (is.null(form_data)) next

    vars      <- var_location[form_name == fname, variable]
    cols_keep <- intersect(c("record_id", "redcap_repeat_instance", vars),
                           names(form_data))
    dt <- form_data[, ..cols_keep]

    is_repeated <- "redcap_repeat_instance" %in% names(dt) &&
      dt[!is.na(redcap_repeat_instance), .N] > 0

    if (is_repeated) {
      dt[, redcap_repeat_instance := as.integer(redcap_repeat_instance)]
      dt <- dt[order(record_id, -redcap_repeat_instance)]
      dt <- dt[!duplicated(record_id)]
      if (verbose) cat(sprintf("  [%s] répété → dernière instance\n", fname))
    } else {
      dt <- dt[!duplicated(record_id)]
      if (verbose) cat(sprintf("  [%s] non répété\n", fname))
    }

    if ("redcap_repeat_instance" %in% names(dt))
      dt[, redcap_repeat_instance := NULL]

    # Aligner le type de record_id pour le merge
    dt[, record_id := as.character(record_id)]

    selection <- merge(selection, dt, by = "record_id", all.x = TRUE)
  }

  if (verbose) {
    cat(sprintf("\n✓ Tableau patient : %d lignes × %d colonnes\n\n", nrow(selection), ncol(selection)))
  }

  # ── 5) Flowchart + version slim + plot consort ─────────────────────────
  result <- apply_flowchart(selection, criteres)

  fc <- data.table::as.data.table(result$flowchart)
  data.table::setorder(fc, etape)

  fc_slim <- fc[etape == 0 | n_exclus > 0]

  # Ajout nœud final
  last <- fc_slim[.N]
  final_row <- last[, .(
    etape          = etape + 1L,
    type           = "final",
    label          = "Cohorte analysée",
    n_avant        = n_apres,
    n_exclus       = 0L,
    n_apres        = n_apres,
    pct_exclus     = 0,
    cum_exclus     = cum_exclus,
    pct_cum_exclus = pct_cum_exclus,
    ids_exclus     = list(character(0)),
    n_ids_exclus   = 0L
  )]

  fc_slim <- data.table::rbindlist(list(fc_slim, final_row), use.names = TRUE)

  # Libellés courts — troncature générique à 35 caractères
  max_lbl <- 35L
  fc_slim[, label_short := data.table::fifelse(
    nchar(label) > max_lbl,
    paste0(substr(label, 1L, max_lbl - 1L), "\u2026"),
    label
  )]

  main_txt <- sprintf("%s\n(n = %d)", fc_slim$label_short, fc_slim$n_apres)

  # Le grob consort n'est construit QUE si on sauvegarde : `consort::add_box()`
  # mesure le texte et déclenche l'ouverture du device par défaut (= création
  # de `Rplots.pdf` à la racine en mode batch).
  g <- NULL
  saved_file <- NULL
  if (isTRUE(save_pdf)) {
    g <- consort::add_box(txt = main_txt[1], text_width = 28)

    if (nrow(fc_slim) >= 2) {
      for (i in 2:nrow(fc_slim)) {
        if (fc_slim$n_exclus[i] > 0) {
          g <- consort::add_side_box(
            g,
            txt = sprintf("Exclus\nn=%d (%.1f%%)", fc_slim$n_exclus[i], fc_slim$pct_exclus[i]),
            text_width = 14,
            box_gp = grid::gpar(fill = "#f9d6d6")
          )
        }

        is_last <- (i == nrow(fc_slim))
        g <- consort::add_box(
          g,
          txt = main_txt[i],
          text_width = 28,
          box_gp = grid::gpar(fill = if (is_last) "#d5f5e3" else "white")
        )
      }
    }

    saved_file <- save_consort_pdf(g, out_pdf, pdf_width, pdf_height)
  }

  # ── Sortie ────────────────────────────────────────────────────────────
  # `pdf_path` est exposé au top-level pour homogénéité avec le mode
  # passe-tout (qu'il y ait des critères ou pas, le QMD lit la même clé).
  out <- list(
    ids      = result$ids,
    pdf_path = saved_file,
    cohorte  = list(
      patients = selection,          # table patient (join)
      selected = result$cohorte      # après critères
    ),
    flowchart = list(
      table = list(
        full = fc,
        slim = fc_slim     # après critères
      ),
      plot = list(
        graph = g,
        pdf   = saved_file
      )
    )
  )

  out
}
