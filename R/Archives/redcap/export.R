# R/22_redcap_export.R
# ============================================================================
# Export de données REDCap avec système de cache (mono-projet)
# ============================================================================

# ---- Configuration du cache ----

#' Obtenir le répertoire de cache REDCap
#'
#' @param cache_root Racine du cache
#' @return Chemin du répertoire
#' @keywords internal
.rc_cache_dir <- function(cache_root = NULL) {
  if (is.null(cache_root)) {
    cache_root <- getOption("redcap.cache_root", file.path("data", "redcap_cache"))
  }
  if (!dir.exists(cache_root)) {
    dir.create(cache_root, recursive = TRUE, showWarnings = FALSE)
    .rc_debug("Répertoire cache créé: %s", cache_root)
  }
  cache_root
}

#' Générer un timestamp pour le cache
#' @keywords internal
.rc_cache_stamp <- function() {
  format(Sys.time(), "%Y%m%d-%H%M%S")
}

#' Écrire dans le cache avec lien "latest"
#' @keywords internal
.rc_cache_write <- function(obj, path_rds, latest_rds = NULL) {
  saveRDS(obj, path_rds)
  .rc_debug("Cache écrit: %s", basename(path_rds))
  if (!is.null(latest_rds)) {
    file.copy(path_rds, latest_rds, overwrite = TRUE)
  }
  invisible(path_rds)
}

#' Lire depuis le cache avec vérification TTL
#' @keywords internal
.rc_cache_read <- function(latest_rds, max_age_hours = NULL) {
  if (!file.exists(latest_rds)) {
    .rc_debug("Cache inexistant: %s", basename(latest_rds))
    return(NULL)
  }

  if (!is.null(max_age_hours)) {
    info <- file.info(latest_rds)
    age_hours <- as.numeric(difftime(Sys.time(), info$mtime, units = "hours"))
    if (age_hours > max_age_hours) {
      .rc_info("Cache expiré (%.1fh > %dh): %s", age_hours, max_age_hours, basename(latest_rds))
      return(NULL)
    }
    .rc_debug("Cache valide (%.1fh <= %dh)", age_hours, max_age_hours)
  }

  .rc_try(
    readRDS(latest_rds),
    on_error = NULL,
    msg_prefix = "Erreur lecture cache"
  )
}

# ---- Export Metadata ----

#' Export brut des metadata REDCap (avec cache)
#'
#' @param refresh Si TRUE, force un nouvel export même si cache présent
#' @param cache_root Dossier racine du cache
#' @param max_cache_hours TTL du cache en heures (NULL = infini)
#' @param timeout_sec Timeout API
#' @return Liste: data (metadata), meta (infos cache)
#' @export
export_metadata_raw <- function(refresh = FALSE,
                                cache_root = NULL,
                                max_cache_hours = NULL,
                                timeout_sec = 60) {

  cache_dir  <- .rc_cache_dir(cache_root)
  latest_rds <- file.path(cache_dir, "metadata_latest.rds")

  if (!isTRUE(refresh)) {
    cached <- .rc_cache_read(latest_rds, max_cache_hours)
    if (!is.null(cached)) {
      .rc_info("Metadata chargée depuis cache")
      return(list(
        data = cached$data,
        meta = c(cached$meta, list(from_cache = TRUE, latest_rds = latest_rds))
      ))
    }
  }

  .rc_info("Export metadata depuis REDCap...")

  res <- redcap_post(
    content     = "metadata",
    body        = list(format = "json", returnFormat = "json"),
    timeout_sec = timeout_sec,
    quiet       = TRUE
  )

  if (!isTRUE(res$ok)) {
    .rc_abort("Export metadata échoué: %s", res$error %||% "erreur inconnue")
  }

  .rc_require("jsonlite", "parsing JSON")
  dat <- jsonlite::fromJSON(res$text, simplifyDataFrame = TRUE)

  .rc_info("Metadata exportée: %d champs", nrow(dat))

  stamp <- .rc_cache_stamp()
  out <- list(
    data = dat,
    meta = list(
      exported_at = stamp,
      n_fields    = nrow(dat)
    )
  )

  path_rds <- file.path(cache_dir, paste0("metadata_", stamp, ".rds"))
  .rc_cache_write(out, path_rds, latest_rds)

  list(
    data = dat,
    meta = c(out$meta, list(from_cache = FALSE, path_rds = path_rds, latest_rds = latest_rds))
  )
}

# ---- Export Records ----

#' Export brut des records REDCap (avec cache)
#'
#' @param refresh Si TRUE, force un nouvel export
#' @param cache_root Dossier racine du cache
#' @param max_cache_hours TTL du cache en heures (NULL = infini)
#' @param format "csv" (recommandé) ou "json"
#' @param records_args Arguments additionnels REDCap
#' @param timeout_sec Timeout API
#' @return Liste: data (data.frame), meta (infos cache)
#' @export
export_records_raw <- function(refresh = FALSE,
                               cache_root = NULL,
                               max_cache_hours = NULL,
                               format = c("csv", "json"),
                               records_args = list(),
                               timeout_sec = 300) {

  format <- match.arg(format)
  cache_dir <- .rc_cache_dir(cache_root)

  cache_suffix <- if (length(records_args) > 0) {
    paste0("_", digest::digest(records_args, algo = "crc32"))
  } else ""
  latest_rds <- file.path(cache_dir, paste0("records_", format, cache_suffix, "_latest.rds"))

  if (!isTRUE(refresh)) {
    cached <- .rc_cache_read(latest_rds, max_cache_hours)
    if (!is.null(cached)) {
      .rc_info("Records chargés depuis cache (%d lignes)", nrow(cached$data))
      return(list(
        data = cached$data,
        meta = c(cached$meta, list(from_cache = TRUE, latest_rds = latest_rds))
      ))
    }
  }

  .rc_info("Export records depuis REDCap (format=%s)...", format)

  body <- list(
    format                 = format,
    type                   = "flat",
    rawOrLabel             = "raw",
    rawOrLabelHeaders      = "raw",
    exportCheckboxLabel    = "false",
    exportDataAccessGroups = "true",
    returnFormat           = if (format == "json") "json" else "csv"
  )

  for (nm in names(records_args)) {
    val <- records_args[[nm]]
    if (is.character(val) && length(val) > 1) {
      body[[nm]] <- paste(val, collapse = ",")
    } else {
      body[[nm]] <- val
    }
  }

  if (!is.null(records_args$exportDataAccessGroups)) {
    body$exportDataAccessGroups <- tolower(as.character(records_args$exportDataAccessGroups))
  }

  res <- redcap_post(
    content     = "record",
    body        = body,
    timeout_sec = timeout_sec,
    quiet       = TRUE
  )

  if (!isTRUE(res$ok)) {
    .rc_abort("Export records échoué: %s", res$error %||% "erreur inconnue")
  }

  dat <- NULL
  if (format == "json") {
    .rc_require("jsonlite", "parsing JSON")
    dat <- jsonlite::fromJSON(res$text, simplifyDataFrame = TRUE)
  } else {
    if (.rc_is_installed("readr")) {
      # Lire tout en character: on évite les warnings vroom dus à un type
      # mal deviné, et on délègue le typage à `apply_types_and_labels()`
      # qui s'appuie sur la metadata REDCap (source de vérité).
      dat <- readr::read_csv(
        file           = I(res$text),
        show_col_types = FALSE,
        progress       = FALSE,
        locale         = readr::locale(encoding = "UTF-8"),
        col_types      = readr::cols(.default = readr::col_character())
      )
      dat <- as.data.frame(dat, stringsAsFactors = FALSE)
    } else {
      con <- textConnection(res$text)
      on.exit(close(con), add = TRUE)
      dat <- utils::read.csv(con, stringsAsFactors = FALSE, check.names = FALSE)
    }
  }

  .rc_info("Records exportés: %d lignes x %d colonnes", nrow(dat), ncol(dat))

  stamp <- .rc_cache_stamp()
  out <- list(
    data = dat,
    meta = list(
      exported_at  = stamp,
      format       = format,
      records_args = records_args,
      n_rows       = nrow(dat),
      n_cols       = ncol(dat)
    )
  )

  path_rds <- file.path(cache_dir, paste0("records_", format, cache_suffix, "_", stamp, ".rds"))
  .rc_cache_write(out, path_rds, latest_rds)

  list(
    data = dat,
    meta = c(out$meta, list(from_cache = FALSE, path_rds = path_rds, latest_rds = latest_rds))
  )
}

# ---- Export paginé pour gros projets ----

#' Export paginé des records pour les gros projets
#'
#' @param batch_size Nombre de records par batch
#' @param records_args Arguments additionnels
# ---- Gestion des repeating instruments ----

#' Séparer les données principales des instruments répétés
#'
#' @param df data.frame exporté de REDCap
#' @param id_field Champ identifiant (défaut: première colonne)
#' @return Liste avec data_main et une entrée par instrument répété
#' @export
split_repeating_instruments <- function(df, id_field = NULL) {

  if (!is.data.frame(df)) {
    stop("df doit être un data.frame", call. = FALSE)
  }

  if (is.null(id_field)) {
    id_field <- names(df)[1]
  }

  if (!"redcap_repeat_instrument" %in% names(df)) {
    message("Pas de repeating instruments détectés")
    return(list(data_main = df))
  }

  ctrl_cols <- c("redcap_repeat_instrument", "redcap_repeat_instance",
                 "redcap_event_name", "redcap_data_access_group")
  ctrl_cols <- intersect(ctrl_cols, names(df))

  is_main <- is.na(df$redcap_repeat_instrument)
  df_main <- df[is_main, ]

  cols_main <- names(df_main)[colSums(!is.na(df_main)) > 0 | names(df_main) == id_field]
  cols_main <- setdiff(cols_main, c("redcap_repeat_instrument", "redcap_repeat_instance"))
  df_main   <- df_main[, cols_main, drop = FALSE]

  result <- list(data_main = df_main)

  instruments <- unique(df$redcap_repeat_instrument)
  instruments <- instruments[!is.na(instruments)]

  for (inst in instruments) {
    df_inst <- df[df$redcap_repeat_instrument == inst & !is.na(df$redcap_repeat_instrument), ]
    cols_inst <- names(df_inst)[colSums(!is.na(df_inst)) > 0 | names(df_inst) %in% c(id_field, ctrl_cols)]
    df_inst <- df_inst[, cols_inst, drop = FALSE]
    inst_name <- paste0("data_", gsub("[^a-zA-Z0-9]", "_", inst))
    result[[inst_name]] <- df_inst
  }

  message(sprintf("Données séparées: 1 principal + %d instruments répétés", length(instruments)))
  for (inst in instruments) {
    inst_name <- paste0("data_", gsub("[^a-zA-Z0-9]", "_", inst))
    n <- nrow(result[[inst_name]])
    message(sprintf("  - %s: %d instances", inst, n))
  }

  result
}

#' Découper le dataset typé en un tableau par formulaire
#'
#' Non-répétés : 1 ligne par record (× event si longitudinal).
#' Répétés : N lignes par record, avec `redcap_repeat_instance`.
#'
#' @param typed data.frame typé (sortie de `redcap_import()$data$typed`)
#' @param metadata_expanded metadata expandée (avec colonne `form_name`)
#' @param repeating_instruments noms des formulaires répétés
#' @return Liste nommée: form_name -> data.table
#' @export
split_by_form <- function(typed, metadata_expanded,
                          repeating_instruments = character()) {

  if (!is.data.frame(typed) || nrow(typed) == 0) return(list())
  if (!is.data.frame(metadata_expanded) ||
      !all(c("field_name", "form_name") %in% names(metadata_expanded))) {
    stop("metadata_expanded doit contenir 'field_name' et 'form_name'.",
         call. = FALSE)
  }

  DT <- data.table::as.data.table(typed)

  id_field   <- names(DT)[1]
  has_event  <- "redcap_event_name"        %in% names(DT)
  has_repeat <- "redcap_repeat_instrument" %in% names(DT)

  meta_cols <- intersect(
    c("redcap_event_name", "redcap_repeat_instrument",
      "redcap_repeat_instance", "redcap_data_access_group"),
    names(DT)
  )

  fmap <- setNames(metadata_expanded$form_name,
                   metadata_expanded$field_name)
  fmap <- fmap[!is.na(fmap)]

  data_fields <- setdiff(names(DT), c(id_field, meta_cols))
  forms <- unique(unname(fmap[data_fields]))
  forms <- forms[!is.na(forms)]

  # Helper: une valeur est-elle "vide" ? (NA ou chaîne ne contenant que des espaces)
  .is_blank <- function(x) {
    if (is.character(x)) is.na(x) | !nzchar(trimws(x)) else is.na(x)
  }

  out <- list()
  for (form in forms) {
    form_fields <- intersect(names(fmap)[fmap == form], data_fields)
    is_rep      <- form %in% repeating_instruments

    keep <- c(id_field,
              if (has_event) "redcap_event_name",
              if ("redcap_data_access_group" %in% names(DT)) "redcap_data_access_group",
              if (is_rep)    "redcap_repeat_instance",
              form_fields)
    keep <- intersect(keep, names(DT))

    # Filtre par statut repeating
    if (is_rep && has_repeat) {
      row_mask <- !is.na(DT$redcap_repeat_instrument) &
                  DT$redcap_repeat_instrument == form
    } else if (has_repeat) {
      row_mask <- is.na(DT$redcap_repeat_instrument)
    } else {
      row_mask <- rep(TRUE, nrow(DT))
    }

    # Drop des lignes où le formulaire n'est pas mappé pour cet event:
    # REDCap remplit `<form>_complete` (0/1/2) uniquement aux events où le
    # formulaire est mappé. Une valeur vide ou NA = pas mappé -> ligne inutile.
    # Fallback (`<form>_complete` absent): on exige au moins un champ rempli.
    complete_col <- paste0(form, "_complete")
    if (complete_col %in% names(DT)) {
      row_mask <- row_mask & !.is_blank(DT[[complete_col]])
    } else if (length(form_fields) > 0) {
      DT_form  <- DT[, form_fields, with = FALSE]
      is_filled <- Reduce(`|`, lapply(DT_form, function(x) !.is_blank(x)))
      row_mask <- row_mask & is_filled
    }

    out[[form]] <- DT[row_mask, keep, with = FALSE]
  }

  out
}

#' Compter les instances par patient
#'
#' @param df data.frame avec repeating instruments
#' @param id_field Champ identifiant
#' @return data.frame avec compte par instrument
#' @export
count_repeating_instances <- function(df, id_field = NULL) {

  if (is.null(id_field)) {
    id_field <- names(df)[1]
  }

  if (!"redcap_repeat_instrument" %in% names(df)) {
    message("Pas de repeating instruments")
    return(NULL)
  }

  df_rep <- df[!is.na(df$redcap_repeat_instrument), ]

  if (nrow(df_rep) == 0) {
    message("Aucune instance répétée trouvée")
    return(NULL)
  }

  counts <- aggregate(
    redcap_repeat_instance ~ df_rep[[id_field]] + redcap_repeat_instrument,
    data = df_rep,
    FUN = max
  )
  names(counts) <- c(id_field, "instrument", "n_instances")

  instruments <- unique(counts$instrument)
  ids         <- unique(counts[[id_field]])

  result <- data.frame(id = ids, stringsAsFactors = FALSE)
  names(result) <- id_field

  for (inst in instruments) {
    col_name <- paste0("n_", gsub("[^a-zA-Z0-9]", "_", inst))
    sub <- counts[counts$instrument == inst, ]
    idx <- match(result[[id_field]], sub[[id_field]])
    result[[col_name]] <- sub$n_instances[idx]
    result[[col_name]][is.na(result[[col_name]])] <- 0L
  }

  result
}
