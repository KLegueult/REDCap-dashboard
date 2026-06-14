# R/25_redcap_import.R
# ============================================================================
# Pipeline d'import REDCap complet (mono-projet)
# ============================================================================

#' Import complet du projet REDCap en une seule commande
#'
#' Pipeline "one-liner" qui enchaîne:
#' 1. Export metadata + records depuis l'API REDCap
#' 2. Inférence des types R depuis la metadata
#' 3. Expansion des checkboxes
#' 4. Normalisation des données
#' 5. Application des types et labels
#'
#' @param mode Mode de conversion des factors: "factor", "labelled", ou "raw"
#' @param refresh Si TRUE, force un nouvel export depuis REDCap (ignore le cache)
#' @param cache_root Répertoire racine du cache
#' @param max_cache_hours TTL du cache en heures (NULL = pas d'expiration)
#' @param format Format d'export: "csv" (recommandé) ou "json"
#' @param records_args Arguments additionnels pour l'export records
#' @param normalize Si TRUE, applique normalize_records()
#' @param timeout_sec Timeout API pour les records
#' @return Liste avec data, metadata, choices_map, meta, summary
#' @export
redcap_import <- function(mode = c("factor", "labelled", "raw"),
                          refresh = FALSE,
                          cache_root = NULL,
                          max_cache_hours = NULL,
                          format = c("csv", "json"),
                          records_args = list(),
                          normalize = TRUE,
                          timeout_sec = 300) {

  mode   <- match.arg(mode)
  format <- match.arg(format)

  start_time <- Sys.time()

  .rc_info("========================================")
  .rc_info("Import REDCap")
  .rc_info("========================================")

  # ---- 1. Export Metadata ----
  .rc_info("[1/5] Export metadata...")
  meta_result <- export_metadata_raw(
    refresh         = refresh,
    cache_root      = cache_root,
    max_cache_hours = max_cache_hours
  )

  # ---- 2. Export Records ----
  .rc_info("[2/5] Export records...")
  rec_result <- export_records_raw(
    refresh         = refresh,
    cache_root      = cache_root,
    max_cache_hours = max_cache_hours,
    format          = format,
    records_args    = records_args,
    timeout_sec     = timeout_sec
  )

  # ---- 3. Inférence des types ----
  .rc_info("[3/5] Inférence des types...")
  meta_typed <- infer_types_from_metadata(meta_result$data)

  # ---- 4. Expansion checkboxes ----
  .rc_info("[4/5] Expansion des checkboxes...")
  meta_expanded <- expand_checkbox_metadata(meta_typed, rec_result$data)

  # ---- 5. Normalisation + Typage ----
  .rc_info("[5/5] Normalisation et typage...")

  rec_raw        <- rec_result$data
  rec_normalized <- rec_raw

  if (isTRUE(normalize)) {
    rec_normalized <- normalize_records(
      rec_raw,
      metadata_typed    = meta_expanded,
      empty_to_na_scope = "typed_only"
    )
  }

  rec_typed <- apply_types_and_labels(rec_normalized, meta_expanded, mode = mode)

  # ---- Résumé ----
  elapsed <- round(as.numeric(difftime(Sys.time(), start_time, units = "secs")), 1)

  summary_info <- list(
    n_records       = nrow(rec_typed),
    n_variables     = ncol(rec_typed),
    n_fields_meta   = nrow(meta_expanded),
    mode            = mode,
    format          = format,
    normalized      = normalize,
    meta_from_cache = isTRUE(meta_result$meta$from_cache),
    rec_from_cache  = isTRUE(rec_result$meta$from_cache),
    elapsed_sec     = elapsed,
    timestamp       = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  )

  .rc_info("========================================")
  .rc_info("Import terminé en %.1fs", elapsed)
  .rc_info("  Records: %d lignes x %d colonnes", nrow(rec_typed), ncol(rec_typed))
  .rc_info("  Source: %s", if (summary_info$rec_from_cache) "cache" else "API REDCap")
  .rc_info("========================================")

  list(
    data = list(
      raw        = rec_raw,
      normalized = rec_normalized,
      typed      = rec_typed
    ),
    metadata = list(
      raw      = meta_result$data,
      typed    = meta_typed,
      expanded = meta_expanded
    ),
    choices_map = attr(meta_expanded, "choices_map"),
    meta = list(
      records  = rec_result$meta,
      metadata = meta_result$meta
    ),
    summary = summary_info
  )
}

#' Import REDCap avec gestion automatique des repeating instruments
#'
#' @inheritParams redcap_import
#' @param split_repeating Si TRUE, sépare automatiquement les instruments répétés
#' @return Liste enrichie avec données séparées
#' @export
redcap_import_full <- function(split_repeating = TRUE, ...) {

  result <- redcap_import(...)

  data_typed <- result$data$typed

  if (isTRUE(split_repeating) && "redcap_repeat_instrument" %in% names(data_typed)) {

    result$data_split      <- split_repeating_instruments(data_typed)
    result$instance_counts <- count_repeating_instances(data_typed)

    instruments <- unique(data_typed$redcap_repeat_instrument)
    instruments <- instruments[!is.na(instruments)]
    result$repeating_instruments <- instruments

  } else {
    result$data_split            <- NULL
    result$instance_counts       <- NULL
    result$repeating_instruments <- NULL
  }

  if ("redcap_event_name" %in% names(data_typed)) {
    result$events          <- unique(data_typed$redcap_event_name)
    result$is_longitudinal <- TRUE
  } else {
    result$events          <- NULL
    result$is_longitudinal <- FALSE
  }

  result
}
