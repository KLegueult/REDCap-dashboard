latest_inclusion_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*
     FROM inclusion_snapshots s
     JOIN (
       SELECT dossier_id, MAX(snapshot_date || printf('%010d', id)) AS marker
       FROM inclusion_snapshots
       GROUP BY dossier_id
     ) latest
       ON latest.dossier_id = s.dossier_id
      AND latest.marker = s.snapshot_date || printf('%010d', s.id)"
  ))
}

inactivity_alerts <- function(conn, reference_date = Sys.Date(), threshold_days = 30) {
  latest <- latest_inclusion_snapshots(conn)
  if (nrow(latest) == 0) {
    return(data.table::data.table())
  }

  dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title, priority FROM dossiers"))
  out <- merge(latest, dossiers, by.x = "dossier_id", by.y = "id", all.x = TRUE)
  out[, days_since_last_inclusion := as.integer(as.Date(reference_date) - as.Date(last_inclusion_date))]
  out[is.na(days_since_last_inclusion), days_since_last_inclusion := Inf]
  out[, inactive := days_since_last_inclusion >= threshold_days]
  out[inactive == TRUE]
}

latest_quality_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT q.*, p.dossier_id, p.pid
     FROM data_quality_snapshots q
     JOIN redcap_projects p ON p.id = q.redcap_project_id
     JOIN (
       SELECT redcap_project_id, MAX(snapshot_date || printf('%010d', id)) AS marker
       FROM data_quality_snapshots
       GROUP BY redcap_project_id
     ) latest
       ON latest.redcap_project_id = q.redcap_project_id
      AND latest.marker = q.snapshot_date || printf('%010d', q.id)"
  ))
}

latest_project_info_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*, p.dossier_id, p.pid
     FROM project_info_snapshots s
     JOIN redcap_projects p ON p.id = s.redcap_project_id
     JOIN (
       SELECT redcap_project_id, MAX(snapshot_date || printf('%010d', id)) AS marker
       FROM project_info_snapshots
       GROUP BY redcap_project_id
     ) latest
       ON latest.redcap_project_id = s.redcap_project_id
      AND latest.marker = s.snapshot_date || printf('%010d', s.id)"
  ))
}

latest_form_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*, p.dossier_id, p.pid
     FROM form_snapshots s
     JOIN redcap_projects p ON p.id = s.redcap_project_id
     JOIN (
       SELECT redcap_project_id, form_name, MAX(snapshot_date || printf('%010d', id)) AS marker
       FROM form_snapshots
       GROUP BY redcap_project_id, form_name
     ) latest
       ON latest.redcap_project_id = s.redcap_project_id
      AND latest.form_name = s.form_name
      AND latest.marker = s.snapshot_date || printf('%010d', s.id)"
  ))
}

latest_user_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*, p.dossier_id, p.pid
     FROM user_snapshots s
     JOIN redcap_projects p ON p.id = s.redcap_project_id
     JOIN (
       SELECT redcap_project_id, username, MAX(snapshot_date || printf('%010d', id)) AS marker
       FROM user_snapshots
       GROUP BY redcap_project_id, username
     ) latest
       ON latest.redcap_project_id = s.redcap_project_id
      AND latest.username = s.username
      AND latest.marker = s.snapshot_date || printf('%010d', s.id)"
  ))
}

latest_record_metric_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*, p.dossier_id, p.pid
     FROM record_metric_snapshots s
     JOIN redcap_projects p ON p.id = s.redcap_project_id
     JOIN (
       SELECT redcap_project_id, MAX(snapshot_date || printf('%010d', id)) AS marker
       FROM record_metric_snapshots
       GROUP BY redcap_project_id
     ) latest
       ON latest.redcap_project_id = s.redcap_project_id
      AND latest.marker = s.snapshot_date || printf('%010d', s.id)"
  ))
}

latest_log_activity_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*, p.dossier_id, p.pid
     FROM log_activity_snapshots s
     JOIN redcap_projects p ON p.id = s.redcap_project_id
     JOIN (
       SELECT redcap_project_id, MAX(snapshot_date || printf('%010d', id)) AS marker
       FROM log_activity_snapshots
       GROUP BY redcap_project_id
     ) latest
       ON latest.redcap_project_id = s.redcap_project_id
      AND latest.marker = s.snapshot_date || printf('%010d', s.id)"
  ))
}

latest_inclusion_daily_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*, p.dossier_id, p.pid
     FROM inclusion_daily_snapshots s
     JOIN redcap_projects p ON p.id = s.redcap_project_id
     JOIN (
       SELECT redcap_project_id, MAX(snapshot_date) AS snapshot_date
       FROM inclusion_daily_snapshots
       GROUP BY redcap_project_id
     ) latest
       ON latest.redcap_project_id = s.redcap_project_id
      AND latest.snapshot_date = s.snapshot_date"
  ))
}

latest_form_activity_daily_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*, p.dossier_id, p.pid
     FROM form_activity_daily_snapshots s
     JOIN redcap_projects p ON p.id = s.redcap_project_id
     JOIN (
       SELECT redcap_project_id, MAX(snapshot_date) AS snapshot_date
       FROM form_activity_daily_snapshots
       GROUP BY redcap_project_id
     ) latest
       ON latest.redcap_project_id = s.redcap_project_id
      AND latest.snapshot_date = s.snapshot_date"
  ))
}

latest_user_activity_daily_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*, p.dossier_id, p.pid
     FROM user_activity_daily_snapshots s
     JOIN redcap_projects p ON p.id = s.redcap_project_id
     JOIN (
       SELECT redcap_project_id, MAX(snapshot_date) AS snapshot_date
       FROM user_activity_daily_snapshots
       GROUP BY redcap_project_id
     ) latest
       ON latest.redcap_project_id = s.redcap_project_id
      AND latest.snapshot_date = s.snapshot_date"
  ))
}

latest_api_capability_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*, p.dossier_id, p.pid
     FROM api_capability_snapshots s
     JOIN redcap_projects p ON p.id = s.redcap_project_id
     JOIN (
       SELECT redcap_project_id, endpoint_name, MAX(snapshot_date || printf('%010d', id)) AS marker
       FROM api_capability_snapshots
       GROUP BY redcap_project_id, endpoint_name
     ) latest
       ON latest.redcap_project_id = s.redcap_project_id
      AND latest.endpoint_name = s.endpoint_name
      AND latest.marker = s.snapshot_date || printf('%010d', s.id)"
  ))
}

dossier_sync_diagnostics <- function(conn, dossier_id = NULL, redcap_project_id = NULL) {
  projects <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT p.id AS redcap_project_id, p.dossier_id, d.title AS dossier,
            p.pid, p.phase, p.last_sync_at
     FROM redcap_projects p
     JOIN dossiers d ON d.id = p.dossier_id
     ORDER BY d.title, p.pid"
  ))
  if (!is.null(dossier_id)) {
    target_dossier_id <- as.integer(dossier_id)
    projects <- projects[projects[["dossier_id"]] == target_dossier_id]
  }
  if (!is.null(redcap_project_id)) {
    target_project_id <- as.integer(redcap_project_id)
    projects <- projects[projects[["redcap_project_id"]] == target_project_id]
  }
  if (nrow(projects) == 0) return(projects)

  count_by_project <- function(table, column_name) {
    out <- data.table::as.data.table(DBI::dbGetQuery(
      conn,
      sprintf(
        "SELECT redcap_project_id, COUNT(*) AS %s
         FROM %s
         GROUP BY redcap_project_id",
        column_name,
        table
      )
    ))
    if (nrow(out) == 0) {
      empty <- data.table::data.table(redcap_project_id = integer())
      empty[, (column_name) := integer()]
      return(empty)
    }
    out
  }

  counts <- list(
    count_by_project("project_info_snapshots", "project_info_rows"),
    count_by_project("metadata_field_snapshots", "metadata_rows"),
    count_by_project("form_snapshots", "form_rows"),
    count_by_project("user_snapshots", "user_rows"),
    count_by_project("record_metric_snapshots", "record_metric_rows"),
    count_by_project("log_activity_snapshots", "log_rows"),
    count_by_project("data_quality_snapshots", "quality_rows")
  )
  out <- Reduce(function(x, y) merge(x, y, by = "redcap_project_id", all.x = TRUE), c(list(projects), counts))

  caps <- latest_api_capability_snapshots(conn)
  caps <- caps[redcap_project_id %in% out$redcap_project_id]
  caps_summary <- if (nrow(caps) > 0) {
    caps[, .(
      api_ok = sum(status == "ok", na.rm = TRUE),
      api_refuse = sum(status == "refuse", na.rm = TRUE),
      api_error = sum(status == "erreur", na.rm = TRUE)
    ), by = redcap_project_id]
  } else {
    data.table::data.table(redcap_project_id = integer(), api_ok = integer(), api_refuse = integer(), api_error = integer())
  }
  out <- merge(out, caps_summary, by = "redcap_project_id", all.x = TRUE)

  numeric_cols <- setdiff(names(out), c("dossier", "pid", "phase", "last_sync_at"))
  numeric_cols <- intersect(numeric_cols, c(
    "project_info_rows", "metadata_rows", "form_rows", "user_rows",
    "record_metric_rows", "log_rows", "quality_rows", "api_ok", "api_refuse", "api_error"
  ))
  for (col in numeric_cols) out[is.na(get(col)), (col) := 0L]
  out[, sync_state := data.table::fifelse(
    project_info_rows + metadata_rows + form_rows + user_rows + record_metric_rows + log_rows > 0,
    "Données présentes",
    "À synchroniser"
  )]
  out[]
}

project_overview <- function(conn) {
  projects <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT p.id AS redcap_project_id, p.dossier_id, d.title AS dossier, p.pid, p.phase
     FROM redcap_projects p
     JOIN dossiers d ON d.id = p.dossier_id"
  ))
  if (nrow(projects) == 0) return(projects)

  records <- latest_record_metric_snapshots(conn)
  users <- latest_user_snapshots(conn)
  forms <- latest_form_snapshots(conn)
  logs <- latest_log_activity_snapshots(conn)
  inclusions <- latest_inclusion_snapshots(conn)

  records_summary <- if (nrow(records) > 0) {
    records[, .(
      records = sum(total_records, na.rm = TRUE),
      rows = sum(total_rows, na.rm = TRUE)
    ), by = redcap_project_id]
  } else data.table::data.table(redcap_project_id = integer(), records = integer(), rows = integer())

  users_summary <- if (nrow(users) > 0) {
    users[, role_display := unique_role_name]
    users[is.na(role_display) | !nzchar(role_display), role_display := role_label]
    users[, .(
      utilisateurs = data.table::uniqueN(username),
      roles = data.table::uniqueN(role_display[!is.na(role_display) & nzchar(role_display)]),
      droits_sensibles = sum(has_sensitive_rights == 1, na.rm = TRUE)
    ), by = redcap_project_id]
  } else data.table::data.table(redcap_project_id = integer(), utilisateurs = integer(), roles = integer(), droits_sensibles = integer())

  forms_summary <- if (nrow(forms) > 0) {
    forms[, .(
      formulaires = data.table::uniqueN(form_name),
      completion_moyenne = round(mean(pct_complete, na.rm = TRUE), 1)
    ), by = redcap_project_id]
  } else data.table::data.table(redcap_project_id = integer(), formulaires = integer(), completion_moyenne = numeric())

  logs_summary <- if (nrow(logs) > 0) {
    logs[, .(
      evenements_30j = sum(total_events, na.rm = TRUE),
      exports_30j = sum(exports, na.rm = TRUE),
      suppressions_30j = sum(record_deletes, na.rm = TRUE)
    ), by = redcap_project_id]
  } else data.table::data.table(redcap_project_id = integer(), evenements_30j = integer(), exports_30j = integer(), suppressions_30j = integer())

  inclusions_summary <- if (nrow(inclusions) > 0) {
    inclusions[, {
      dates <- suppressWarnings(as.Date(last_inclusion_date))
      .(
        inclusions = sum(included_count, na.rm = TRUE),
        inclusions_7j = sum(included_7_days, na.rm = TRUE),
        inclusions_30j = sum(included_30_days, na.rm = TRUE),
        rythme_30j = round(sum(included_30_days, na.rm = TRUE) / 30, 2),
        derniere_inclusion = if (all(is.na(dates))) as.Date(NA) else max(dates, na.rm = TRUE)
      )
    }, by = redcap_project_id]
  } else data.table::data.table(redcap_project_id = integer(), inclusions = integer(), inclusions_7j = integer(), inclusions_30j = integer(), rythme_30j = numeric(), derniere_inclusion = as.Date(character()))

  out <- Reduce(function(x, y) merge(x, y, by = "redcap_project_id", all.x = TRUE), list(
    projects, records_summary, users_summary, forms_summary, logs_summary, inclusions_summary
  ))
  numeric_cols <- c("records", "rows", "utilisateurs", "roles", "droits_sensibles",
                    "formulaires", "evenements_30j", "exports_30j", "suppressions_30j",
                    "inclusions", "inclusions_7j", "inclusions_30j", "rythme_30j")
  for (col in intersect(numeric_cols, names(out))) {
    out[is.na(get(col)), (col) := 0]
  }
  out[]
}

dossier_indicator_cards <- function(conn, dossier_id, reference_date = Sys.Date()) {
  target_dossier_id <- as.integer(dossier_id)
  overview <- project_overview(conn)
  overview <- overview[overview[["dossier_id"]] == target_dossier_id]
  inclusions <- latest_inclusion_snapshots(conn)
  inclusions <- inclusions[inclusions[["dossier_id"]] == target_dossier_id]

  total_records <- if (nrow(overview) == 0) 0 else sum(overview$records, na.rm = TRUE)
  total_users <- if (nrow(overview) == 0) 0 else sum(overview$utilisateurs, na.rm = TRUE)
  total_roles <- if (nrow(overview) == 0) 0 else sum(overview$roles, na.rm = TRUE)
  total_forms <- if (nrow(overview) == 0) 0 else sum(overview$formulaires, na.rm = TRUE)
  included_30 <- if (nrow(inclusions) == 0) 0 else sum(inclusions$included_30_days, na.rm = TRUE)
  rate_30 <- round(included_30 / 30, 2)
  last_date <- if (nrow(inclusions) == 0 || all(is.na(inclusions$last_inclusion_date))) {
    NA_character_
  } else {
    as.character(max(as.Date(inclusions$last_inclusion_date), na.rm = TRUE))
  }
  days_since <- if (is.na(last_date)) NA_integer_ else as.integer(as.Date(reference_date) - as.Date(last_date))

  data.frame(
    label = c("Records", "Utilisateurs", "Rôles", "Formulaires", "Inclusions 30 j", "Rythme 30 j", "Dernière inclusion"),
    value = c(
      format(total_records, big.mark = " ", scientific = FALSE),
      format(total_users, big.mark = " ", scientific = FALSE),
      format(total_roles, big.mark = " ", scientific = FALSE),
      format(total_forms, big.mark = " ", scientific = FALSE),
      format(included_30, big.mark = " ", scientific = FALSE),
      paste0(format(rate_30, decimal.mark = ",", nsmall = 2), "/j"),
      if (is.na(last_date)) "NA" else last_date
    ),
    detail = c(
      "enregistrements uniques",
      "comptes REDCap",
      "rôles affectés",
      "formulaires synchronisés",
      "fenêtre glissante",
      "moyenne quotidienne",
      if (is.na(days_since)) "pas de date" else paste0(days_since, " jour(s)")
    ),
    stringsAsFactors = FALSE
  )
}

inclusion_history <- function(conn, dossier_id) {
  out <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT snapshot_date, SUM(included_count) AS included_count,
            SUM(included_7_days) AS included_7_days,
            SUM(included_30_days) AS included_30_days,
            AVG(daily_rate_30_days) AS daily_rate_30_days,
            MAX(last_inclusion_date) AS last_inclusion_date
     FROM inclusion_snapshots
     WHERE dossier_id = ?
     GROUP BY snapshot_date
     ORDER BY snapshot_date",
    params = list(as.integer(dossier_id))
  ))
  if (nrow(out) == 0) return(out)
  out[, snapshot_date := as.Date(snapshot_date)]
  out[, new_since_previous := included_count - data.table::shift(included_count, fill = included_count[[1]])]
  out[]
}

users_by_role <- function(conn, dossier_id) {
  target_dossier_id <- as.integer(dossier_id)
  users <- latest_user_snapshots(conn)
  users <- users[users[["dossier_id"]] == target_dossier_id]
  if (nrow(users) == 0) return(users)
  users[, role_display := role_label]
  users[is.na(role_display) | !nzchar(role_display), role_display := unique_role_name]
  users[is.na(role_display) | !nzchar(role_display), role_display := "Sans rôle"]
  users[, .(
    utilisateurs = data.table::uniqueN(username),
    droits_sensibles = sum(has_sensitive_rights == 1, na.rm = TRUE),
    expires = sum(!is.na(expiration) & nzchar(expiration) & suppressWarnings(as.Date(expiration) < Sys.Date()), na.rm = TRUE)
  ), by = role_display][order(-utilisateurs, role_display)]
}

forms_completion <- function(conn, dossier_id) {
  target_dossier_id <- as.integer(dossier_id)
  forms <- latest_form_snapshots(conn)
  forms <- forms[forms[["dossier_id"]] == target_dossier_id]
  if (nrow(forms) == 0) return(forms)
  forms[, completion_display := data.table::fifelse(is.na(pct_complete), 0, pct_complete)]
  forms[order(completion_display, form_name)]
}

form_status_summary <- function(conn, dossier_id) {
  forms <- forms_completion(conn, dossier_id)
  if (nrow(forms) == 0) return(forms)
  for (col in c(
    "status_incomplete_count", "status_unverified_count",
    "status_complete_count", "status_missing_count",
    "complete_count", "incomplete_count", "records_with_data"
  )) {
    if (!col %in% names(forms)) forms[, (col) := NA_integer_]
  }
  forms[is.na(status_complete_count), status_complete_count := complete_count]
  forms[is.na(status_incomplete_count), status_incomplete_count := incomplete_count]
  forms[is.na(status_unverified_count), status_unverified_count := 0L]
  forms[is.na(status_missing_count), status_missing_count := 0L]
  for (col in c(
    "status_incomplete_count", "status_unverified_count",
    "status_complete_count", "status_missing_count", "records_with_data"
  )) {
    forms[is.na(get(col)), (col) := 0L]
  }
  forms[, status_total := status_incomplete_count + status_unverified_count + status_complete_count]
  forms[, pct_complete_display := data.table::fifelse(
    status_total > 0,
    round(100 * status_complete_count / status_total, 1),
    completion_display
  )]
  forms[order(pct_complete_display, form_name), .(
    PID = pid,
    Formulaire = form_name,
    Incomplet = status_incomplete_count,
    `À compléter` = status_unverified_count,
    Complet = status_complete_count,
    Manquant = status_missing_count,
    `Taux complet` = paste0(format(pct_complete_display, decimal.mark = ",", nsmall = 1), " %"),
    `Avec données` = records_with_data
  )]
}

dossier_recording_cards <- function(conn, dossier_id) {
  forms <- forms_completion(conn, dossier_id)
  daily <- latest_inclusion_daily_snapshots(conn)
  daily <- daily[daily[["dossier_id"]] == as.integer(dossier_id)]
  activity <- latest_form_activity_daily_snapshots(conn)
  activity <- activity[activity[["dossier_id"]] == as.integer(dossier_id)]

  if (nrow(forms) > 0) {
    for (col in c("status_incomplete_count", "status_unverified_count", "status_complete_count", "status_missing_count")) {
      if (!col %in% names(forms)) forms[, (col) := 0L]
      forms[is.na(get(col)), (col) := 0L]
    }
  }

  data.frame(
    label = c("Formulaires", "Incomplets", "À compléter", "Complets", "Inclusions datées", "Complétions log", "Verrouillages"),
    value = c(
      if (nrow(forms) == 0) "0" else format(data.table::uniqueN(forms$form_name), big.mark = " ", scientific = FALSE),
      if (nrow(forms) == 0) "0" else format(sum(forms$status_incomplete_count, na.rm = TRUE), big.mark = " ", scientific = FALSE),
      if (nrow(forms) == 0) "0" else format(sum(forms$status_unverified_count, na.rm = TRUE), big.mark = " ", scientific = FALSE),
      if (nrow(forms) == 0) "0" else format(sum(forms$status_complete_count, na.rm = TRUE), big.mark = " ", scientific = FALSE),
      if (nrow(daily) == 0) "0" else format(sum(daily$included_count, na.rm = TRUE), big.mark = " ", scientific = FALSE),
      if (nrow(activity) == 0) "0" else format(sum(activity$completion_events, na.rm = TRUE), big.mark = " ", scientific = FALSE),
      if (nrow(activity) == 0) "0" else format(sum(activity$lock_events, na.rm = TRUE), big.mark = " ", scientific = FALSE)
    ),
    detail = c(
      "avec statut synchronisé",
      "statut REDCap 0",
      "statut REDCap 1",
      "statut REDCap 2",
      "depuis la règle d'inclusion",
      "détectées dans les logs",
      "agrégés sans identifiant"
    ),
    stringsAsFactors = FALSE
  )
}

recording_timeline <- function(conn, dossier_id) {
  daily <- latest_inclusion_daily_snapshots(conn)
  daily <- daily[daily[["dossier_id"]] == as.integer(dossier_id)]
  inclusions <- if (nrow(daily) > 0) {
    daily[, .(inclusions = sum(included_count, na.rm = TRUE)), by = .(date = as.Date(inclusion_date))]
  } else {
    data.table::data.table(date = as.Date(character()), inclusions = integer())
  }

  activity <- latest_form_activity_daily_snapshots(conn)
  activity <- activity[activity[["dossier_id"]] == as.integer(dossier_id)]
  completions <- if (nrow(activity) > 0) {
    activity[, .(completions = sum(completion_events, na.rm = TRUE)), by = .(date = as.Date(activity_date))]
  } else {
    data.table::data.table(date = as.Date(character()), completions = integer())
  }

  out <- merge(inclusions, completions, by = "date", all = TRUE)
  if (nrow(out) == 0) return(out)
  for (col in c("inclusions", "completions")) out[is.na(get(col)), (col) := 0L]
  out[order(date)]
}

form_lock_trend <- function(conn, dossier_id) {
  activity <- latest_form_activity_daily_snapshots(conn)
  activity <- activity[activity[["dossier_id"]] == as.integer(dossier_id)]
  if (nrow(activity) == 0) return(activity)
  out <- activity[, .(
    verrouillages = sum(lock_events, na.rm = TRUE),
    deverrouillages = sum(unlock_events, na.rm = TRUE)
  ), by = .(date = as.Date(activity_date), formulaire = form_name)]
  out[verrouillages > 0 | deverrouillages > 0][order(date, formulaire)]
}

user_rights_label <- function(row) {
  labels <- character()
  data_export <- suppressWarnings(as.integer(row$data_export %||% 0L))
  if (!is.na(data_export) && data_export >= 2L) labels <- c(labels, "export complet")
  if (isTRUE(as.integer(row$api_export %||% 0L) == 1L)) labels <- c(labels, "API export")
  if (isTRUE(as.integer(row$api_import %||% 0L) == 1L)) labels <- c(labels, "API import")
  if (isTRUE(as.integer(row$design %||% 0L) == 1L)) labels <- c(labels, "design")
  if (isTRUE(as.integer(row$user_rights %||% 0L) == 1L)) labels <- c(labels, "droits")
  if (isTRUE(as.integer(row$record_delete %||% 0L) == 1L)) labels <- c(labels, "suppression")
  if (isTRUE(as.integer(row$logging %||% 0L) == 1L)) labels <- c(labels, "logs")
  if (isTRUE(as.integer(row$data_quality_execute %||% 0L) == 1L)) labels <- c(labels, "qualité")
  if (length(labels) == 0) "standard" else paste(labels, collapse = ", ")
}

user_other_projects <- function(all_users, target_dossier_id, username, email) {
  email_value <- tolower(trimws(email %||% ""))
  username_value <- tolower(trimws(username %||% ""))
  if (nzchar(email_value)) {
    matches <- all_users[email_key == email_value & dossier_id != target_dossier_id]
  } else {
    matches <- all_users[username_key == username_value & dossier_id != target_dossier_id]
  }
  if (nrow(matches) == 0) return("Non retrouvé")
  matches <- unique(matches[, .(label = paste0(dossier, " (PID ", pid, ")"))])
  paste(matches$label, collapse = "; ")
}

dossier_user_directory <- function(conn, dossier_id) {
  target <- as.integer(dossier_id)
  users <- latest_user_snapshots(conn)
  if (nrow(users) == 0) return(users)

  dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title AS dossier FROM dossiers"))
  all_users <- merge(users, dossiers, by.x = "dossier_id", by.y = "id", all.x = TRUE)
  all_users[, email_key := tolower(trimws(email %||% ""))]
  all_users[, username_key := tolower(trimws(username %||% ""))]
  target_users <- all_users[dossier_id == target]
  if (nrow(target_users) == 0) return(target_users)

  activity <- latest_user_activity_daily_snapshots(conn)
  activity <- activity[activity[["dossier_id"]] == target]
  activity_summary <- if (nrow(activity) > 0) {
    activity[, .(
      Connexions = sum(login_count, na.rm = TRUE),
      Activité = sum(activity_count, na.rm = TRUE),
      Créations = sum(inclusion_count, na.rm = TRUE),
      Complétions = sum(completion_events, na.rm = TRUE),
      Verrouillages = sum(lock_events, na.rm = TRUE)
    ), by = username]
  } else {
    data.table::data.table(
      username = character(), Connexions = integer(), Activité = integer(),
      Créations = integer(), Complétions = integer(), Verrouillages = integer()
    )
  }

  target_users <- merge(target_users, activity_summary, by = "username", all.x = TRUE)
  for (col in c("Connexions", "Activité", "Créations", "Complétions", "Verrouillages")) {
    target_users[is.na(get(col)), (col) := 0L]
  }
  target_users[, Nom := trimws(paste(firstname %||% "", lastname %||% ""))]
  target_users[!nzchar(Nom), Nom := username]
  target_users[, Role := role_label]
  target_users[is.na(Role) | !nzchar(Role), Role := unique_role_name]
  target_users[is.na(Role) | !nzchar(Role), Role := "Sans rôle"]
  target_users[, Droits := vapply(seq_len(.N), function(i) user_rights_label(.SD[i]), character(1))]
  target_users[, Expiration := data.table::fifelse(is.na(expiration) | !nzchar(expiration), "Non définie", expiration)]
  target_users[, `Autres projets` := vapply(seq_len(.N), function(i) {
    user_other_projects(all_users, target, username[[i]], email[[i]])
  }, character(1))]

  target_users[order(Role, Nom), .(
    Nom,
    Email = email,
    Utilisateur = username,
    PID = pid,
    Rôle = Role,
    DAG = dag_label,
    Droits,
    Expiration,
    Connexions,
    Activité,
    Créations,
    Complétions,
    Verrouillages,
    `Autres projets`
  )]
}

user_activity_timeline <- function(conn, dossier_id) {
  activity <- latest_user_activity_daily_snapshots(conn)
  activity <- activity[activity[["dossier_id"]] == as.integer(dossier_id)]
  if (nrow(activity) == 0) return(activity)
  activity[, .(
    connexions = sum(login_count, na.rm = TRUE),
    activite = sum(activity_count, na.rm = TRUE)
  ), by = .(date = as.Date(activity_date), username)][order(date, username)]
}

user_inclusion_timeline <- function(conn, dossier_id) {
  activity <- latest_user_activity_daily_snapshots(conn)
  activity <- activity[activity[["dossier_id"]] == as.integer(dossier_id)]
  if (nrow(activity) == 0) return(activity)
  out <- activity[, .(
    inclusions = sum(inclusion_count, na.rm = TRUE)
  ), by = .(date = as.Date(activity_date), username)]
  out[inclusions > 0][order(date, username)]
}

list_action_queue <- function(conn, reference_date = Sys.Date(), threshold_days = 30) {
  actions <- data.table::data.table(
    categorie = character(),
    dossier_id = integer(),
    dossier = character(),
    signal = character(),
    echeance = character(),
    severite = character()
  )

  overdue <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT d.id AS dossier_id, d.title AS dossier, t.title, t.due_date, t.status
     FROM roadmap_tasks t
     JOIN dossiers d ON d.id = t.dossier_id
     WHERE t.status IN ('a_faire', 'en_cours', 'en_attente', 'bloque')
       AND t.due_date IS NOT NULL
       AND t.due_date <= ?",
    params = list(as.character(as.Date(reference_date)))
  ))
  if (nrow(overdue) > 0) {
    actions <- rbind(actions, overdue[, .(
      categorie = "Roadmap",
      dossier_id,
      dossier,
      signal = title,
      echeance = due_date,
      severite = data.table::fifelse(status == "bloque", "haute", "moyenne")
    )], fill = TRUE)
  }

  blocked <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT id AS dossier_id, title AS dossier
     FROM dossiers
     WHERE pilotage_status = 'bloque'"
  ))
  if (nrow(blocked) > 0) {
    actions <- rbind(actions, blocked[, .(
      categorie = "Pilotage",
      dossier_id,
      dossier,
      signal = "Dossier bloqué",
      echeance = NA_character_,
      severite = "haute"
    )], fill = TRUE)
  }

  inactive <- inactivity_alerts(conn, reference_date, threshold_days)
  if (nrow(inactive) > 0) {
    actions <- rbind(actions, inactive[, .(
      categorie = "Inclusions",
      dossier_id,
      dossier = title,
      signal = paste0("Aucune inclusion depuis ", days_since_last_inclusion, " jours"),
      echeance = NA_character_,
      severite = "moyenne"
    )], fill = TRUE)
  }

  quality <- latest_quality_snapshots(conn)
  if (nrow(quality) > 0) {
    dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title FROM dossiers"))
    quality <- merge(quality[active_errors > 0], dossiers, by.x = "dossier_id", by.y = "id", all.x = TRUE)
    if (nrow(quality) > 0) {
      actions <- rbind(actions, quality[, .(
      categorie = "Qualité",
      dossier_id,
      dossier = title,
      signal = paste0(active_errors, " anomalie(s) active(s) sur ", rule_count, " règle(s)"),
      echeance = NA_character_,
      severite = data.table::fifelse(active_errors >= 10, "haute", "moyenne")
    )], fill = TRUE)
    }
  }

  users <- latest_user_snapshots(conn)
  if (nrow(users) > 0) {
    dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title FROM dossiers"))
    users <- merge(users, dossiers, by.x = "dossier_id", by.y = "id", all.x = TRUE)

    sensitive <- users[has_sensitive_rights == 1]
    if (nrow(sensitive) > 0) {
      actions <- rbind(actions, sensitive[, .(
        categorie = "Droits",
        dossier_id,
        dossier = title,
        signal = paste0(username, " a des droits sensibles"),
        echeance = NA_character_,
        severite = "haute"
      )], fill = TRUE)
    }

    no_role <- users[permission_type %in% c("none", "direct")]
    if (nrow(no_role) > 0) {
      actions <- rbind(actions, no_role[, .(
        categorie = "Droits",
        dossier_id,
        dossier = title,
        signal = paste0(username, " sans rôle REDCap structuré"),
        echeance = NA_character_,
        severite = "moyenne"
      )], fill = TRUE)
    }

    expired <- users[!is.na(expiration) & nzchar(expiration) & suppressWarnings(as.Date(expiration) < as.Date(reference_date))]
    if (nrow(expired) > 0) {
      actions <- rbind(actions, expired[, .(
        categorie = "Droits",
        dossier_id,
        dossier = title,
        signal = paste0(username, " a un accès expiré"),
        echeance = expiration,
        severite = "haute"
      )], fill = TRUE)
    }
  }

  logs <- latest_log_activity_snapshots(conn)
  if (nrow(logs) > 0) {
    dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title FROM dossiers"))
    logs <- merge(logs, dossiers, by.x = "dossier_id", by.y = "id", all.x = TRUE)
    inactive_logs <- logs[total_events == 0]
    if (nrow(inactive_logs) > 0) {
      actions <- rbind(actions, inactive_logs[, .(
        categorie = "Activité",
        dossier_id,
        dossier = title,
        signal = paste0("Aucune activité REDCap sur ", days, " jours"),
        echeance = NA_character_,
        severite = "moyenne"
      )], fill = TRUE)
    }

    risky_logs <- logs[record_deletes > 0 | exports >= 10]
    if (nrow(risky_logs) > 0) {
      actions <- rbind(actions, risky_logs[, .(
        categorie = "Logs",
        dossier_id,
        dossier = title,
        signal = paste0(record_deletes, " suppression(s), ", exports, " export(s)"),
        echeance = NA_character_,
        severite = data.table::fifelse(record_deletes > 0, "haute", "moyenne")
      )], fill = TRUE)
    }
  }

  forms <- latest_form_snapshots(conn)
  if (nrow(forms) > 0) {
    dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title FROM dossiers"))
    forms <- merge(forms, dossiers, by.x = "dossier_id", by.y = "id", all.x = TRUE)
    weak_forms <- forms[(is.na(records_with_data) | records_with_data == 0) | (!is.na(pct_complete) & pct_complete < 50)]
    if (nrow(weak_forms) > 0) {
      actions <- rbind(actions, weak_forms[, .(
        categorie = "Formulaires",
        dossier_id,
        dossier = title,
        signal = paste0(form_name, " peu ou pas rempli"),
        echeance = NA_character_,
        severite = "basse"
      )], fill = TRUE)
    }
  }

  if (nrow(actions) == 0) return(actions)
  actions[order(match(severite, c("haute", "moyenne", "basse")), categorie, dossier)]
}

dashboard_counts <- function(conn, reference_date = Sys.Date()) {
  users <- latest_user_snapshots(conn)
  records <- latest_record_metric_snapshots(conn)
  data.frame(
    indicateur = c("Dossiers", "Records", "Utilisateurs", "Tâches dues", "Projets inactifs", "Anomalies qualité", "Droits sensibles"),
    valeur = c(
      DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM dossiers")$n[[1]],
      if (nrow(records) == 0) 0 else sum(records$total_records, na.rm = TRUE),
      if (nrow(users) == 0) 0 else data.table::uniqueN(paste(users$redcap_project_id, users$username)),
      DBI::dbGetQuery(
        conn,
        "SELECT COUNT(*) AS n FROM roadmap_tasks
         WHERE status IN ('a_faire', 'en_cours', 'en_attente', 'bloque')
           AND due_date IS NOT NULL AND due_date <= ?",
        params = list(as.character(as.Date(reference_date)))
      )$n[[1]],
      nrow(inactivity_alerts(conn, reference_date, 30)),
      sum(latest_quality_snapshots(conn)$active_errors %||% 0),
      if (nrow(users) == 0) 0 else sum(users$has_sensitive_rights == 1, na.rm = TRUE)
    )
  )
}

latest_metadata_field_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*, p.dossier_id, p.pid
     FROM metadata_field_snapshots s
     JOIN redcap_projects p ON p.id = s.redcap_project_id
     JOIN (
       SELECT redcap_project_id, field_name, MAX(snapshot_date || printf('%010d', id)) AS marker
       FROM metadata_field_snapshots
       GROUP BY redcap_project_id, field_name
     ) latest
       ON latest.redcap_project_id = s.redcap_project_id
      AND latest.field_name = s.field_name
      AND latest.marker = s.snapshot_date || printf('%010d', s.id)"
  ))
}

latest_arm_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*, p.dossier_id, p.pid
     FROM arm_snapshots s
     JOIN redcap_projects p ON p.id = s.redcap_project_id
     JOIN (
       SELECT redcap_project_id, IFNULL(CAST(arm_num AS TEXT), '') AS arm_key,
              MAX(snapshot_date || printf('%010d', id)) AS marker
       FROM arm_snapshots
       GROUP BY redcap_project_id, IFNULL(CAST(arm_num AS TEXT), '')
     ) latest
       ON latest.redcap_project_id = s.redcap_project_id
      AND latest.arm_key = IFNULL(CAST(s.arm_num AS TEXT), '')
      AND latest.marker = s.snapshot_date || printf('%010d', s.id)"
  ))
}

latest_event_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*, p.dossier_id, p.pid
     FROM event_snapshots s
     JOIN redcap_projects p ON p.id = s.redcap_project_id
     JOIN (
       SELECT redcap_project_id, IFNULL(unique_event_name, event_name) AS event_key,
              MAX(snapshot_date || printf('%010d', id)) AS marker
       FROM event_snapshots
       GROUP BY redcap_project_id, IFNULL(unique_event_name, event_name)
     ) latest
       ON latest.redcap_project_id = s.redcap_project_id
      AND latest.event_key = IFNULL(s.unique_event_name, s.event_name)
      AND latest.marker = s.snapshot_date || printf('%010d', s.id)"
  ))
}

dictionary_escape <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&#39;", x, fixed = TRUE)
  x
}

dictionary_decode_entities <- function(x) {
  replacements <- c(
    "&nbsp;" = " ", "&amp;" = "&", "&lt;" = "<", "&gt;" = ">",
    "&quot;" = "\"", "&#39;" = "'", "&apos;" = "'",
    "&eacute;" = "é", "&egrave;" = "è", "&ecirc;" = "ê", "&agrave;" = "à",
    "&ccedil;" = "ç", "&ugrave;" = "ù", "&ocirc;" = "ô", "&icirc;" = "î"
  )
  for (pattern in names(replacements)) x <- gsub(pattern, replacements[[pattern]], x, fixed = TRUE)
  x
}

dictionary_plain_text <- function(x, keep_breaks = FALSE) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("(?i)<\\s*br\\s*/?\\s*>", "\n", x, perl = TRUE)
  x <- gsub("(?i)</\\s*(p|div|li|tr|h[1-6])\\s*>", "\n", x, perl = TRUE)
  x <- gsub("<[^>]+>", " ", x, perl = TRUE)
  x <- dictionary_decode_entities(x)
  if (keep_breaks) {
    vapply(strsplit(x, "\n", fixed = TRUE), function(lines) {
      lines <- trimws(gsub("[ \t\r]+", " ", lines))
      paste(lines[nzchar(lines)], collapse = "\n")
    }, character(1))
  } else {
    trimws(gsub("\\s+", " ", x))
  }
}

dictionary_truncate <- function(x, max_chars = 180) {
  x <- as.character(x)
  too_long <- nchar(x) > max_chars
  x[too_long] <- paste0(substr(x[too_long], 1, max_chars - 1), "…")
  x
}

dictionary_badge <- function(text, class = "dict-flag") {
  text <- trimws(as.character(text %||% ""))
  if (!nzchar(text)) return("")
  paste0("<span class=\"dict-badge ", class, "\">", dictionary_escape(text), "</span>")
}

dictionary_truthy <- function(x) {
  isTRUE(truthy_int(x) == 1L)
}

dictionary_label_html <- function(label, fallback) {
  text <- dictionary_plain_text(label, keep_breaks = TRUE)
  fallback <- as.character(fallback %||% "")
  text[!nzchar(text)] <- fallback[!nzchar(text)]
  text <- dictionary_escape(text)
  text <- gsub("\n", "<br>", text, fixed = TRUE)
  paste0("<div class=\"dict-label-text\">", text, "</div>")
}

dictionary_variable_html <- function(field_name) {
  paste0("<code class=\"dict-variable\">", dictionary_escape(field_name), "</code>")
}

dictionary_choice_table <- function(choices) {
  choices <- trimws(as.character(choices %||% ""))
  if (!nzchar(choices)) return(data.table::data.table(code = character(), label = character()))
  parts <- trimws(unlist(strsplit(choices, "\\s*\\|\\s*", perl = TRUE)))
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0) return(data.table::data.table(code = character(), label = character()))
  data.table::rbindlist(lapply(parts, function(part) {
    if (grepl(",", part, fixed = TRUE)) {
      code <- trimws(sub(",.*$", "", part))
      label <- trimws(sub("^[^,]*,\\s*", "", part))
    } else {
      code <- trimws(part)
      label <- ""
    }
    data.table::data.table(code = code, label = dictionary_plain_text(label))
  }), fill = TRUE)
}

dictionary_choice_mapping_table <- function(choices, field_type) {
  field_type <- tolower(trimws(as.character(field_type %||% "")))
  if (!field_type %in% c("radio", "dropdown", "checkbox", "yesno", "truefalse")) {
    return(data.table::data.table(code = character(), label = character()))
  }
  out <- dictionary_choice_table(choices)
  if (nrow(out) == 0 && field_type %in% c("yesno", "truefalse")) {
    out <- data.table::data.table(
      code = c("0", "1"),
      label = if (field_type == "truefalse") c("Faux", "Vrai") else c("Non", "Oui")
    )
  }
  out
}

dictionary_choices_html <- function(choices, field_type) {
  choices <- as.character(choices %||% "")
  field_type <- tolower(as.character(field_type %||% ""))
  if (field_type == "calc" && nzchar(trimws(choices))) {
    return(paste0(
      "<div class=\"dict-formula\"><span>Formule</span><code>",
      dictionary_escape(dictionary_truncate(dictionary_plain_text(choices), 260)),
      "</code></div>"
    ))
  }
  table <- dictionary_choice_table(choices)
  if (nrow(table) == 0) return("<span class=\"dict-empty\">-</span>")
  paste0(
    "<div class=\"dict-choices\">",
    paste(vapply(seq_len(nrow(table)), function(i) {
      paste0(
        "<span class=\"dict-choice\"><code>",
        dictionary_escape(table$code[[i]]),
        "</code><span>",
        dictionary_escape(dictionary_truncate(table$label[[i]], 120)),
        "</span></span>"
      )
    }, character(1)), collapse = ""),
    "</div>"
  )
}

dictionary_field_profile_one <- function(row) {
  field_name <- tolower(trimws(as.character(row$field_name %||% "")))
  field_type <- tolower(trimws(as.character(row$field_type %||% "")))
  validation <- tolower(trimws(as.character(row$validation_type %||% "")))
  annotation <- as.character(row$field_annotation %||% "")
  has_calctext <- grepl("@CALCTEXT\\s*\\(", annotation, ignore.case = TRUE)

  if (field_name %in% c("record_id", "record")) {
    return(c(nature = "Identifiant", analyse = "character", class = "dict-type-identifier"))
  }
  if (field_type == "calc") return(c(nature = "Calculé", analyse = "numeric", class = "dict-type-calc"))
  if (has_calctext && grepl("date", field_name, ignore.case = TRUE)) {
    return(c(nature = "Date calculée", analyse = "Date", class = "dict-type-date"))
  }
  if (has_calctext) return(c(nature = "Texte calculé", analyse = "character", class = "dict-type-calc"))
  if (field_type == "file") return(c(nature = "Fichier", analyse = "file", class = "dict-type-file"))
  if (field_type %in% c("notes", "textarea")) return(c(nature = "Texte long", analyse = "character", class = "dict-type-notes"))
  if (field_type == "descriptive") return(c(nature = "Descriptif", analyse = "none", class = "dict-type-descriptive"))
  if (field_type == "slider") return(c(nature = "Curseur", analyse = "integer", class = "dict-type-number"))
  if (field_type == "checkbox") return(c(nature = "Cases à cocher", analyse = "logical", class = "dict-type-checkbox"))
  if (field_type == "dropdown") return(c(nature = "Liste déroulante", analyse = "factor", class = "dict-type-choice"))
  if (field_type == "radio") return(c(nature = "Choix unique", analyse = "factor", class = "dict-type-choice"))
  if (field_type %in% c("yesno", "truefalse")) return(c(nature = "Booléen", analyse = "logical", class = "dict-type-bool"))

  if (field_type == "text") {
    if (grepl("^datetime", validation)) return(c(nature = "Date-heure", analyse = "POSIXct", class = "dict-type-date"))
    if (grepl("^date_", validation)) return(c(nature = "Date", analyse = "Date", class = "dict-type-date"))
    if (grepl("time", validation)) return(c(nature = "Heure", analyse = "character", class = "dict-type-date"))
    if (grepl("integer", validation)) return(c(nature = "Entier", analyse = "integer", class = "dict-type-number"))
    if (grepl("number|float|numeric", validation)) return(c(nature = "Numérique", analyse = "numeric", class = "dict-type-number"))
    if (grepl("email", validation)) return(c(nature = "E-mail", analyse = "character", class = "dict-type-text"))
    if (grepl("phone|tel", validation)) return(c(nature = "Téléphone", analyse = "character", class = "dict-type-text"))
    return(c(nature = "Texte", analyse = "character", class = "dict-type-text"))
  }

  c(nature = if (nzchar(field_type)) field_type else "Non qualifié", analyse = "character", class = "dict-type-other")
}

dictionary_constraints_html <- function(row) {
  parts <- character()
  if (dictionary_truthy(row$required_field %||% 0L)) parts <- c(parts, dictionary_badge("obligatoire", "dict-flag-required"))
  if (dictionary_truthy(row$identifier %||% 0L)) parts <- c(parts, dictionary_badge("identifiant REDCap", "dict-flag-sensitive"))
  validation <- trimws(as.character(row$validation_type %||% ""))
  if (nzchar(validation)) parts <- c(parts, dictionary_badge(paste0("validation: ", validation), "dict-flag-validation"))
  min_value <- trimws(as.character(row$validation_min %||% ""))
  max_value <- trimws(as.character(row$validation_max %||% ""))
  if (nzchar(min_value) || nzchar(max_value)) {
    range_label <- paste(trimws(c(if (nzchar(min_value)) paste0("min ", min_value), if (nzchar(max_value)) paste0("max ", max_value))), collapse = " · ")
    parts <- c(parts, dictionary_badge(range_label, "dict-flag-validation"))
  }
  branching <- dictionary_plain_text(row$branching_logic %||% "")
  if (nzchar(branching)) parts <- c(parts, dictionary_badge("branching logic", "dict-flag-logic"))
  annotation <- dictionary_plain_text(row$field_annotation %||% "")
  if (nzchar(annotation)) parts <- c(parts, dictionary_badge(dictionary_truncate(annotation, 80), "dict-flag-annotation"))
  section <- dictionary_plain_text(row$section_header %||% "")
  if (nzchar(section)) parts <- c(parts, dictionary_badge(paste0("section: ", dictionary_truncate(section, 60)), "dict-flag-section"))
  matrix <- trimws(as.character(row$matrix_group_name %||% ""))
  if (nzchar(matrix)) parts <- c(parts, dictionary_badge(paste0("matrix: ", matrix), "dict-flag-section"))
  note <- dictionary_plain_text(row$field_note %||% "")
  if (nzchar(note)) {
    parts <- c(parts, paste0("<div class=\"dict-note\">", dictionary_escape(dictionary_truncate(note, 140)), "</div>"))
  }
  if (length(parts) == 0) return("<span class=\"dict-empty\">-</span>")
  paste0("<div class=\"dict-constraints\">", paste(parts, collapse = ""), "</div>")
}

dictionary_redcap_html <- function(field_type, validation_type) {
  validation_type <- trimws(as.character(validation_type %||% ""))
  paste0(
    "<div class=\"dict-redcap\"><code>", dictionary_escape(field_type), "</code>",
    if (nzchar(validation_type)) paste0("<span>", dictionary_escape(validation_type), "</span>") else "",
    "</div>"
  )
}

dossier_dictionary_cards <- function(conn, dossier_id) {
  target <- as.integer(dossier_id)
  fields <- latest_metadata_field_snapshots(conn)
  fields <- fields[fields[["dossier_id"]] == target]
  arms <- latest_arm_snapshots(conn)
  arms <- arms[arms[["dossier_id"]] == target]
  events <- latest_event_snapshots(conn)
  events <- events[events[["dossier_id"]] == target]

  if (nrow(fields) > 0) {
    fields[, has_validation := !is.na(validation_type) & nzchar(trimws(validation_type))]
    fields[, has_branching := !is.na(branching_logic) & nzchar(trimws(branching_logic))]
  }

  data.frame(
    label = c("Champs", "Formulaires", "Obligatoires", "Identifiants", "Validations", "Branching logic", "Événements", "Bras"),
    value = c(
      if (nrow(fields) == 0) "0" else format(data.table::uniqueN(fields$field_name), big.mark = " ", scientific = FALSE),
      if (nrow(fields) == 0) "0" else format(data.table::uniqueN(fields$form_name), big.mark = " ", scientific = FALSE),
      if (nrow(fields) == 0) "0" else format(sum(vapply(fields$required_field, dictionary_truthy, logical(1))), big.mark = " ", scientific = FALSE),
      if (nrow(fields) == 0) "0" else format(sum(vapply(fields$identifier, dictionary_truthy, logical(1))), big.mark = " ", scientific = FALSE),
      if (nrow(fields) == 0) "0" else format(sum(fields$has_validation, na.rm = TRUE), big.mark = " ", scientific = FALSE),
      if (nrow(fields) == 0) "0" else format(sum(fields$has_branching, na.rm = TRUE), big.mark = " ", scientific = FALSE),
      if (nrow(events) == 0) "0" else format(data.table::uniqueN(events$unique_event_name), big.mark = " ", scientific = FALSE),
      if (nrow(arms) == 0) "0" else format(data.table::uniqueN(arms$arm_num), big.mark = " ", scientific = FALSE)
    ),
    detail = c(
      "dictionnaire REDCap",
      "form_name distincts",
      "required_field",
      "identifier",
      "validation REDCap",
      "logiques non vides",
      "unique_event_name",
      "arm_num"
    ),
    stringsAsFactors = FALSE
  )
}

dictionary_prepare_fields <- function(conn, dossier_id) {
  fields <- latest_metadata_field_snapshots(conn)
  fields <- fields[fields[["dossier_id"]] == as.integer(dossier_id)]
  if (nrow(fields) == 0) return(fields)

  optional_cols <- c(
    "field_note", "field_annotation", "section_header", "validation_min",
    "validation_max", "matrix_group_name", "question_number"
  )
  for (col in optional_cols) {
    if (!col %in% names(fields)) fields[, (col) := NA_character_]
  }

  profiles <- t(vapply(seq_len(nrow(fields)), function(i) dictionary_field_profile_one(fields[i]), character(3)))
  fields[, nature := profiles[, "nature"]]
  fields[, analysis_type := profiles[, "analyse"]]
  fields[, class_name := profiles[, "class"]]
  fields[]
}

dossier_data_dictionary <- function(conn, dossier_id) {
  fields <- dictionary_prepare_fields(conn, dossier_id)
  if (nrow(fields) == 0) return(fields)

  fields[, nature_html := paste0(
    "<span class=\"dict-nature ", class_name, "\">",
    dictionary_escape(nature),
    "</span>"
  )]
  fields[, variable_html := dictionary_variable_html(field_name)]
  fields[, label_html := dictionary_label_html(field_label, field_name)]
  fields[, choices_html := mapply(dictionary_choices_html, choices, field_type, USE.NAMES = FALSE)]
  fields[, constraints_html := vapply(seq_len(.N), function(i) dictionary_constraints_html(.SD[i]), character(1))]
  fields[, redcap_html := mapply(dictionary_redcap_html, field_type, validation_type, USE.NAMES = FALSE)]

  fields[order(pid, form_name, id), .(
    PID = pid,
    Formulaire = form_name,
    Variable = variable_html,
    Nature = nature_html,
    `Type analyse` = analysis_type,
    Libellé = label_html,
    Modalités = choices_html,
    Contraintes = constraints_html,
    REDCap = redcap_html,
    Classe = class_name
  )]
}

dossier_data_dictionary_export <- function(conn, dossier_id) {
  fields <- dictionary_prepare_fields(conn, dossier_id)
  if (nrow(fields) == 0) return(fields)

  fields[, label_clean := dictionary_plain_text(field_label, keep_breaks = FALSE)]
  fields[!nzchar(label_clean), label_clean := field_name]
  fields[, note_clean := dictionary_plain_text(field_note, keep_breaks = FALSE)]
  fields[, annotation_clean := dictionary_plain_text(field_annotation, keep_breaks = FALSE)]
  fields[, section_clean := dictionary_plain_text(section_header, keep_breaks = FALSE)]
  fields[, branching_clean := dictionary_plain_text(branching_logic, keep_breaks = FALSE)]
  fields[, formule := data.table::fifelse(
    tolower(field_type) == "calc",
    dictionary_plain_text(choices, keep_breaks = FALSE),
    ""
  )]
  fields[, nombre_modalites := vapply(seq_len(.N), function(i) {
    nrow(dictionary_choice_mapping_table(choices[[i]], field_type[[i]]))
  }, integer(1))]

  fields[order(pid, form_name, id), .(
    pid,
    formulaire = form_name,
    variable = field_name,
    label = label_clean,
    nature,
    type_analyse = analysis_type,
    type_redcap = field_type,
    validation = validation_type,
    validation_min,
    validation_max,
    obligatoire = vapply(required_field, dictionary_truthy, logical(1)),
    identifiant = vapply(identifier, dictionary_truthy, logical(1)),
    section = section_clean,
    note = note_clean,
    annotation = annotation_clean,
    branching_logic = branching_clean,
    formule,
    nombre_modalites,
    matrix_group_name,
    question_number
  )]
}

dossier_choice_mapping_export <- function(conn, dossier_id) {
  empty <- data.table::data.table(
    pid = character(),
    formulaire = character(),
    variable = character(),
    colonne_export = character(),
    nature = character(),
    type_analyse = character(),
    type_redcap = character(),
    code = character(),
    libelle = character()
  )
  fields <- dictionary_prepare_fields(conn, dossier_id)
  if (nrow(fields) == 0) return(empty)

  rows <- lapply(seq_len(nrow(fields)), function(i) {
    mapping <- dictionary_choice_mapping_table(fields$choices[[i]], fields$field_type[[i]])
    if (nrow(mapping) == 0) return(NULL)
    field_type <- tolower(as.character(fields$field_type[[i]] %||% ""))
    data.table::data.table(
      pid = fields$pid[[i]],
      formulaire = fields$form_name[[i]],
      variable = fields$field_name[[i]],
      colonne_export = if (field_type == "checkbox") paste0(fields$field_name[[i]], "___", mapping$code) else fields$field_name[[i]],
      nature = fields$nature[[i]],
      type_analyse = fields$analysis_type[[i]],
      type_redcap = fields$field_type[[i]],
      code = mapping$code,
      libelle = mapping$label
    )
  })

  out <- data.table::rbindlist(rows, fill = TRUE)
  if (nrow(out) == 0) return(empty)
  out[order(pid, formulaire, variable, code)]
}

write_dictionary_export_zip <- function(conn, dossier_id, file) {
  tmpdir <- tempfile("redcap_dictionary_export_")
  dir.create(tmpdir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmpdir, recursive = TRUE, force = TRUE), add = TRUE)

  dictionary_file <- file.path(tmpdir, "dictionnaire.csv")
  mapping_file <- file.path(tmpdir, "mapping_choix.csv")

  utils::write.csv(
    dossier_data_dictionary_export(conn, dossier_id),
    dictionary_file,
    row.names = FALSE,
    na = "",
    fileEncoding = "UTF-8"
  )
  utils::write.csv(
    dossier_choice_mapping_export(conn, dossier_id),
    mapping_file,
    row.names = FALSE,
    na = "",
    fileEncoding = "UTF-8"
  )

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(tmpdir)
  if (file.exists(file)) unlink(file, force = TRUE)
  utils::zip(zipfile = file, files = c("dictionnaire.csv", "mapping_choix.csv"))
  if (!file.exists(file)) stop("La création de l'export ZIP a échoué.", call. = FALSE)
  invisible(file)
}

record_export_filter_values <- function(x) {
  if (is.null(x) || length(x) == 0) return(character())
  values <- unique(trimws(as.character(x)))
  values[!is.na(values) & nzchar(values)]
}

record_export_project_row <- function(conn, redcap_project_id) {
  project <- DBI::dbGetQuery(
    conn,
    "SELECT id, dossier_id, pid
     FROM redcap_projects
     WHERE id = ?",
    params = list(as.integer(redcap_project_id))
  )
  if (nrow(project) != 1) stop("Projet REDCap introuvable.", call. = FALSE)
  project
}

record_export_events_from_filters <- function(conn, redcap_project_id, arms = NULL, events = NULL) {
  arms <- record_export_filter_values(arms)
  events <- record_export_filter_values(events)
  if (length(arms) == 0) return(events)

  event_table <- latest_event_snapshots(conn)
  event_table <- event_table[event_table[["redcap_project_id"]] == as.integer(redcap_project_id)]
  if (nrow(event_table) == 0) {
    stop("Aucun événement synchronisé pour filtrer les bras sélectionnés.", call. = FALSE)
  }

  event_table[, arm_key := as.character(arm_num)]
  event_table[, event_key := as.character(unique_event_name)]
  event_table[is.na(event_key) | !nzchar(event_key), event_key := as.character(event_name)]
  arm_events <- unique(trimws(event_table[arm_key %in% arms]$event_key))
  arm_events <- arm_events[!is.na(arm_events) & nzchar(arm_events)]
  if (length(arm_events) == 0) {
    stop("Aucun événement ne correspond aux bras sélectionnés.", call. = FALSE)
  }

  if (length(events) > 0) {
    events <- intersect(events, arm_events)
    if (length(events) == 0) {
      stop("Aucun événement ne correspond à la combinaison bras et événements.", call. = FALSE)
    }
  } else {
    events <- arm_events
  }
  events
}

record_export_dictionary_subset <- function(conn, redcap_project_id, forms = NULL) {
  project <- record_export_project_row(conn, redcap_project_id)
  forms <- record_export_filter_values(forms)

  dictionary <- dossier_data_dictionary_export(conn, project$dossier_id[[1]])
  if (nrow(dictionary) > 0 && all(c("pid", "formulaire") %in% names(dictionary))) {
    dictionary <- dictionary[pid == project$pid[[1]]]
    if (length(forms) > 0) dictionary <- dictionary[formulaire %in% forms]
  }

  mapping <- dossier_choice_mapping_export(conn, project$dossier_id[[1]])
  if (nrow(mapping) > 0 && all(c("pid", "formulaire") %in% names(mapping))) {
    mapping <- mapping[pid == project$pid[[1]]]
    if (length(forms) > 0) mapping <- mapping[formulaire %in% forms]
  }

  list(dictionary = dictionary, mapping = mapping)
}

write_records_export_zip <- function(conn, redcap_project_id, file, arms = NULL,
                                     events = NULL, forms = NULL,
                                     filter_logic = NULL,
                                     service = "redcap-dashboard",
                                     token_provider = get_redcap_token,
                                     transport = NULL) {
  forms <- record_export_filter_values(forms)
  export_events <- record_export_events_from_filters(conn, redcap_project_id, arms, events)
  filter_logic <- trimws(as.character(filter_logic %||% ""))
  if (!nzchar(filter_logic)) filter_logic <- NULL

  credentials <- redcap_project_credentials(conn, redcap_project_id, service, token_provider)
  result <- redcap_export_records(
    credentials$endpoint,
    credentials$token,
    forms = if (length(forms) == 0) NULL else forms,
    events = if (length(export_events) == 0) NULL else export_events,
    filter_logic = filter_logic,
    transport = transport
  )
  if (!isTRUE(result$ok)) {
    stop("Export des enregistrements échoué: ", result$error %||% "réponse API invalide", call. = FALSE)
  }

  tmpdir <- tempfile("redcap_records_export_")
  dir.create(tmpdir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmpdir, recursive = TRUE, force = TRUE), add = TRUE)

  records_file <- file.path(tmpdir, "enregistrements.csv")
  dictionary_file <- file.path(tmpdir, "dictionnaire.csv")
  mapping_file <- file.path(tmpdir, "mapping_choix.csv")
  dictionary <- record_export_dictionary_subset(conn, redcap_project_id, forms)

  utils::write.csv(
    data.table::as.data.table(result$data %||% data.table::data.table()),
    records_file,
    row.names = FALSE,
    na = "",
    fileEncoding = "UTF-8"
  )
  utils::write.csv(
    dictionary$dictionary,
    dictionary_file,
    row.names = FALSE,
    na = "",
    fileEncoding = "UTF-8"
  )
  utils::write.csv(
    dictionary$mapping,
    mapping_file,
    row.names = FALSE,
    na = "",
    fileEncoding = "UTF-8"
  )

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(tmpdir)
  if (file.exists(file)) unlink(file, force = TRUE)
  utils::zip(zipfile = file, files = c("enregistrements.csv", "dictionnaire.csv", "mapping_choix.csv"))
  if (!file.exists(file)) stop("La création de l'export ZIP a échoué.", call. = FALSE)
  invisible(file)
}

dossier_event_dictionary <- function(conn, dossier_id) {
  events <- latest_event_snapshots(conn)
  events <- events[events[["dossier_id"]] == as.integer(dossier_id)]
  if (nrow(events) == 0) return(events)
  events[, arm_display := arm_name]
  events[is.na(arm_display) | !nzchar(arm_display), arm_display := as.character(arm_num)]
  events[is.na(custom_event_label) | !nzchar(custom_event_label), custom_event_label := ""]
  events[order(pid, arm_num, unique_event_name), .(
    PID = pid,
    `Bras n` = arm_num,
    Bras = arm_display,
    Événement = event_name,
    `Nom unique` = unique_event_name,
    `Libellé personnalisé` = custom_event_label
  )]
}

dossier_arm_dictionary <- function(conn, dossier_id) {
  arms <- latest_arm_snapshots(conn)
  arms <- arms[arms[["dossier_id"]] == as.integer(dossier_id)]
  if (nrow(arms) == 0) return(arms)
  arms[order(pid, arm_num), .(
    PID = pid,
    `Bras n` = arm_num,
    Bras = arm_name
  )]
}

latest_role_snapshots <- function(conn) {
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT s.*, p.dossier_id, p.pid
     FROM role_snapshots s
     JOIN redcap_projects p ON p.id = s.redcap_project_id
     JOIN (
       SELECT redcap_project_id, unique_role_name, MAX(snapshot_date || printf('%010d', id)) AS marker
       FROM role_snapshots
       GROUP BY redcap_project_id, unique_role_name
     ) latest
       ON latest.redcap_project_id = s.redcap_project_id
      AND latest.unique_role_name = s.unique_role_name
      AND latest.marker = s.snapshot_date || printf('%010d', s.id)"
  ))
}

metric_empty <- function() {
  data.table::data.table(
    axe = character(),
    indicateur = character(),
    valeur = character(),
    detail = character(),
    severite = character()
  )
}

signal_empty <- function() {
  data.table::data.table(
    categorie = character(),
    dossier_id = integer(),
    dossier = character(),
    pid = character(),
    signal = character(),
    detail = character(),
    severite = character()
  )
}

severity_rank <- function(x) {
  match(x, c("haute", "moyenne", "basse"))
}

metadata_project_profile <- function(conn) {
  fields <- latest_metadata_field_snapshots(conn)
  if (nrow(fields) == 0) {
    return(data.table::data.table())
  }

  for (col in c("field_name", "field_label", "field_type", "validation_type", "branching_logic")) {
    if (!col %in% names(fields)) fields[, (col) := NA_character_]
  }
  text_ref <- paste(fields$field_name %||% "", fields$field_label %||% "")
  fields[, has_validation := !is.na(validation_type) & nzchar(trimws(validation_type))]
  fields[, has_branching := !is.na(branching_logic) & nzchar(trimws(branching_logic))]
  fields[, probable_validation_missing := field_type == "text" & !has_validation & grepl(
    "date|age|âge|mail|email|num|nombre|score|poids|taille|heure|time|tel",
    text_ref,
    ignore.case = TRUE
  )]
  fields[, free_text_risk := field_type %in% c("notes", "textarea") |
    (field_type == "text" & probable_validation_missing == FALSE & identifier != 1)]
  fields[, branching_chars := data.table::fifelse(has_branching, nchar(branching_logic), 0L)]

  fields[, .(
    champs = data.table::uniqueN(field_name),
    obligatoires = sum(required_field == 1, na.rm = TRUE),
    identifiants = sum(identifier == 1, na.rm = TRUE),
    fichiers = sum(is_file == 1, na.rm = TRUE),
    calcules = sum(is_calc == 1, na.rm = TRUE),
    validations = sum(has_validation, na.rm = TRUE),
    validations_probables_manquantes = sum(probable_validation_missing, na.rm = TRUE),
    textes_libres_risque = sum(free_text_risk, na.rm = TRUE),
    branchements = sum(has_branching, na.rm = TRUE),
    complexite_branching = sum(branching_chars, na.rm = TRUE)
  ), by = .(redcap_project_id, dossier_id, pid, snapshot_date)]
}

structure_drift_profile <- function(conn) {
  projects <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT p.id AS redcap_project_id, p.dossier_id, d.title AS dossier, p.pid
     FROM redcap_projects p
     JOIN dossiers d ON d.id = p.dossier_id"
  ))
  if (nrow(projects) == 0) return(data.table::data.table())

  meta <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT redcap_project_id, snapshot_date, field_name, identifier, is_file, is_calc
     FROM metadata_field_snapshots"
  ))
  meta_profile <- if (nrow(meta) > 0) {
    meta[, .(
      champs = data.table::uniqueN(field_name),
      identifiants = sum(identifier == 1, na.rm = TRUE),
      fichiers = sum(is_file == 1, na.rm = TRUE),
      calcules = sum(is_calc == 1, na.rm = TRUE)
    ), by = .(redcap_project_id, snapshot_date)]
  } else {
    data.table::data.table(redcap_project_id = integer(), snapshot_date = character())
  }

  roles <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT redcap_project_id, snapshot_date, unique_role_name
     FROM role_snapshots"
  ))
  role_profile <- if (nrow(roles) > 0) {
    roles[, .(roles = data.table::uniqueN(unique_role_name)), by = .(redcap_project_id, snapshot_date)]
  } else {
    data.table::data.table(redcap_project_id = integer(), snapshot_date = character(), roles = integer())
  }

  info <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT redcap_project_id, snapshot_date, instrument_count, event_count, arm_count, dag_count
     FROM project_info_snapshots"
  ))
  info_profile <- if (nrow(info) > 0) {
    info[, .(
      instruments = max(instrument_count, na.rm = TRUE),
      events = max(event_count, na.rm = TRUE),
      arms = max(arm_count, na.rm = TRUE),
      dags = max(dag_count, na.rm = TRUE)
    ), by = .(redcap_project_id, snapshot_date)]
  } else {
    data.table::data.table(redcap_project_id = integer(), snapshot_date = character())
  }

  combined <- Reduce(function(x, y) merge(x, y, by = c("redcap_project_id", "snapshot_date"), all = TRUE),
                     list(meta_profile, role_profile, info_profile))
  if (nrow(combined) == 0) return(data.table::data.table())
  combined <- merge(combined, projects, by = "redcap_project_id", all.x = TRUE)
  numeric_cols <- setdiff(names(combined), c("redcap_project_id", "snapshot_date", "dossier_id", "dossier", "pid"))
  for (col in numeric_cols) combined[is.na(get(col)), (col) := 0L]
  combined[, snapshot_date_sort := as.Date(snapshot_date)]
  data.table::setorder(combined, redcap_project_id, snapshot_date_sort, snapshot_date)

  latest <- combined[, .SD[.N], by = redcap_project_id]
  previous <- combined[, if (.N >= 2) .SD[.N - 1] else .SD[0], by = redcap_project_id]
  if (nrow(previous) == 0) {
    latest[, `:=`(
      champs_delta = 0L,
      identifiants_delta = 0L,
      fichiers_delta = 0L,
      roles_delta = 0L,
      instruments_delta = 0L,
      events_delta = 0L,
      dags_delta = 0L,
      drift_total = 0L
    )]
    return(latest[])
  }

  previous <- previous[, .(
    redcap_project_id,
    champs_prev = champs,
    identifiants_prev = identifiants,
    fichiers_prev = fichiers,
    roles_prev = roles,
    instruments_prev = instruments,
    events_prev = events,
    dags_prev = dags
  )]
  out <- merge(latest, previous, by = "redcap_project_id", all.x = TRUE)
  for (col in names(out)) if (grepl("_prev$", col)) out[is.na(get(col)), (col) := get(sub("_prev$", "", col))]
  out[, `:=`(
    champs_delta = champs - champs_prev,
    identifiants_delta = identifiants - identifiants_prev,
    fichiers_delta = fichiers - fichiers_prev,
    roles_delta = roles - roles_prev,
    instruments_delta = instruments - instruments_prev,
    events_delta = events - events_prev,
    dags_delta = dags - dags_prev
  )]
  out[, drift_total := abs(champs_delta) + abs(identifiants_delta) + abs(fichiers_delta) +
    abs(roles_delta) + abs(instruments_delta) + abs(events_delta) + abs(dags_delta)]
  out[]
}

structure_change_signals <- function(conn) {
  drift <- structure_drift_profile(conn)
  if (nrow(drift) == 0) return(signal_empty())
  drift <- drift[drift_total > 0]
  if (nrow(drift) == 0) return(signal_empty())
  drift[, .(
    categorie = "Structure",
    dossier_id,
    dossier,
    pid,
    signal = "Dérive récente de structure",
    detail = paste0(
      "Champs ", sprintf("%+d", champs_delta),
      ", identifiants ", sprintf("%+d", identifiants_delta),
      ", fichiers ", sprintf("%+d", fichiers_delta),
      ", rôles ", sprintf("%+d", roles_delta),
      ", événements ", sprintf("%+d", events_delta)
    ),
    severite = data.table::fifelse(abs(identifiants_delta) + abs(fichiers_delta) + abs(roles_delta) > 0, "haute", "moyenne")
  )]
}

operational_signals <- function(conn, reference_date = Sys.Date(),
                                sync_stale_days = 7, inactivity_days = 30,
                                export_threshold = 10) {
  reference_date <- as.Date(reference_date)
  actions <- signal_empty()
  add <- function(data) {
    if (!is.null(data) && nrow(data) > 0) {
      actions <<- rbind(actions, data, fill = TRUE)
    }
  }

  overdue <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT d.id AS dossier_id, d.title AS dossier, t.title, t.due_date, t.status
     FROM roadmap_tasks t
     JOIN dossiers d ON d.id = t.dossier_id
     WHERE t.status IN ('a_faire', 'en_cours', 'en_attente', 'bloque')
       AND t.due_date IS NOT NULL
       AND t.due_date <= ?",
    params = list(as.character(reference_date))
  ))
  add(overdue[, .(
    categorie = "Pilotage",
    dossier_id,
    dossier,
    pid = NA_character_,
    signal = "Tâche roadmap due ou dépassée",
    detail = paste0(title, " | échéance ", due_date),
    severite = data.table::fifelse(status == "bloque", "haute", "moyenne")
  )])

  blocked <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT id AS dossier_id, title AS dossier
     FROM dossiers
     WHERE pilotage_status = 'bloque'"
  ))
  add(blocked[, .(
    categorie = "Pilotage",
    dossier_id,
    dossier,
    pid = NA_character_,
    signal = "Dossier bloqué",
    detail = "État de pilotage bloqué",
    severite = "haute"
  )])

  cadrage <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT id AS dossier_id, title AS dossier, personal_data, consent_level,
            risk_level, mr_cnil, requires_cpp, requires_ansm
     FROM dossiers"
  ))
  cadrage <- cadrage[
    risk_level == "a_qualifier" |
      mr_cnil == "a_qualifier" |
      (personal_data == 1 & consent_level == "a_preciser")
  ]
  add(cadrage[, .(
    categorie = "Conformité",
    dossier_id,
    dossier,
    pid = NA_character_,
    signal = "Cadrage réglementaire incomplet",
    detail = paste0("Risque: ", risk_level, " | MR-CNIL: ", mr_cnil, " | Consentement: ", consent_level),
    severite = data.table::fifelse(requires_cpp == 1 | requires_ansm == 1, "haute", "moyenne")
  )])

  pid_source <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT d.id AS dossier_id, d.title AS dossier,
            SUM(CASE WHEN p.is_inclusion_source = 1 THEN 1 ELSE 0 END) AS source_count,
            COUNT(p.id) AS pid_count
     FROM dossiers d
     LEFT JOIN redcap_projects p ON p.dossier_id = d.id
     GROUP BY d.id, d.title"
  ))
  pid_source <- pid_source[pid_count == 0 | source_count == 0]
  add(pid_source[, .(
    categorie = "Inclusions",
    dossier_id,
    dossier,
    pid = NA_character_,
    signal = "PID source manquant",
    detail = data.table::fifelse(pid_count == 0, "Aucun PID rattaché", "Aucun PID source défini"),
    severite = "moyenne"
  )])

  projects <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT p.id AS redcap_project_id, p.dossier_id, d.title AS dossier,
            p.pid, p.phase, p.last_sync_at
     FROM redcap_projects p
     JOIN dossiers d ON d.id = p.dossier_id"
  ))
  if (nrow(projects) > 0) {
    projects[, last_sync_date := suppressWarnings(as.Date(substr(last_sync_at, 1, 10)))]
    stale <- projects[is.na(last_sync_date) | last_sync_date < reference_date - sync_stale_days]
    add(stale[, .(
      categorie = "Synchronisation",
      dossier_id,
      dossier,
      pid,
      signal = data.table::fifelse(is.na(last_sync_date), "PID non synchronisé", "Synchronisation trop ancienne"),
      detail = data.table::fifelse(
        is.na(last_sync_date),
        "Aucune synchronisation connue",
        paste0("Dernière synchro: ", last_sync_date)
      ),
      severite = data.table::fifelse(is.na(last_sync_date), "haute", "moyenne")
    )])
  }

  caps <- latest_api_capability_snapshots(conn)
  if (nrow(caps) > 0) {
    bad_caps <- caps[status != "ok"]
    add(bad_caps[, .(
      categorie = "Synchronisation",
      dossier_id,
      dossier = NA_character_,
      pid,
      signal = paste0("Endpoint API ", status),
      detail = paste0(endpoint_name, data.table::fifelse(is.na(http_status), "", paste0(" | HTTP ", http_status))),
      severite = data.table::fifelse(endpoint_name %in% c("metadata", "records", "users", "roles", "logs"), "haute", "moyenne")
    )])
  }

  inactive <- inactivity_alerts(conn, reference_date, inactivity_days)
  if (nrow(inactive) > 0) {
    add(inactive[, .(
      categorie = "Inclusions",
      dossier_id,
      dossier = title,
      pid = NA_character_,
      signal = "Aucune inclusion récente",
      detail = paste0(days_since_last_inclusion, " jours depuis la dernière inclusion"),
      severite = "moyenne"
    )])
  }

  quality <- latest_quality_snapshots(conn)
  if (nrow(quality) > 0) {
    dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title FROM dossiers"))
    quality <- merge(quality[active_errors > 0 | new_errors > 0], dossiers, by.x = "dossier_id", by.y = "id", all.x = TRUE)
    add(quality[, .(
      categorie = "Qualité",
      dossier_id,
      dossier = title,
      pid,
      signal = "Anomalies qualité actives",
      detail = paste0(active_errors, " active(s), ", new_errors, " nouvelle(s), ", resolved_errors, " résolue(s)"),
      severite = data.table::fifelse(active_errors >= 10 | new_errors >= 5, "haute", "moyenne")
    )])
  }

  users <- latest_user_snapshots(conn)
  if (nrow(users) > 0) {
    dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title FROM dossiers"))
    users <- merge(users, dossiers, by.x = "dossier_id", by.y = "id", all.x = TRUE)
    expires_soon <- !is.na(users$expiration) & nzchar(users$expiration) &
      suppressWarnings(as.Date(users$expiration) >= reference_date) &
      suppressWarnings(as.Date(users$expiration) <= reference_date + 30)

    add(users[has_sensitive_rights == 1, .(
      categorie = "Droits",
      dossier_id,
      dossier = title,
      pid,
      signal = "Droits sensibles",
      detail = paste0(username, " | export ", data_export),
      severite = "haute"
    )])
    add(users[permission_type %in% c("none", "direct"), .(
      categorie = "Droits",
      dossier_id,
      dossier = title,
      pid,
      signal = "Accès sans rôle structuré",
      detail = paste0(username, " | ", permission_type),
      severite = "moyenne"
    )])
    add(users[!is.na(expiration) & nzchar(expiration) & suppressWarnings(as.Date(expiration) < reference_date), .(
      categorie = "Droits",
      dossier_id,
      dossier = title,
      pid,
      signal = "Accès expiré",
      detail = paste0(username, " | expiration ", expiration),
      severite = "haute"
    )])
    add(users[expires_soon, .(
      categorie = "Droits",
      dossier_id,
      dossier = title,
      pid,
      signal = "Accès expirant sous 30 jours",
      detail = paste0(username, " | expiration ", expiration),
      severite = "basse"
    )])
  }

  logs <- latest_log_activity_snapshots(conn)
  if (nrow(logs) > 0) {
    dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title FROM dossiers"))
    logs <- merge(logs, dossiers, by.x = "dossier_id", by.y = "id", all.x = TRUE)
    add(logs[total_events == 0, .(
      categorie = "Activité",
      dossier_id,
      dossier = title,
      pid,
      signal = "Aucune activité REDCap récente",
      detail = paste0("Fenêtre: ", days, " jours"),
      severite = "moyenne"
    )])
    add(logs[exports >= export_threshold | record_deletes > 0 | permission_changes > 0, .(
      categorie = "Audit",
      dossier_id,
      dossier = title,
      pid,
      signal = "Événement d'audit à revoir",
      detail = paste0(exports, " export(s), ", record_deletes, " suppression(s), ", permission_changes, " changement(s) de droits"),
      severite = data.table::fifelse(record_deletes > 0 | permission_changes > 0, "haute", "moyenne")
    )])
  }

  add(structure_change_signals(conn))

  if (nrow(actions) == 0) return(actions)
  actions[is.na(dossier), dossier := ""]
  actions[order(severity_rank(severite), categorie, dossier, pid)]
}

operational_signal_cards <- function(conn, reference_date = Sys.Date()) {
  signals <- operational_signals(conn, reference_date)
  counts <- if (nrow(signals) > 0) {
    signals[, .(
      total = .N,
      hautes = sum(severite == "haute", na.rm = TRUE)
    ), by = categorie]
  } else {
    data.table::data.table(categorie = character(), total = integer(), hautes = integer())
  }
  pick <- function(category) {
    row <- counts[categorie == category]
    if (nrow(row) == 0) list(total = 0L, hautes = 0L) else as.list(row[1, .(total, hautes)])
  }
  rows <- list(
    list(label = "Pilotage", category = "Pilotage", detail = "blocages et tâches dues"),
    list(label = "Synchronisation", category = "Synchronisation", detail = "PID, endpoints, fraîcheur"),
    list(label = "Inclusions", category = "Inclusions", detail = "cadence et PID source"),
    list(label = "Qualité", category = "Qualité", detail = "anomalies actives"),
    list(label = "Droits", category = "Droits", detail = "accès et privilèges"),
    list(label = "Audit", category = "Audit", detail = "exports, suppressions, droits"),
    list(label = "Structure", category = "Structure", detail = "dérive du dictionnaire")
  )
  data.frame(
    label = vapply(rows, `[[`, character(1), "label"),
    value = vapply(rows, function(row) as.character(pick(row$category)$total), character(1)),
    detail = vapply(rows, function(row) {
      c <- pick(row$category)
      paste0(row$detail, " | ", c$hautes, " haute(s)")
    }, character(1)),
    stringsAsFactors = FALSE
  )
}

portfolio_indicators <- function(conn, reference_date = Sys.Date()) {
  reference_date <- as.Date(reference_date)
  d <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM dossiers"))
  p <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM redcap_projects"))
  tasks <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM roadmap_tasks"))
  docs <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM regulatory_documents"))
  if (nrow(d) == 0) return(metric_empty())

  open_task <- if (nrow(tasks) == 0) 0L else sum(tasks$status %in% c("a_faire", "en_cours", "en_attente", "bloque"), na.rm = TRUE)
  due_task <- if (nrow(tasks) == 0) 0L else sum(tasks$status %in% c("a_faire", "en_cours", "en_attente", "bloque") &
    !is.na(tasks$due_date) & as.Date(tasks$due_date) <= reference_date, na.rm = TRUE)
  pid_source_missing <- if (nrow(p) == 0) nrow(d) else {
    by_dossier <- p[, .(source_count = sum(is_inclusion_source == 1, na.rm = TRUE)), by = dossier_id]
    merged <- merge(d[, .(id)], by_dossier, by.x = "id", by.y = "dossier_id", all.x = TRUE)
    sum(is.na(merged$source_count) | merged$source_count == 0)
  }
  cadrage_incomplete <- sum(
    d$risk_level == "a_qualifier" |
      d$mr_cnil == "a_qualifier" |
      (d$personal_data == 1 & d$consent_level == "a_preciser"),
    na.rm = TRUE
  )

  data.table::data.table(
    axe = c("Portefeuille", "Portefeuille", "Portefeuille", "Portefeuille", "Roadmap", "Roadmap", "Réglementaire", "Cadrage"),
    indicateur = c(
      "Dossiers suivis", "Dossiers ouverts", "Dossiers prioritaires", "PID rattachés",
      "Tâches ouvertes", "Tâches dues ou dépassées", "Documents attendus", "Cadrage incomplet"
    ),
    valeur = as.character(c(
      nrow(d),
      sum(d$pilotage_status != "cloture", na.rm = TRUE),
      sum(d$priority %in% c("haute", "urgente"), na.rm = TRUE),
      nrow(p),
      open_task,
      due_task,
      if (nrow(docs) == 0) 0L else sum(docs$status == "attendu", na.rm = TRUE),
      cadrage_incomplete
    )),
    detail = c(
      paste(names(table(d$pilotage_status)), as.integer(table(d$pilotage_status)), collapse = " | "),
      "hors dossiers clôturés",
      "priorité haute ou urgente",
      paste0(pid_source_missing, " dossier(s) sans PID source"),
      "statuts à faire, en cours, en attente ou bloqué",
      paste0("référence ", reference_date),
      "documents réglementaires non reçus",
      "risque, MR-CNIL ou consentement à qualifier"
    ),
    severite = c("basse", "basse", "moyenne", "moyenne", "moyenne", "haute", "moyenne", "moyenne")
  )
}

dossier_health_scores <- function(conn, reference_date = Sys.Date()) {
  dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id AS dossier_id, title AS dossier FROM dossiers"))
  if (nrow(dossiers) == 0) {
    return(data.table::data.table())
  }
  signals <- operational_signals(conn, reference_date)
  if (nrow(signals) == 0) {
    dossiers[, `:=`(hautes = 0L, moyennes = 0L, basses = 0L, signaux = 0L)]
  } else {
    counts <- signals[, .(
      hautes = sum(severite == "haute", na.rm = TRUE),
      moyennes = sum(severite == "moyenne", na.rm = TRUE),
      basses = sum(severite == "basse", na.rm = TRUE),
      signaux = .N
    ), by = dossier_id]
    dossiers <- merge(dossiers, counts, by = "dossier_id", all.x = TRUE)
    for (col in c("hautes", "moyennes", "basses", "signaux")) dossiers[is.na(get(col)), (col) := 0L]
  }
  dossiers[, score_sante := pmax(0L, 100L - hautes * 18L - moyennes * 8L - basses * 3L)]
  dossiers[, score_urgence := hautes * 3L + moyennes * 2L + basses]
  dossiers[, etat := data.table::fifelse(
    score_sante >= 80, "Stable",
    data.table::fifelse(score_sante >= 60, "À surveiller", "Prioritaire")
  )]
  dossiers[order(-score_urgence, score_sante, dossier)]
}

dossier_operational_summary <- function(conn, dossier_id, reference_date = Sys.Date()) {
  id <- as.integer(dossier_id)
  scores <- dossier_health_scores(conn, reference_date)
  score <- scores[dossier_id == id]
  signals <- operational_signals(conn, reference_date)
  signals <- signals[dossier_id == id]
  by_category <- if (nrow(signals) == 0) {
    data.table::data.table(categorie = character(), total = integer(), hautes = integer())
  } else {
    signals[, .(total = .N, hautes = sum(severite == "haute", na.rm = TRUE)), by = categorie]
  }
  category_value <- function(category, field = "total") {
    row <- by_category[categorie == category]
    if (nrow(row) == 0) 0L else row[[field]][[1]]
  }
  data.table::data.table(
    axe = c("Santé", "Pilotage", "Synchronisation", "Inclusions", "Qualité", "Droits", "Audit", "Structure"),
    indicateur = c(
      "Score santé dossier", "Signaux de pilotage", "Signaux de synchronisation",
      "Signaux d'inclusion", "Signaux qualité", "Signaux droits",
      "Signaux audit", "Signaux structure"
    ),
    valeur = c(
      if (nrow(score) == 0) "NA" else as.character(score$score_sante[[1]]),
      as.character(category_value("Pilotage")),
      as.character(category_value("Synchronisation")),
      as.character(category_value("Inclusions")),
      as.character(category_value("Qualité")),
      as.character(category_value("Droits")),
      as.character(category_value("Audit")),
      as.character(category_value("Structure"))
    ),
    detail = c(
      if (nrow(score) == 0) "aucun dossier" else paste0(score$etat[[1]], " | urgence ", score$score_urgence[[1]]),
      paste0(category_value("Pilotage", "hautes"), " haute(s)"),
      paste0(category_value("Synchronisation", "hautes"), " haute(s)"),
      paste0(category_value("Inclusions", "hautes"), " haute(s)"),
      paste0(category_value("Qualité", "hautes"), " haute(s)"),
      paste0(category_value("Droits", "hautes"), " haute(s)"),
      paste0(category_value("Audit", "hautes"), " haute(s)"),
      paste0(category_value("Structure", "hautes"), " haute(s)")
    ),
    severite = c("moyenne", rep("basse", 7))
  )
}

structure_indicators <- function(conn, dossier_id = NULL) {
  profile <- metadata_project_profile(conn)
  forms <- latest_form_snapshots(conn)
  drift <- structure_drift_profile(conn)
  if (!is.null(dossier_id)) {
    target <- as.integer(dossier_id)
    profile <- profile[profile[["dossier_id"]] == target]
    forms <- forms[forms[["dossier_id"]] == target]
    drift <- drift[drift[["dossier_id"]] == target]
  }
  if (nrow(profile) == 0) return(data.table::data.table())
  form_profile <- if (nrow(forms) > 0) {
    forms[, .(
      formulaires = data.table::uniqueN(form_name),
      formulaires_longs = sum(field_count >= 30, na.rm = TRUE),
      completion_moyenne = round(mean(pct_complete, na.rm = TRUE), 1)
    ), by = redcap_project_id]
  } else {
    data.table::data.table(redcap_project_id = integer(), formulaires = integer(), formulaires_longs = integer(), completion_moyenne = numeric())
  }
  drift <- drift[, .(redcap_project_id, drift_total)]
  out <- merge(profile, form_profile, by = "redcap_project_id", all.x = TRUE)
  out <- merge(out, drift, by = "redcap_project_id", all.x = TRUE)
  for (col in c("formulaires", "formulaires_longs", "drift_total")) out[is.na(get(col)), (col) := 0]
  out[, .(
    PID = pid,
    Champs = champs,
    Obligatoires = obligatoires,
    Identifiants = identifiants,
    Fichiers = fichiers,
    Calculés = calcules,
    Validations = validations,
    `Validations probables manquantes` = validations_probables_manquantes,
    `Texte libre à risque` = textes_libres_risque,
    `Branching logic` = branchements,
    `Complexité branching` = complexite_branching,
    `Formulaires longs` = formulaires_longs,
    `Dérive récente` = drift_total
  )]
}

access_security_summary <- function(conn, dossier_id = NULL, reference_date = Sys.Date()) {
  users <- latest_user_snapshots(conn)
  if (!is.null(dossier_id)) users <- users[users[["dossier_id"]] == as.integer(dossier_id)]
  if (nrow(users) == 0) return(metric_empty())
  reference_date <- as.Date(reference_date)
  exp_date <- suppressWarnings(as.Date(users$expiration))
  rows <- data.table::data.table(
    axe = "Droits",
    indicateur = c(
      "Utilisateurs", "Rôles structurés", "Sans rôle structuré", "Droits directs",
      "Droits sensibles", "Export complet", "API export", "API import",
      "Design", "Gestion des droits", "Suppression de records", "Logs",
      "Accès expirés", "Sans expiration", "Expiration sous 30 jours"
    ),
    valeur = as.character(c(
      data.table::uniqueN(users$username),
      data.table::uniqueN(users$role_label[!is.na(users$role_label) & nzchar(users$role_label)]),
      sum(users$permission_type %in% c("none", "direct"), na.rm = TRUE),
      sum(users$permission_type == "direct", na.rm = TRUE),
      sum(users$has_sensitive_rights == 1, na.rm = TRUE),
      sum(users$data_export >= 2, na.rm = TRUE),
      sum(users$api_export == 1, na.rm = TRUE),
      sum(users$api_import == 1, na.rm = TRUE),
      sum(users$design == 1, na.rm = TRUE),
      sum(users$user_rights == 1, na.rm = TRUE),
      sum(users$record_delete == 1, na.rm = TRUE),
      sum(users$logging == 1, na.rm = TRUE),
      sum(!is.na(exp_date) & exp_date < reference_date, na.rm = TRUE),
      sum(is.na(exp_date), na.rm = TRUE),
      sum(!is.na(exp_date) & exp_date >= reference_date & exp_date <= reference_date + 30, na.rm = TRUE)
    )),
    detail = c(
      "comptes REDCap synchronisés",
      "rôles affectés aux utilisateurs",
      "comptes sans rôle ou avec droits directs",
      "droits hors rôle structuré",
      "export, design, API, droits ou suppression",
      "code export >= 2",
      "droit API export",
      "droit API import",
      "module design",
      "modification des droits utilisateurs",
      "suppression possible de records",
      "consultation des logs",
      "à retirer ou prolonger",
      "à limiter si le projet est temporaire",
      "à anticiper"
    ),
    severite = c(
      "basse", "basse", "moyenne", "moyenne", "haute", "haute", "haute",
      "haute", "haute", "haute", "haute", "moyenne", "haute", "moyenne", "basse"
    )
  )
  rows[]
}

audit_governance_summary <- function(conn, dossier_id = NULL, reference_date = Sys.Date()) {
  target <- if (is.null(dossier_id)) NULL else as.integer(dossier_id)
  logs <- latest_log_activity_snapshots(conn)
  caps <- latest_api_capability_snapshots(conn)
  quality <- latest_quality_snapshots(conn)
  structure <- structure_indicators(conn, target)
  users <- latest_user_snapshots(conn)
  dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM dossiers"))
  tasks <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM roadmap_tasks"))
  projects <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM redcap_projects"))
  if (!is.null(target)) {
    logs <- logs[logs[["dossier_id"]] == target]
    caps <- caps[caps[["dossier_id"]] == target]
    quality <- quality[quality[["dossier_id"]] == target]
    users <- users[users[["dossier_id"]] == target]
    dossiers <- dossiers[dossiers[["id"]] == target]
    tasks <- tasks[tasks[["dossier_id"]] == target]
    projects <- projects[projects[["dossier_id"]] == target]
  }
  open_validation <- if (nrow(tasks) == 0) 0L else sum(
    tasks$status %in% c("a_faire", "en_cours", "en_attente", "bloque") &
      grepl("qualité|validation|réglementaire|minimisation|CPP|ANSM|DPO", tasks$title, ignore.case = TRUE),
    na.rm = TRUE
  )
  production_count <- if (nrow(projects) == 0) 0L else sum(projects$phase == "production", na.rm = TRUE)
  multicenter_without_dag <- if (nrow(dossiers) == 0 || nrow(projects) == 0) 0L else {
    project_dag <- latest_record_metric_snapshots(conn)
    if (!is.null(target)) project_dag <- project_dag[project_dag[["dossier_id"]] == target]
    sum(dossiers$multicenter == 1, na.rm = TRUE) > 0 && sum(project_dag$dag_count %||% 0, na.rm = TRUE) == 0
  }
  file_export_risk <- if (nrow(structure) == 0 || nrow(users) == 0) 0L else {
    as.integer(sum(structure$Fichiers, na.rm = TRUE) > 0 && sum(users$data_export >= 2, na.rm = TRUE) > 0)
  }
  data.table::data.table(
    axe = "Audit",
    indicateur = c(
      "Logs disponibles", "Exports 30 j", "Suppressions 30 j", "Changements de droits 30 j",
      "Endpoints refusés", "Endpoints en erreur", "Anomalies qualité actives",
      "Production avec validation ouverte", "Données personnelles non cadrées",
      "Multicentrique sans DAG", "Fichiers avec export complet"
    ),
    valeur = as.character(c(
      if (nrow(logs) == 0) 0L else sum(logs$total_events >= 0, na.rm = TRUE),
      if (nrow(logs) == 0) 0L else sum(logs$exports, na.rm = TRUE),
      if (nrow(logs) == 0) 0L else sum(logs$record_deletes, na.rm = TRUE),
      if (nrow(logs) == 0) 0L else sum(logs$permission_changes, na.rm = TRUE),
      if (nrow(caps) == 0) 0L else sum(caps$status == "refuse", na.rm = TRUE),
      if (nrow(caps) == 0) 0L else sum(caps$status == "erreur", na.rm = TRUE),
      if (nrow(quality) == 0) 0L else sum(quality$active_errors, na.rm = TRUE),
      production_count * open_validation,
      if (nrow(dossiers) == 0) 0L else sum(dossiers$personal_data == 1 &
        (dossiers$consent_level == "a_preciser" | dossiers$mr_cnil == "a_qualifier"), na.rm = TRUE),
      as.integer(multicenter_without_dag),
      file_export_risk
    )),
    detail = c(
      "projets avec snapshot de logs",
      "exports détectés dans les logs",
      "suppressions détectées dans les logs",
      "droits, rôles ou permissions modifiés",
      "droits API insuffisants",
      "erreurs API techniques",
      "règles Data Quality ou import CSV",
      "production alors que des tâches de validation restent ouvertes",
      "consentement ou MR-CNIL à qualifier",
      "DAG absent malgré multicentrique",
      "champs fichier et export complet coexistent"
    ),
    severite = c("basse", "moyenne", "haute", "haute", "haute", "moyenne", "moyenne", "haute", "haute", "haute", "haute")
  )
}

dossier_readiness_summary <- function(conn, dossier_id, reference_date = Sys.Date()) {
  id <- as.integer(dossier_id)
  d <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM dossiers WHERE id = ?", params = list(id)))
  if (nrow(d) == 0) return(metric_empty())
  structure <- structure_indicators(conn, id)
  access <- access_security_summary(conn, id, reference_date)
  audit <- audit_governance_summary(conn, id, reference_date)
  overview <- project_overview(conn)
  overview <- overview[overview[["dossier_id"]] == id]

  cadrage_items <- c(
    d$risk_level[[1]] != "a_qualifier",
    d$mr_cnil[[1]] != "a_qualifier",
    if (d$personal_data[[1]] == 1) d$consent_level[[1]] != "a_preciser" else TRUE
  )
  sync_diag <- dossier_sync_diagnostics(conn, dossier_id = id)
  api_total <- if (nrow(sync_diag) == 0) 0 else sum(sync_diag$api_ok + sync_diag$api_refuse + sync_diag$api_error, na.rm = TRUE)
  api_ok <- if (nrow(sync_diag) == 0) 0 else sum(sync_diag$api_ok, na.rm = TRUE)
  quality <- latest_quality_snapshots(conn)
  quality <- quality[quality[["dossier_id"]] == id]
  active_errors <- if (nrow(quality) == 0) 0 else sum(quality$active_errors, na.rm = TRUE)
  sensitive <- access[indicateur == "Droits sensibles"]$valeur %||% "0"
  validation_missing <- if (nrow(structure) == 0) 0 else sum(structure$`Validations probables manquantes`, na.rm = TRUE)
  completion <- if (nrow(overview) == 0 || !"completion_moyenne" %in% names(overview)) NA_real_ else mean(overview$completion_moyenne, na.rm = TRUE)

  data.table::data.table(
    axe = c("Cadrage", "Synchronisation", "Structure", "Qualité", "Accès", "Analyse"),
    indicateur = c(
      "Complétude du cadrage", "Couverture API", "Validation du dictionnaire",
      "Dette qualité", "Moindre privilège", "Readiness analyse"
    ),
    valeur = c(
      paste0(round(100 * mean(cadrage_items), 0), "%"),
      if (api_total == 0) "0%" else paste0(round(100 * api_ok / api_total, 0), "%"),
      as.character(validation_missing),
      as.character(active_errors),
      as.character(sensitive),
      if (is.na(completion)) "NA" else paste0(round(completion, 0), "%")
    ),
    detail = c(
      "risque, MR-CNIL, consentement",
      paste0(api_ok, "/", api_total, " endpoint(s) OK"),
      "champs semblant nécessiter une validation",
      "anomalies actives",
      "droits sensibles à revoir",
      "complétion moyenne des formulaires"
    ),
    severite = c("moyenne", "moyenne", "moyenne", "moyenne", "haute", "basse")
  )
}
