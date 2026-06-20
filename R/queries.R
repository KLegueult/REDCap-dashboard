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

  records <- latest_record_metric_snapshots(conn)
  records <- records[redcap_project_id %in% out$redcap_project_id]
  records_summary <- if (nrow(records) > 0) {
    records[, .(
      total_records = sum(total_records, na.rm = TRUE),
      total_record_rows = sum(total_rows, na.rm = TRUE)
    ), by = redcap_project_id]
  } else {
    data.table::data.table(redcap_project_id = integer(), total_records = integer(), total_record_rows = integer())
  }
  out <- merge(out, records_summary, by = "redcap_project_id", all.x = TRUE)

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
    "record_metric_rows", "total_records", "total_record_rows",
    "log_rows", "quality_rows", "api_ok", "api_refuse", "api_error"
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

dossier_indicator_cards <- function(conn, dossier_id, redcap_project_id = NULL,
                                    reference_date = Sys.Date()) {
  target_dossier_id <- as.integer(dossier_id)
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  overview <- project_overview(conn)
  overview <- overview[overview[["dossier_id"]] == target_dossier_id]
  if (!is.na(target_project_id)) overview <- overview[overview[["redcap_project_id"]] == target_project_id]
  inclusions <- latest_inclusion_snapshots(conn)
  inclusions <- inclusions[inclusions[["dossier_id"]] == target_dossier_id]
  if (!is.na(target_project_id)) inclusions <- inclusions[inclusions[["redcap_project_id"]] == target_project_id]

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

inclusion_history <- function(conn, dossier_id, redcap_project_id = NULL) {
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  sql <- "SELECT snapshot_date, SUM(included_count) AS included_count,
            SUM(included_7_days) AS included_7_days,
            SUM(included_30_days) AS included_30_days,
            AVG(daily_rate_30_days) AS daily_rate_30_days,
            MAX(last_inclusion_date) AS last_inclusion_date
     FROM inclusion_snapshots
     WHERE dossier_id = ?"
  params <- list(as.integer(dossier_id))
  if (!is.na(target_project_id)) {
    sql <- paste(sql, "AND redcap_project_id = ?")
    params <- c(params, list(target_project_id))
  }
  sql <- paste(sql, "GROUP BY snapshot_date ORDER BY snapshot_date")
  out <- data.table::as.data.table(DBI::dbGetQuery(conn, sql, params = params))
  if (nrow(out) == 0) return(out)
  out[, snapshot_date := as.Date(snapshot_date)]
  out[, new_since_previous := included_count - data.table::shift(included_count, fill = included_count[[1]])]
  out[]
}

users_by_role <- function(conn, dossier_id, redcap_project_id = NULL) {
  target_dossier_id <- as.integer(dossier_id)
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  users <- latest_user_snapshots(conn)
  users <- users[users[["dossier_id"]] == target_dossier_id]
  if (!is.na(target_project_id)) users <- users[users[["redcap_project_id"]] == target_project_id]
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

forms_completion <- function(conn, dossier_id, redcap_project_id = NULL) {
  target_dossier_id <- as.integer(dossier_id)
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  forms <- latest_form_snapshots(conn)
  forms <- forms[forms[["dossier_id"]] == target_dossier_id]
  if (!is.na(target_project_id)) forms <- forms[forms[["redcap_project_id"]] == target_project_id]
  if (nrow(forms) == 0) return(forms)
  forms[, completion_display := data.table::fifelse(is.na(pct_complete), 0, pct_complete)]
  forms[order(completion_display, form_name)]
}

form_status_summary <- function(conn, dossier_id, redcap_project_id = NULL) {
  forms <- forms_completion(conn, dossier_id, redcap_project_id)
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

dossier_recording_cards <- function(conn, dossier_id, redcap_project_id = NULL) {
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  forms <- forms_completion(conn, dossier_id, redcap_project_id)
  daily <- latest_inclusion_daily_snapshots(conn)
  daily <- daily[daily[["dossier_id"]] == as.integer(dossier_id)]
  if (!is.na(target_project_id)) daily <- daily[daily[["redcap_project_id"]] == target_project_id]
  activity <- latest_form_activity_daily_snapshots(conn)
  activity <- activity[activity[["dossier_id"]] == as.integer(dossier_id)]
  if (!is.na(target_project_id)) activity <- activity[activity[["redcap_project_id"]] == target_project_id]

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

recording_timeline <- function(conn, dossier_id, redcap_project_id = NULL) {
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  daily <- latest_inclusion_daily_snapshots(conn)
  daily <- daily[daily[["dossier_id"]] == as.integer(dossier_id)]
  if (!is.na(target_project_id)) daily <- daily[daily[["redcap_project_id"]] == target_project_id]
  inclusions <- if (nrow(daily) > 0) {
    daily[, .(inclusions = sum(included_count, na.rm = TRUE)), by = .(date = as.Date(inclusion_date))]
  } else {
    data.table::data.table(date = as.Date(character()), inclusions = integer())
  }

  activity <- latest_form_activity_daily_snapshots(conn)
  activity <- activity[activity[["dossier_id"]] == as.integer(dossier_id)]
  if (!is.na(target_project_id)) activity <- activity[activity[["redcap_project_id"]] == target_project_id]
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

form_lock_trend <- function(conn, dossier_id, redcap_project_id = NULL) {
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  activity <- latest_form_activity_daily_snapshots(conn)
  activity <- activity[activity[["dossier_id"]] == as.integer(dossier_id)]
  if (!is.na(target_project_id)) activity <- activity[activity[["redcap_project_id"]] == target_project_id]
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

dossier_user_directory <- function(conn, dossier_id, redcap_project_id = NULL) {
  target <- as.integer(dossier_id)
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  users <- latest_user_snapshots(conn)
  if (nrow(users) == 0) return(users)

  dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title AS dossier FROM dossiers"))
  all_users <- merge(users, dossiers, by.x = "dossier_id", by.y = "id", all.x = TRUE)
  all_users[, email_key := tolower(trimws(email %||% ""))]
  all_users[, username_key := tolower(trimws(username %||% ""))]
  target_users <- all_users[dossier_id == target]
  if (!is.na(target_project_id)) target_users <- target_users[redcap_project_id == target_project_id]
  if (nrow(target_users) == 0) return(target_users)

  activity <- latest_user_activity_daily_snapshots(conn)
  activity <- activity[activity[["dossier_id"]] == target]
  if (!is.na(target_project_id)) activity <- activity[activity[["redcap_project_id"]] == target_project_id]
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

user_activity_timeline <- function(conn, dossier_id, redcap_project_id = NULL) {
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  activity <- latest_user_activity_daily_snapshots(conn)
  activity <- activity[activity[["dossier_id"]] == as.integer(dossier_id)]
  if (!is.na(target_project_id)) activity <- activity[activity[["redcap_project_id"]] == target_project_id]
  if (nrow(activity) == 0) return(activity)
  activity[, .(
    connexions = sum(login_count, na.rm = TRUE),
    activite = sum(activity_count, na.rm = TRUE)
  ), by = .(date = as.Date(activity_date), username)][order(date, username)]
}

user_inclusion_timeline <- function(conn, dossier_id, redcap_project_id = NULL) {
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  activity <- latest_user_activity_daily_snapshots(conn)
  activity <- activity[activity[["dossier_id"]] == as.integer(dossier_id)]
  if (!is.na(target_project_id)) activity <- activity[activity[["redcap_project_id"]] == target_project_id]
  if (nrow(activity) == 0) return(activity)
  out <- activity[, .(
    inclusions = sum(inclusion_count, na.rm = TRUE)
  ), by = .(date = as.Date(activity_date), username)]
  out[inclusions > 0][order(date, username)]
}

list_action_queue <- function(conn, reference_date = Sys.Date(), threshold_days = 30) {
  pilotage_action_queue(conn, reference_date = reference_date, threshold_days = threshold_days)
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

dashboard_key_indicators <- function(conn, reference_date = Sys.Date()) {
  reference_date <- as.Date(reference_date)
  overview <- project_overview(conn)
  dossiers_count <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM dossiers")$n[[1]]
  signals <- pilotage_signals(conn, reference_date = reference_date)
  actions <- list_action_queue(conn, reference_date = reference_date)

  records <- if (nrow(overview) == 0) 0 else sum(overview$records, na.rm = TRUE)
  inclusions_30j <- if (nrow(overview) == 0) 0 else sum(overview$inclusions_30j, na.rm = TRUE)
  rythme_30j <- if (nrow(overview) == 0) 0 else sum(overview$rythme_30j, na.rm = TRUE)
  users <- if (nrow(overview) == 0) 0 else sum(overview$utilisateurs, na.rm = TRUE)
  sensitive_rights <- if (nrow(overview) == 0) 0 else sum(overview$droits_sensibles, na.rm = TRUE)
  high_signals <- if (nrow(signals) == 0) 0 else sum(signals$severite == "haute", na.rm = TRUE)
  due_actions <- if (nrow(actions) == 0) 0 else sum(!is.na(suppressWarnings(as.Date(actions$echeance))) & suppressWarnings(as.Date(actions$echeance)) <= reference_date, na.rm = TRUE)

  data.frame(
    label = c("Dossiers", "Projets REDCap", "Records", "Inclusions 30 j", "Utilisateurs", "Alertes critiques"),
    value = c(
      format(dossiers_count, big.mark = " ", scientific = FALSE),
      format(nrow(overview), big.mark = " ", scientific = FALSE),
      format(records, big.mark = " ", scientific = FALSE),
      format(inclusions_30j, big.mark = " ", scientific = FALSE),
      format(users, big.mark = " ", scientific = FALSE),
      format(high_signals, big.mark = " ", scientific = FALSE)
    ),
    detail = c(
      paste0(nrow(actions), " action(s) à vérifier"),
      "PID rattachés au portefeuille",
      "dernier snapshot synchronisé",
      paste0("rythme ", format(round(rythme_30j, 2), decimal.mark = ","), " / jour"),
      paste0(sensitive_rights, " droit(s) sensible(s)"),
      paste0(due_actions, " action(s) dues")
    ),
    severity = c("basse", "basse", "basse", "basse", if (sensitive_rights > 0) "moyenne" else "basse", if (high_signals > 0) "haute" else "basse"),
    stringsAsFactors = FALSE
  )
}

dashboard_project_matrix <- function(conn, reference_date = Sys.Date()) {
  overview <- project_overview(conn)
  if (nrow(overview) == 0) {
    return(data.table::data.table(Message = "Aucun projet REDCap rattaché."))
  }

  signals <- operational_signals(conn, reference_date = reference_date)
  signal_summary <- if (nrow(signals) > 0) {
    signals[!is.na(pid) & nzchar(pid), .(
      alertes = .N,
      critiques = sum(severite == "haute", na.rm = TRUE)
    ), by = .(dossier, pid)]
  } else {
    data.table::data.table(dossier = character(), pid = character(), alertes = integer(), critiques = integer())
  }
  out <- merge(overview, signal_summary, by = c("dossier", "pid"), all.x = TRUE)
  for (col in c("alertes", "critiques")) out[is.na(get(col)), (col) := 0L]
  out[, phase_label := label_from_named(REDCAP_PHASES, phase)]
  out[, completion_display := data.table::fifelse(is.na(completion_moyenne), "NA", paste0(format(round(completion_moyenne, 1), decimal.mark = ","), " %"))]
  out[, derniere_inclusion_display := as.character(derniere_inclusion)]
  out[is.na(derniere_inclusion_display), derniere_inclusion_display := ""]

  out[order(-critiques, -records, dossier, pid), .(
    Dossier = dossier,
    PID = pid,
    Phase = phase_label,
    Records = records,
    `Inclusions 30 j` = inclusions_30j,
    `Rythme /j` = rythme_30j,
    Utilisateurs = utilisateurs,
    `Droits sensibles` = droits_sensibles,
    Formulaires = formulaires,
    `Complétion moy.` = completion_display,
    `Logs 30 j` = evenements_30j,
    `Alertes critiques` = critiques,
    `Dernière inclusion` = derniere_inclusion_display
  )]
}

dashboard_priority_actions <- function(conn, reference_date = Sys.Date()) {
  actions <- list_action_queue(conn, reference_date = reference_date)
  if (nrow(actions) == 0) {
    return(data.table::data.table(Message = "Aucune action prioritaire."))
  }
  actions[, priorite := data.table::fcase(
    severite == "haute", "Critique",
    severite == "moyenne", "À surveiller",
    default = "Information"
  )]
  actions[is.na(echeance) | !nzchar(echeance), echeance := ""]
  actions[order(pilotage_severity_rank(severite), dossier, categorie), .(
    Priorité = priorite,
    Dossier = dossier,
    Sujet = categorie,
    `À vérifier` = signal,
    Échéance = echeance
  )]
}

task_badge_html <- function(value, label, prefix) {
  value <- gsub("[^a-z0-9_-]+", "-", tolower(as.character(value %||% "")))
  value <- gsub("(^-+|-+$)", "", value)
  class <- paste0("task-badge task-", prefix, " task-", prefix, "-", value)
  paste0("<span class=\"", class, "\">", dictionary_escape(label), "</span>")
}

task_code_html <- function(task_code) {
  paste0("<code class=\"task-code\">", dictionary_escape(task_code), "</code>")
}

dashboard_project_tasks <- function(conn, include_completed = FALSE) {
  tasks <- list_roadmap_tasks(conn, include_completed = include_completed)
  if (nrow(tasks) == 0) {
    return(data.table::data.table(Message = "Aucune tâche de projet."))
  }
  tasks[is.na(task_code) | !nzchar(task_code), task_code := paste0("T-", sprintf("%03d", id))]
  tasks[is.na(pid), pid := ""]
  tasks[, task_group_label := label_from_named(TASK_GROUPS, vapply(task_group, normalize_task_group, character(1)))]
  tasks[, importance_label := label_from_named(TASK_IMPORTANCE, importance)]
  tasks[, status_label := label_from_named(TASK_STATUSES, status)]
  tasks[is.na(due_date) | !nzchar(due_date), due_date := ""]
  tasks[, created_date := as.character(as.Date(substr(created_at, 1, 10)))]
  tasks[is.na(created_date), created_date := ""]

  tasks[, .(
    .task_id = id,
    ID = task_code_html(task_code),
    Dossier = dictionary_escape(dossier),
    PID = dictionary_escape(pid),
    Type = dictionary_escape(task_group_label),
    Tâche = dictionary_escape(title),
    `Assigné à` = dictionary_escape(owner),
    Importance = mapply(task_badge_html, importance, importance_label, MoreArgs = list(prefix = "importance"), USE.NAMES = FALSE),
    `Créée le` = created_date,
    Échéance = due_date,
    Statut = mapply(task_badge_html, status, status_label, MoreArgs = list(prefix = "status"), USE.NAMES = FALSE)
  )]
}

dashboard_main_indicators <- function(conn, reference_date = Sys.Date()) {
  out <- portfolio_indicators(conn, reference_date = reference_date)
  if (nrow(out) == 0) return(data.table::data.table(Message = "Aucun indicateur."))
  out[, niveau := data.table::fcase(
    severite == "haute", "Critique",
    severite == "moyenne", "À surveiller",
    default = "Suivi"
  )]
  out[, .(
    Axe = axe,
    Indicateur = indicateur,
    Valeur = valeur,
    Contexte = detail,
    Niveau = niveau
  )]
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

dossier_dictionary_cards <- function(conn, dossier_id, redcap_project_id = NULL) {
  target <- as.integer(dossier_id)
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  fields <- latest_metadata_field_snapshots(conn)
  fields <- fields[fields[["dossier_id"]] == target]
  if (!is.na(target_project_id)) fields <- fields[fields[["redcap_project_id"]] == target_project_id]
  arms <- latest_arm_snapshots(conn)
  arms <- arms[arms[["dossier_id"]] == target]
  if (!is.na(target_project_id)) arms <- arms[arms[["redcap_project_id"]] == target_project_id]
  events <- latest_event_snapshots(conn)
  events <- events[events[["dossier_id"]] == target]
  if (!is.na(target_project_id)) events <- events[events[["redcap_project_id"]] == target_project_id]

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

dictionary_prepare_fields <- function(conn, dossier_id, redcap_project_id = NULL) {
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  fields <- latest_metadata_field_snapshots(conn)
  fields <- fields[fields[["dossier_id"]] == as.integer(dossier_id)]
  if (!is.na(target_project_id)) fields <- fields[fields[["redcap_project_id"]] == target_project_id]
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

dossier_data_dictionary <- function(conn, dossier_id, redcap_project_id = NULL) {
  fields <- dictionary_prepare_fields(conn, dossier_id, redcap_project_id)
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

dossier_data_dictionary_export <- function(conn, dossier_id, redcap_project_id = NULL) {
  fields <- dictionary_prepare_fields(conn, dossier_id, redcap_project_id)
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

dossier_choice_mapping_export <- function(conn, dossier_id, redcap_project_id = NULL) {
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
  fields <- dictionary_prepare_fields(conn, dossier_id, redcap_project_id)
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

export_pack_version <- function() {
  desc <- tryCatch(utils::read.dcf("DESCRIPTION"), error = function(e) NULL)
  if (is.null(desc) || !"Version" %in% colnames(desc)) return(NA_character_)
  as.character(desc[1, "Version"])
}

export_pack_array <- function(x) {
  RedcapPack::redcap_pack_array(x)
}

export_pack_file_entry <- function(file, name, row_count = NULL, column_count = NULL) {
  RedcapPack::redcap_pack_file_entry(file, name, row_count, column_count)
}

export_pack_row_value <- function(row, column, default = NA_character_) {
  if (is.null(row) || nrow(row) == 0 || !column %in% names(row)) return(default)
  row[[column]][[1]] %||% default
}

export_pack_snapshot_summary <- function(conn, redcap_project_id) {
  tables <- c(
    project_info = "project_info_snapshots",
    metadata = "metadata_field_snapshots",
    arms = "arm_snapshots",
    events = "event_snapshots",
    forms = "form_snapshots",
    records = "record_metric_snapshots",
    quality = "data_quality_snapshots",
    users = "user_snapshots",
    logs = "log_activity_snapshots",
    api_capabilities = "api_capability_snapshots"
  )
  stats::setNames(lapply(tables, function(table) {
    local_registry_snapshot_summary(conn, table, redcap_project_id)
  }), names(tables))
}

export_pack_excluded_fields_array <- function(excluded_fields) {
  excluded_fields <- data.table::as.data.table(excluded_fields %||% data.table::data.table())
  if (nrow(excluded_fields) == 0 || !all(c("variable", "reason") %in% names(excluded_fields))) {
    return(list())
  }
  lapply(seq_len(nrow(excluded_fields)), function(i) {
    list(
      variable = as.character(excluded_fields$variable[[i]]),
      reason = as.character(excluded_fields$reason[[i]])
    )
  })
}

export_pack_records_manifest <- function(conn, redcap_project_id, records, dictionary,
                                         arms, dags, requested_events, exported_events,
                                         forms, fields, filter_logic,
                                         files, record_files = list(),
                                         default_excluded_fields = NULL) {
  project <- DBI::dbGetQuery(
    conn,
    "SELECT p.id, p.dossier_id, p.pid, p.project_role, p.is_inclusion_source,
            p.phase, p.last_sync_at, d.title AS dossier
     FROM redcap_projects p
     JOIN dossiers d ON d.id = p.dossier_id
     WHERE p.id = ?",
    params = list(as.integer(redcap_project_id))
  )
  if (nrow(project) != 1) stop("Projet REDCap introuvable.", call. = FALSE)

  project_info <- latest_project_info_snapshots(conn)
  project_info <- project_info[project_info[["redcap_project_id"]] == as.integer(redcap_project_id)]
  project_info_row <- if (nrow(project_info) > 0) project_info[1] else data.table::data.table()

  list(
    schema_version = RedcapPack::redcap_pack_schema_version(),
    export_type = "records",
    generated_at = now_iso(),
    generated_by = list(
      application = "Dashboard local de pilotage REDCap",
      package = "RedcapDashboard",
      version = export_pack_version()
    ),
    dossier = list(
      id = as.integer(project$dossier_id[[1]]),
      title = project$dossier[[1]]
    ),
    redcap_project = list(
      local_id = as.integer(project$id[[1]]),
      pid = as.character(project$pid[[1]]),
      role = project$project_role[[1]],
      phase = project$phase[[1]],
      is_inclusion_source = as.logical(project$is_inclusion_source[[1]]),
      last_sync_at = project$last_sync_at[[1]] %||% NA_character_,
      redcap_title = export_pack_row_value(project_info_row, "project_title"),
      redcap_status = export_pack_row_value(project_info_row, "project_status"),
      redcap_version = export_pack_row_value(project_info_row, "redcap_version")
    ),
    parameters = list(
      arms_requested = export_pack_array(arms),
      dags = export_pack_array(dags),
      events_requested = export_pack_array(requested_events),
      events_exported = export_pack_array(exported_events),
      forms = export_pack_array(forms),
      fields = export_pack_array(fields),
      default_excluded_fields = export_pack_excluded_fields_array(default_excluded_fields),
      filter_logic = filter_logic %||% NA_character_
    ),
    counts = list(
      records_rows = as.integer(nrow(records)),
      records_columns = as.integer(ncol(records)),
      records_files = as.integer(length(record_files)),
      records_by_form = lapply(record_files, function(file) {
        list(
          form = file$form,
          path = file$path,
          rows = as.integer(file$rows),
          columns = as.integer(file$columns)
        )
      }),
      dictionary_rows = as.integer(nrow(dictionary$dictionary)),
      mapping_rows = as.integer(nrow(dictionary$mapping))
    ),
    snapshots = export_pack_snapshot_summary(conn, redcap_project_id),
    privacy = list(
      redcap_tokens_included = FALSE,
      raw_records_persisted_locally = FALSE
    ),
    files = files
  )
}

export_pack_dictionary_manifest <- function(conn, dossier_id, dictionary, mapping, files,
                                            redcap_project_id = NULL) {
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  dossier <- DBI::dbGetQuery(conn, "SELECT id, title FROM dossiers WHERE id = ?", params = list(as.integer(dossier_id)))
  if (nrow(dossier) != 1) stop("Dossier introuvable.", call. = FALSE)
  project_sql <- "SELECT id, pid, project_role, is_inclusion_source, phase, last_sync_at
                  FROM redcap_projects WHERE dossier_id = ?"
  project_params <- list(as.integer(dossier_id))
  if (!is.na(target_project_id)) {
    project_sql <- paste(project_sql, "AND id = ?")
    project_params <- c(project_params, list(target_project_id))
  }
  project_sql <- paste(project_sql, "ORDER BY pid")
  projects <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    project_sql,
    params = project_params
  ))

  list(
    schema_version = RedcapPack::redcap_pack_schema_version(),
    export_type = "dictionary",
    generated_at = now_iso(),
    generated_by = list(
      application = "Dashboard local de pilotage REDCap",
      package = "RedcapDashboard",
      version = export_pack_version()
    ),
    dossier = list(
      id = as.integer(dossier$id[[1]]),
      title = dossier$title[[1]]
    ),
    redcap_projects = lapply(seq_len(nrow(projects)), function(i) {
      list(
        local_id = as.integer(projects$id[[i]]),
        pid = as.character(projects$pid[[i]]),
        role = projects$project_role[[i]],
        phase = projects$phase[[i]],
        is_inclusion_source = as.logical(projects$is_inclusion_source[[i]]),
        last_sync_at = projects$last_sync_at[[i]] %||% NA_character_
      )
    }),
    counts = list(
      dictionary_rows = as.integer(nrow(dictionary)),
      mapping_rows = as.integer(nrow(mapping)),
      redcap_projects = as.integer(nrow(projects))
    ),
    privacy = list(
      redcap_tokens_included = FALSE,
      raw_records_included = FALSE
    ),
    files = files
  )
}

write_dictionary_export_zip <- function(conn, dossier_id, file, redcap_project_id = NULL) {
  dictionary <- dossier_data_dictionary_export(conn, dossier_id, redcap_project_id)
  mapping <- dossier_choice_mapping_export(conn, dossier_id, redcap_project_id)

  RedcapPack::write_export_pack(
    file = file,
    manifest = export_pack_dictionary_manifest(conn, dossier_id, dictionary, mapping, list(), redcap_project_id),
    dictionary = dictionary,
    choice_mapping = mapping,
    records = list()
  )
}

record_export_filter_values <- function(x) {
  if (is.null(x) || length(x) == 0) return(character())
  values <- unique(trimws(as.character(x)))
  values[!is.na(values) & nzchar(values)]
}

record_export_filter_escape <- function(x) {
  RedcapPack::redcap_logic_escape_value(x)
}

record_export_filter_field_ref <- function(variable, choice_code = NULL) {
  RedcapPack::redcap_logic_field_ref(variable, choice_code)
}

record_export_filter_clause <- function(variable, operator, value = NULL,
                                        choice_code = NULL,
                                        quote_value = TRUE) {
  RedcapPack::redcap_logic_clause(variable, operator, value, choice_code, quote_value)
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

record_export_dictionary_subset <- function(conn, redcap_project_id, forms = NULL, fields = NULL) {
  project <- record_export_project_row(conn, redcap_project_id)
  forms <- record_export_filter_values(forms)
  fields <- record_export_filter_values(fields)

  dictionary <- dossier_data_dictionary_export(conn, project$dossier_id[[1]], redcap_project_id)
  if (nrow(dictionary) > 0 && all(c("formulaire", "variable") %in% names(dictionary))) {
    if (length(forms) > 0) dictionary <- dictionary[formulaire %in% forms]
    if (length(fields) > 0) dictionary <- dictionary[variable %in% fields]
  }

  mapping <- dossier_choice_mapping_export(conn, project$dossier_id[[1]], redcap_project_id)
  if (nrow(mapping) > 0 && all(c("formulaire", "variable") %in% names(mapping))) {
    if (length(forms) > 0) mapping <- mapping[formulaire %in% forms]
    if (length(fields) > 0) mapping <- mapping[variable %in% fields]
  }

  list(dictionary = dictionary, mapping = mapping)
}

record_export_file_slug <- function(x, fallback = "formulaire") {
  x <- tolower(trimws(as.character(x %||% "")))
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("(^_+|_+$)", "", x)
  if (!nzchar(x)) fallback else x
}

record_export_metadata_columns <- function(records) {
  if (is.null(records) || ncol(records) == 0) return(character())
  names_records <- names(records)
  record_id_column <- names_records[[1]]
  redcap_columns <- grep("^redcap_", names_records, value = TRUE)
  unique(c(record_id_column, redcap_columns))
}

record_export_form_names <- function(conn, redcap_project_id, requested_forms, dictionary, records) {
  requested_forms <- record_export_filter_values(requested_forms)
  if (length(requested_forms) > 0) return(requested_forms)

  if (nrow(dictionary$dictionary) > 0 && "formulaire" %in% names(dictionary$dictionary)) {
    forms <- unique(trimws(as.character(dictionary$dictionary$formulaire)))
    forms <- forms[!is.na(forms) & nzchar(forms)]
    if (length(forms) > 0) return(forms)
  }

  form_snapshots <- latest_form_snapshots(conn)
  form_snapshots <- form_snapshots[as.integer(form_snapshots[["redcap_project_id"]]) == as.integer(redcap_project_id)]
  if (nrow(form_snapshots) > 0 && "form_name" %in% names(form_snapshots)) {
    forms <- unique(trimws(as.character(form_snapshots$form_name)))
    forms <- forms[!is.na(forms) & nzchar(forms)]
    if (length(forms) > 0) return(forms)
  }

  complete_columns <- grep("_complete$", names(records), value = TRUE)
  forms <- sub("_complete$", "", complete_columns)
  if ("redcap_repeat_instrument" %in% names(records)) {
    repeat_forms <- unique(trimws(as.character(records$redcap_repeat_instrument)))
    repeat_forms <- repeat_forms[!is.na(repeat_forms) & nzchar(repeat_forms)]
    forms <- unique(c(forms, repeat_forms))
  }
  forms[!is.na(forms) & nzchar(forms)]
}

record_export_default_excluded_fields <- function(dictionary, fields = NULL) {
  empty <- data.table::data.table(variable = character(), reason = character())
  dictionary <- data.table::as.data.table(dictionary %||% data.table::data.table())
  if (nrow(dictionary) == 0 || !"variable" %in% names(dictionary)) return(empty)
  # Une sélection explicite de champs prime sur l'exclusion par défaut.
  if (length(record_export_filter_values(fields)) > 0) return(empty)
  descriptive <- if ("type_redcap" %in% names(dictionary)) {
    !is.na(dictionary$type_redcap) & tolower(as.character(dictionary$type_redcap)) %in% "descriptive"
  } else {
    rep(FALSE, nrow(dictionary))
  }
  identifier <- if ("identifiant" %in% names(dictionary)) {
    vapply(dictionary$identifiant, dictionary_truthy, logical(1))
  } else {
    rep(FALSE, nrow(dictionary))
  }
  variables <- as.character(dictionary$variable)
  out <- data.table::rbindlist(list(
    data.table::data.table(variable = variables[identifier], reason = "nominative"),
    data.table::data.table(variable = variables[descriptive & !identifier], reason = "descriptive")
  ))
  if (nrow(out) == 0) return(empty)
  out <- out[!is.na(variable) & nzchar(trimws(variable))]
  out[!duplicated(variable)]
}

record_export_match_field_columns <- function(form_fields, record_names) {
  if (length(form_fields) == 0 || length(record_names) == 0) return(character())
  matched <- lapply(form_fields, function(field) {
    direct <- record_names[record_names == field]
    # Les variables checkbox REDCap sont exportées en colonnes `variable___code`.
    checkbox <- record_names[startsWith(record_names, paste0(field, "___"))]
    c(direct, checkbox)
  })
  unique(unlist(matched, use.names = FALSE))
}

record_export_form_columns <- function(records, dictionary, form) {
  if (is.null(records) || ncol(records) == 0) return(character())
  metadata_columns <- record_export_metadata_columns(records)
  form_fields <- character()
  if (nrow(dictionary$dictionary) > 0 && all(c("formulaire", "variable") %in% names(dictionary$dictionary))) {
    form_rows <- dictionary$dictionary[as.character(formulaire) == as.character(form)]
    form_fields <- unique(trimws(as.character(form_rows$variable)))
    form_fields <- form_fields[!is.na(form_fields) & nzchar(form_fields)]
  }
  completion_column <- paste0(form, "_complete")
  unique(c(
    metadata_columns,
    record_export_match_field_columns(form_fields, names(records)),
    intersect(completion_column, names(records))
  ))
}

record_export_has_values <- function(records, columns) {
  if (is.null(records) || nrow(records) == 0) return(logical())
  columns <- intersect(columns, names(records))
  if (length(columns) == 0) return(rep(FALSE, nrow(records)))
  values <- records[, columns, with = FALSE]
  Reduce(
    `|`,
    lapply(values, function(x) {
      text <- trimws(as.character(x))
      !is.na(text) & nzchar(text)
    }),
    init = rep(FALSE, nrow(records))
  )
}

record_export_rows_for_form <- function(records, form, form_columns) {
  if (is.null(records) || nrow(records) == 0) return(rep(FALSE, 0))
  metadata_columns <- record_export_metadata_columns(records)
  value_columns <- setdiff(form_columns, metadata_columns)
  has_values <- record_export_has_values(records, value_columns)
  if (length(value_columns) == 0) has_values <- rep(TRUE, nrow(records))

  if (!"redcap_repeat_instrument" %in% names(records)) return(has_values)

  repeat_value <- trimws(as.character(records$redcap_repeat_instrument))
  repeat_value[is.na(repeat_value)] <- ""
  is_repeat_form <- repeat_value == as.character(form)
  is_non_repeat_row <- !nzchar(repeat_value)
  is_repeat_form | (is_non_repeat_row & has_values)
}

record_export_write_form_files <- function(tmpdir, conn, redcap_project_id, records, dictionary, forms) {
  records_dir <- file.path(tmpdir, "enregistrements")
  dir.create(records_dir, recursive = TRUE, showWarnings = FALSE)
  form_names <- record_export_form_names(conn, redcap_project_id, forms, dictionary, records)
  if (length(form_names) == 0) form_names <- "non_classes"

  used_paths <- character()
  lapply(form_names, function(form) {
    columns <- record_export_form_columns(records, dictionary, form)
    if (length(columns) == 0 && ncol(records) > 0) columns <- names(records)
    row_mask <- record_export_rows_for_form(records, form, columns)
    form_records <- records[row_mask, columns, with = FALSE]

    base_slug <- record_export_file_slug(form)
    slug <- base_slug
    suffix <- 2L
    relative_path <- file.path("enregistrements", paste0(slug, ".csv"))
    while (relative_path %in% used_paths) {
      slug <- paste0(base_slug, "_", suffix)
      suffix <- suffix + 1L
      relative_path <- file.path("enregistrements", paste0(slug, ".csv"))
    }
    used_paths <<- c(used_paths, relative_path)
    absolute_path <- file.path(tmpdir, relative_path)

    utils::write.csv(
      form_records,
      absolute_path,
      row.names = FALSE,
      na = "",
      fileEncoding = "UTF-8"
    )
    list(
      form = as.character(form),
      path = relative_path,
      file = absolute_path,
      rows = nrow(form_records),
      columns = ncol(form_records)
    )
  })
}

record_export_records_by_form <- function(conn, redcap_project_id, records, dictionary, forms) {
  form_names <- record_export_form_names(conn, redcap_project_id, forms, dictionary, records)
  if (length(form_names) == 0) form_names <- "non_classes"

  out <- lapply(form_names, function(form) {
    columns <- record_export_form_columns(records, dictionary, form)
    if (length(columns) == 0 && ncol(records) > 0) columns <- names(records)
    row_mask <- record_export_rows_for_form(records, form, columns)
    records[row_mask, columns, with = FALSE]
  })
  names(out) <- as.character(form_names)
  out
}

record_export_patient_ids_from_filter <- function(client, filter_logic, events = NULL,
                                                  dags = NULL, id_field = "record_id") {
  filter_logic <- trimws(as.character(filter_logic %||% ""))
  if (!nzchar(filter_logic)) {
    return(NULL)
  }

  result <- redcap_client_export_records(
    client,
    fields = id_field,
    events = if (length(events) == 0) NULL else events,
    dags = if (length(dags) == 0) NULL else dags,
    filter_logic = filter_logic
  )
  if (!isTRUE(result$ok)) {
    stop("Résolution des record_id filtrés échouée: ", result$error %||% "réponse API invalide", call. = FALSE)
  }

  rows <- data.table::as.data.table(result$data %||% data.table::data.table())
  if (nrow(rows) == 0) {
    return(character())
  }
  id_column <- if (id_field %in% names(rows)) id_field else names(rows)[[1]]
  ids <- unique(trimws(as.character(rows[[id_column]])))
  ids[!is.na(ids) & nzchar(ids)]
}

record_export_empty_records <- function(id_field = "record_id") {
  out <- data.table::data.table(.id = character())
  data.table::setnames(out, ".id", id_field)
  out
}

write_records_export_zip <- function(conn, redcap_project_id, file, arms = NULL,
                                     dags = NULL,
                                     events = NULL, forms = NULL,
                                     fields = NULL,
                                     filter_logic = NULL,
                                     service = "redcap-dashboard",
                                     token_provider = get_redcap_token,
                                     transport = NULL) {
  forms <- record_export_filter_values(forms)
  fields <- record_export_filter_values(fields)
  dags <- record_export_filter_values(dags)
  requested_events <- record_export_filter_values(events)
  export_events <- record_export_events_from_filters(conn, redcap_project_id, arms, requested_events)
  filter_logic <- trimws(as.character(filter_logic %||% ""))
  if (!nzchar(filter_logic)) filter_logic <- NULL

  credentials <- redcap_project_credentials(conn, redcap_project_id, service, token_provider)
  client <- redcap_client(credentials$endpoint, credentials$token, transport)
  patient_filter_ids <- NULL
  if (!is.null(filter_logic) && length(requested_events) == 0) {
    patient_filter_ids <- record_export_patient_ids_from_filter(
      client,
      filter_logic,
      events = export_events,
      dags = dags
    )
  }

  if (!is.null(patient_filter_ids) && length(patient_filter_ids) == 0) {
    result <- list(ok = TRUE, data = record_export_empty_records())
  } else {
    result <- redcap_client_export_records(
      client,
      records = patient_filter_ids,
      fields = if (length(fields) == 0) NULL else fields,
      forms = if (length(forms) == 0) NULL else forms,
      events = if (length(export_events) == 0) NULL else export_events,
      dags = if (length(dags) == 0) NULL else dags,
      filter_logic = if (is.null(patient_filter_ids)) filter_logic else NULL
    )
    if (!isTRUE(result$ok)) {
      stop("Export des enregistrements échoué: ", result$error %||% "réponse API invalide", call. = FALSE)
    }
  }

  dictionary <- record_export_dictionary_subset(conn, redcap_project_id, forms, fields)
  records <- data.table::as.data.table(result$data %||% data.table::data.table())
  if (length(dags) > 0) {
    if (nrow(records) > 0 && !"redcap_data_access_group" %in% names(records)) {
      stop("Filtre DAG demandé mais la colonne redcap_data_access_group est absente de l'export REDCap.", call. = FALSE)
    }
    if ("redcap_data_access_group" %in% names(records)) {
      records <- records[as.character(redcap_data_access_group) %in% dags]
    }
  }

  # Sans sélection explicite de champs, on retire par défaut les variables
  # descriptives et celles flaguées comme nominatives (identifiant REDCap).
  excluded_fields <- record_export_default_excluded_fields(dictionary$dictionary, fields)
  excluded_variables <- excluded_fields$variable
  if (length(excluded_variables) > 0) {
    excluded_columns <- setdiff(
      record_export_match_field_columns(excluded_variables, names(records)),
      record_export_metadata_columns(records)
    )
    if (length(excluded_columns) > 0) {
      records <- records[, setdiff(names(records), excluded_columns), with = FALSE]
    }
    dictionary$dictionary <- dictionary$dictionary[!as.character(variable) %in% excluded_variables]
    if (nrow(dictionary$mapping) > 0 && "variable" %in% names(dictionary$mapping)) {
      dictionary$mapping <- dictionary$mapping[!as.character(variable) %in% excluded_variables]
    }
  }

  records_by_form <- record_export_records_by_form(conn, redcap_project_id, records, dictionary, forms)
  RedcapPack::write_export_pack(
    file = file,
    manifest = export_pack_records_manifest(
      conn,
      redcap_project_id,
      records,
      dictionary,
      arms,
      dags,
      requested_events,
      export_events,
      forms,
      fields,
      filter_logic,
      list(),
      list(),
      excluded_fields
    ),
    dictionary = dictionary$dictionary,
    choice_mapping = dictionary$mapping,
    records = records_by_form
  )
}

dossier_event_dictionary <- function(conn, dossier_id, redcap_project_id = NULL) {
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  events <- latest_event_snapshots(conn)
  events <- events[events[["dossier_id"]] == as.integer(dossier_id)]
  if (!is.na(target_project_id)) events <- events[events[["redcap_project_id"]] == target_project_id]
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

dossier_arm_dictionary <- function(conn, dossier_id, redcap_project_id = NULL) {
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  arms <- latest_arm_snapshots(conn)
  arms <- arms[arms[["dossier_id"]] == as.integer(dossier_id)]
  if (!is.na(target_project_id)) arms <- arms[arms[["redcap_project_id"]] == target_project_id]
  if (nrow(arms) == 0) return(arms)
  arms[order(pid, arm_num), .(
    PID = pid,
    `Bras n` = arm_num,
    Bras = arm_name
  )]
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
  pilotage_signal_empty()[, .(categorie, dossier_id, dossier, pid, signal, detail, severite)]
}

severity_rank <- function(x) {
  pilotage_severity_rank(x)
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
  pilotage_operational_signals(
    conn,
    reference_date = reference_date,
    sync_stale_days = sync_stale_days,
    inactivity_days = inactivity_days,
    export_threshold = export_threshold
  )
}

operational_signal_cards <- function(conn, reference_date = Sys.Date()) {
  pilotage_signal_cards(conn, reference_date = reference_date)
}

portfolio_indicators <- function(conn, reference_date = Sys.Date()) {
  pilotage_portfolio_indicators(conn, reference_date = reference_date)
}

dossier_health_scores <- function(conn, reference_date = Sys.Date()) {
  pilotage_dossier_health_scores(conn, reference_date = reference_date)
}

dossier_operational_summary <- function(conn, dossier_id, reference_date = Sys.Date()) {
  pilotage_dossier_operational_summary(conn, dossier_id, reference_date = reference_date)
}

structure_indicators <- function(conn, dossier_id = NULL, redcap_project_id = NULL) {
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  profile <- metadata_project_profile(conn)
  forms <- latest_form_snapshots(conn)
  drift <- structure_drift_profile(conn)
  if (!is.null(dossier_id)) {
    target <- as.integer(dossier_id)
    profile <- profile[profile[["dossier_id"]] == target]
    forms <- forms[forms[["dossier_id"]] == target]
    drift <- drift[drift[["dossier_id"]] == target]
  }
  if (!is.na(target_project_id)) {
    profile <- profile[profile[["redcap_project_id"]] == target_project_id]
    forms <- forms[forms[["redcap_project_id"]] == target_project_id]
    drift <- drift[drift[["redcap_project_id"]] == target_project_id]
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

access_security_summary <- function(conn, dossier_id = NULL, reference_date = Sys.Date(),
                                    redcap_project_id = NULL) {
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  users <- latest_user_snapshots(conn)
  if (!is.null(dossier_id)) users <- users[users[["dossier_id"]] == as.integer(dossier_id)]
  if (!is.na(target_project_id)) users <- users[users[["redcap_project_id"]] == target_project_id]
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

audit_governance_summary <- function(conn, dossier_id = NULL, reference_date = Sys.Date(),
                                     redcap_project_id = NULL) {
  target <- if (is.null(dossier_id)) NULL else as.integer(dossier_id)
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  logs <- latest_log_activity_snapshots(conn)
  caps <- latest_api_capability_snapshots(conn)
  quality <- latest_quality_snapshots(conn)
  structure <- structure_indicators(conn, target, target_project_id)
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
  if (!is.na(target_project_id)) {
    logs <- logs[logs[["redcap_project_id"]] == target_project_id]
    caps <- caps[caps[["redcap_project_id"]] == target_project_id]
    quality <- quality[quality[["redcap_project_id"]] == target_project_id]
    users <- users[users[["redcap_project_id"]] == target_project_id]
    projects <- projects[projects[["id"]] == target_project_id]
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
    if (!is.na(target_project_id)) project_dag <- project_dag[project_dag[["redcap_project_id"]] == target_project_id]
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
  pilotage_dossier_readiness_summary(conn, dossier_id, reference_date = reference_date)
}
