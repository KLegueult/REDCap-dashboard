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
