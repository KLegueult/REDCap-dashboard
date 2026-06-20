PILOTAGE_OPEN_TASK_STATUSES <- c("a_faire", "en_cours", "en_attente", "bloque")

PILOTAGE_SEVERITY_TABLE <- data.table::data.table(
  severite = c("haute", "moyenne", "basse"),
  rank = c(1L, 2L, 3L),
  health_penalty = c(18L, 8L, 3L),
  urgency_points = c(3L, 2L, 1L)
)

PILOTAGE_SIGNAL_CARDS <- data.table::data.table(
  label = c("Pilotage", "Synchronisation", "Inclusions", "Qualité", "Droits", "Audit", "Structure"),
  categorie = c("Pilotage", "Synchronisation", "Inclusions", "Qualité", "Droits", "Audit", "Structure"),
  detail = c(
    "blocages et tâches dues",
    "PID, endpoints, fraîcheur",
    "cadence et PID source",
    "anomalies actives",
    "accès et privilèges",
    "exports, suppressions, droits",
    "dérive du dictionnaire"
  )
)

pilotage_signal_empty <- function() {
  data.table::data.table(
    signal_key = character(),
    categorie = character(),
    dossier_id = integer(),
    dossier = character(),
    pid = character(),
    signal = character(),
    detail = character(),
    severite = character(),
    echeance = character(),
    action_categorie = character(),
    action_signal = character(),
    actionable = logical()
  )
}

pilotage_severity_rank <- function(x) {
  ranks <- stats::setNames(PILOTAGE_SEVERITY_TABLE$rank, PILOTAGE_SEVERITY_TABLE$severite)
  out <- unname(ranks[as.character(x)])
  out[is.na(out)] <- Inf
  out
}

pilotage_signal_score_summary <- function(signals, by = "dossier_id") {
  by <- as.character(by)
  if (nrow(signals) == 0) {
    empty <- data.table::data.table()
    for (col in by) empty[, (col) := integer()]
    empty[, `:=`(
      hautes = integer(),
      moyennes = integer(),
      basses = integer(),
      signaux = integer(),
      health_penalty = integer(),
      urgency_points = integer()
    )]
    return(empty[])
  }

  scored <- merge(signals, PILOTAGE_SEVERITY_TABLE, by = "severite", all.x = TRUE)
  scored[is.na(rank), `:=`(rank = 99L, health_penalty = 0L, urgency_points = 0L)]
  scored[, .(
    hautes = sum(severite == "haute", na.rm = TRUE),
    moyennes = sum(severite == "moyenne", na.rm = TRUE),
    basses = sum(severite == "basse", na.rm = TRUE),
    signaux = .N,
    health_penalty = sum(health_penalty, na.rm = TRUE),
    urgency_points = sum(urgency_points, na.rm = TRUE)
  ), by = by]
}

pilotage_normalize_signals <- function(signals) {
  empty <- pilotage_signal_empty()
  if (is.null(signals) || nrow(signals) == 0) return(empty)

  signals <- data.table::as.data.table(signals)
  for (col in names(empty)) {
    if (!col %in% names(signals)) signals[, (col) := empty[[col]]]
  }

  signals <- signals[, names(empty), with = FALSE]
  signals[, signal_key := as.character(signal_key)]
  signals[, categorie := as.character(categorie)]
  signals[, dossier_id := as.integer(dossier_id)]
  signals[, dossier := as.character(dossier)]
  signals[is.na(dossier), dossier := ""]
  signals[, pid := as.character(pid)]
  signals[, signal := as.character(signal)]
  signals[, detail := as.character(detail)]
  signals[, severite := as.character(severite)]
  signals[, echeance := as.character(echeance)]
  signals[, action_categorie := as.character(action_categorie)]
  signals[, action_signal := as.character(action_signal)]
  signals[, actionable := as.logical(actionable)]
  signals[is.na(actionable), actionable := FALSE]
  signals[actionable == TRUE & (is.na(action_categorie) | !nzchar(action_categorie)), action_categorie := categorie]
  signals[actionable == TRUE & (is.na(action_signal) | !nzchar(action_signal)), action_signal := signal]
  signals[]
}

pilotage_signals <- function(conn, reference_date = Sys.Date(),
                             sync_stale_days = 7, inactivity_days = 30,
                             export_threshold = 10) {
  reference_date <- as.Date(reference_date)
  out <- pilotage_signal_empty()
  add <- function(data) {
    normalized <- pilotage_normalize_signals(data)
    if (nrow(normalized) > 0) out <<- rbind(out, normalized, fill = TRUE)
  }

  overdue <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT d.id AS dossier_id, d.title AS dossier, t.task_code, t.title,
            t.due_date, t.importance, t.status
     FROM roadmap_tasks t
     JOIN dossiers d ON d.id = t.dossier_id
     WHERE t.status IN ('a_faire', 'en_cours', 'en_attente', 'bloque')
       AND t.due_date IS NOT NULL
       AND t.due_date <= ?",
    params = list(as.character(reference_date))
  ))
  add(overdue[, .(
    signal_key = "roadmap_overdue",
    categorie = "Pilotage",
    dossier_id,
    dossier,
    pid = NA_character_,
    signal = "Tâche roadmap due ou dépassée",
    detail = paste0(title, " | échéance ", due_date),
    severite = data.table::fifelse(status == "bloque" | importance %in% c("haute", "critique"), "haute", "moyenne"),
    echeance = due_date,
    action_categorie = "Roadmap",
    action_signal = paste0(task_code, " - ", title),
    actionable = TRUE
  )])

  blocked <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT id AS dossier_id, title AS dossier
     FROM dossiers
     WHERE pilotage_status = 'bloque'"
  ))
  add(blocked[, .(
    signal_key = "dossier_blocked",
    categorie = "Pilotage",
    dossier_id,
    dossier,
    pid = NA_character_,
    signal = "Dossier bloqué",
    detail = "État de pilotage bloqué",
    severite = "haute",
    echeance = NA_character_,
    action_categorie = "Pilotage",
    action_signal = "Dossier bloqué",
    actionable = TRUE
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
    signal_key = "cadrage_incomplete",
    categorie = "Conformité",
    dossier_id,
    dossier,
    pid = NA_character_,
    signal = "Cadrage réglementaire incomplet",
    detail = paste0("Risque: ", risk_level, " | MR-CNIL: ", mr_cnil, " | Consentement: ", consent_level),
    severite = data.table::fifelse(requires_cpp == 1 | requires_ansm == 1, "haute", "moyenne"),
    actionable = FALSE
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
    signal_key = "pid_source_missing",
    categorie = "Inclusions",
    dossier_id,
    dossier,
    pid = NA_character_,
    signal = "PID source manquant",
    detail = data.table::fifelse(pid_count == 0, "Aucun PID rattaché", "Aucun PID source défini"),
    severite = "moyenne",
    actionable = FALSE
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
      signal_key = "sync_stale",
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
      severite = data.table::fifelse(is.na(last_sync_date), "haute", "moyenne"),
      actionable = FALSE
    )])
  }

  caps <- latest_api_capability_snapshots(conn)
  if (nrow(caps) > 0) {
    bad_caps <- caps[status != "ok"]
    add(bad_caps[, .(
      signal_key = "api_endpoint_unavailable",
      categorie = "Synchronisation",
      dossier_id,
      dossier = NA_character_,
      pid,
      signal = paste0("Endpoint API ", status),
      detail = paste0(endpoint_name, data.table::fifelse(is.na(http_status), "", paste0(" | HTTP ", http_status))),
      severite = data.table::fifelse(endpoint_name %in% c("metadata", "records", "users", "roles", "logs"), "haute", "moyenne"),
      actionable = FALSE
    )])
  }

  inactive <- inactivity_alerts(conn, reference_date, inactivity_days)
  if (nrow(inactive) > 0) {
    add(inactive[, .(
      signal_key = "inclusion_inactive",
      categorie = "Inclusions",
      dossier_id,
      dossier = title,
      pid = NA_character_,
      signal = "Aucune inclusion récente",
      detail = paste0(days_since_last_inclusion, " jours depuis la dernière inclusion"),
      severite = "moyenne",
      echeance = NA_character_,
      action_categorie = "Inclusions",
      action_signal = paste0("Aucune inclusion depuis ", days_since_last_inclusion, " jours"),
      actionable = TRUE
    )])
  }

  quality <- latest_quality_snapshots(conn)
  if (nrow(quality) > 0) {
    dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title FROM dossiers"))
    quality <- merge(quality[active_errors > 0 | new_errors > 0], dossiers, by.x = "dossier_id", by.y = "id", all.x = TRUE)
    add(quality[, .(
      signal_key = "quality_active_errors",
      categorie = "Qualité",
      dossier_id,
      dossier = title,
      pid,
      signal = "Anomalies qualité actives",
      detail = paste0(active_errors, " active(s), ", new_errors, " nouvelle(s), ", resolved_errors, " résolue(s)"),
      severite = data.table::fifelse(active_errors >= 10 | new_errors >= 5, "haute", "moyenne"),
      echeance = NA_character_,
      action_categorie = "Qualité",
      action_signal = paste0(active_errors, " anomalie(s) active(s) sur ", rule_count, " règle(s)"),
      actionable = TRUE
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
      signal_key = "sensitive_rights",
      categorie = "Droits",
      dossier_id,
      dossier = title,
      pid,
      signal = "Droits sensibles",
      detail = paste0(username, " | export ", data_export),
      severite = "haute",
      echeance = NA_character_,
      action_categorie = "Droits",
      action_signal = paste0(username, " a des droits sensibles"),
      actionable = TRUE
    )])
    add(users[permission_type %in% c("none", "direct"), .(
      signal_key = "unstructured_access",
      categorie = "Droits",
      dossier_id,
      dossier = title,
      pid,
      signal = "Accès sans rôle structuré",
      detail = paste0(username, " | ", permission_type),
      severite = "moyenne",
      echeance = NA_character_,
      action_categorie = "Droits",
      action_signal = paste0(username, " sans rôle REDCap structuré"),
      actionable = TRUE
    )])
    add(users[!is.na(expiration) & nzchar(expiration) & suppressWarnings(as.Date(expiration) < reference_date), .(
      signal_key = "access_expired",
      categorie = "Droits",
      dossier_id,
      dossier = title,
      pid,
      signal = "Accès expiré",
      detail = paste0(username, " | expiration ", expiration),
      severite = "haute",
      echeance = expiration,
      action_categorie = "Droits",
      action_signal = paste0(username, " a un accès expiré"),
      actionable = TRUE
    )])
    add(users[expires_soon, .(
      signal_key = "access_expires_soon",
      categorie = "Droits",
      dossier_id,
      dossier = title,
      pid,
      signal = "Accès expirant sous 30 jours",
      detail = paste0(username, " | expiration ", expiration),
      severite = "basse",
      actionable = FALSE
    )])
  }

  logs <- latest_log_activity_snapshots(conn)
  if (nrow(logs) > 0) {
    dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title FROM dossiers"))
    logs <- merge(logs, dossiers, by.x = "dossier_id", by.y = "id", all.x = TRUE)
    add(logs[total_events == 0, .(
      signal_key = "redcap_inactive",
      categorie = "Activité",
      dossier_id,
      dossier = title,
      pid,
      signal = "Aucune activité REDCap récente",
      detail = paste0("Fenêtre: ", days, " jours"),
      severite = "moyenne",
      echeance = NA_character_,
      action_categorie = "Activité",
      action_signal = paste0("Aucune activité REDCap sur ", days, " jours"),
      actionable = TRUE
    )])
    add(logs[exports >= export_threshold | record_deletes > 0 | permission_changes > 0, .(
      signal_key = "audit_event_review",
      categorie = "Audit",
      dossier_id,
      dossier = title,
      pid,
      signal = "Événement d'audit à revoir",
      detail = paste0(exports, " export(s), ", record_deletes, " suppression(s), ", permission_changes, " changement(s) de droits"),
      severite = data.table::fifelse(record_deletes > 0 | permission_changes > 0, "haute", "moyenne"),
      echeance = NA_character_,
      action_categorie = "Logs",
      action_signal = paste0(record_deletes, " suppression(s), ", exports, " export(s)"),
      actionable = TRUE
    )])
  }

  forms <- latest_form_snapshots(conn)
  if (nrow(forms) > 0) {
    dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title FROM dossiers"))
    forms <- merge(forms, dossiers, by.x = "dossier_id", by.y = "id", all.x = TRUE)
    weak_forms <- forms[(is.na(records_with_data) | records_with_data == 0) | (!is.na(pct_complete) & pct_complete < 50)]
    add(weak_forms[, .(
      signal_key = "form_low_completion",
      categorie = "Formulaires",
      dossier_id,
      dossier = title,
      pid,
      signal = "Formulaire peu ou pas rempli",
      detail = paste0(form_name, " | complétion ", pct_complete),
      severite = "basse",
      echeance = NA_character_,
      action_categorie = "Formulaires",
      action_signal = paste0(form_name, " peu ou pas rempli"),
      actionable = TRUE
    )])
  }

  add(structure_change_signals(conn))

  if (nrow(out) == 0) return(out)
  out[order(pilotage_severity_rank(severite), categorie, dossier, pid, signal)]
}

pilotage_operational_signals <- function(conn, reference_date = Sys.Date(),
                                         sync_stale_days = 7, inactivity_days = 30,
                                         export_threshold = 10) {
  signals <- pilotage_signals(
    conn,
    reference_date = reference_date,
    sync_stale_days = sync_stale_days,
    inactivity_days = inactivity_days,
    export_threshold = export_threshold
  )
  signals[, .(categorie, dossier_id, dossier, pid, signal, detail, severite)]
}

pilotage_action_queue <- function(conn, reference_date = Sys.Date(), threshold_days = 30) {
  signals <- pilotage_signals(conn, reference_date = reference_date, inactivity_days = threshold_days)
  actions <- signals[actionable == TRUE]
  if (nrow(actions) == 0) {
    return(data.table::data.table(
      categorie = character(),
      dossier_id = integer(),
      dossier = character(),
      signal = character(),
      echeance = character(),
      severite = character()
    ))
  }
  actions[, .(
    categorie = action_categorie,
    dossier_id,
    dossier,
    signal = action_signal,
    echeance,
    severite
  )][order(pilotage_severity_rank(severite), categorie, dossier)]
}

pilotage_signal_cards <- function(conn, reference_date = Sys.Date()) {
  signals <- pilotage_signals(conn, reference_date)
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
  data.frame(
    label = PILOTAGE_SIGNAL_CARDS$label,
    value = vapply(PILOTAGE_SIGNAL_CARDS$categorie, function(category) as.character(pick(category)$total), character(1)),
    detail = vapply(seq_len(nrow(PILOTAGE_SIGNAL_CARDS)), function(i) {
      row <- PILOTAGE_SIGNAL_CARDS[i]
      count <- pick(row$categorie)
      paste0(row$detail, " | ", count$hautes, " haute(s)")
    }, character(1)),
    stringsAsFactors = FALSE
  )
}

pilotage_portfolio_indicators <- function(conn, reference_date = Sys.Date()) {
  reference_date <- as.Date(reference_date)
  dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM dossiers"))
  projects <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM redcap_projects"))
  tasks <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM roadmap_tasks"))
  docs <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM regulatory_documents"))
  if (nrow(dossiers) == 0) return(metric_empty())

  signals <- pilotage_signals(conn, reference_date)
  count_signals <- function(key, unique_dossiers = FALSE) {
    rows <- signals[signal_key == key]
    if (unique_dossiers) data.table::uniqueN(rows[!is.na(dossier_id)]$dossier_id) else nrow(rows)
  }
  high_dossiers <- data.table::uniqueN(signals[severite == "haute" & !is.na(dossier_id)]$dossier_id)
  open_task <- if (nrow(tasks) == 0) 0L else sum(tasks$status %in% PILOTAGE_OPEN_TASK_STATUSES, na.rm = TRUE)
  status_detail <- paste(names(table(dossiers$pilotage_status)), as.integer(table(dossiers$pilotage_status)), collapse = " | ")

  data.table::data.table(
    axe = c("Portefeuille", "Portefeuille", "Portefeuille", "Portefeuille", "Roadmap", "Roadmap", "Réglementaire", "Cadrage"),
    indicateur = c(
      "Dossiers suivis", "Dossiers ouverts", "Dossiers prioritaires", "PID rattachés",
      "Tâches ouvertes", "Tâches dues ou dépassées", "Documents attendus", "Cadrage incomplet"
    ),
    valeur = as.character(c(
      nrow(dossiers),
      sum(dossiers$pilotage_status != "cloture", na.rm = TRUE),
      high_dossiers,
      nrow(projects),
      open_task,
      count_signals("roadmap_overdue"),
      if (nrow(docs) == 0) 0L else sum(docs$status == "attendu", na.rm = TRUE),
      count_signals("cadrage_incomplete", unique_dossiers = TRUE)
    )),
    detail = c(
      status_detail,
      "hors dossiers clôturés",
      "au moins un signal haute",
      paste0(count_signals("pid_source_missing", unique_dossiers = TRUE), " dossier(s) sans PID source"),
      "statuts à faire, en cours, en attente ou bloqué",
      paste0("référence ", reference_date),
      "documents réglementaires non reçus",
      "risque, MR-CNIL ou consentement à qualifier"
    ),
    severite = c("basse", "basse", "haute", "moyenne", "moyenne", "haute", "moyenne", "moyenne")
  )
}

pilotage_dossier_health_scores <- function(conn, reference_date = Sys.Date()) {
  dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id AS dossier_id, title AS dossier FROM dossiers"))
  if (nrow(dossiers) == 0) {
    return(data.table::data.table())
  }
  signals <- pilotage_signals(conn, reference_date)
  if (nrow(signals) == 0) {
    dossiers[, `:=`(hautes = 0L, moyennes = 0L, basses = 0L, signaux = 0L, health_penalty = 0L, urgency_points = 0L)]
  } else {
    counts <- pilotage_signal_score_summary(signals, "dossier_id")
    dossiers <- merge(dossiers, counts, by = "dossier_id", all.x = TRUE)
    for (col in c("hautes", "moyennes", "basses", "signaux", "health_penalty", "urgency_points")) {
      dossiers[is.na(get(col)), (col) := 0L]
    }
  }
  dossiers[, score_sante := pmax(0L, 100L - health_penalty)]
  dossiers[, score_urgence := urgency_points]
  dossiers[, etat := data.table::fifelse(
    score_sante >= 80, "Stable",
    data.table::fifelse(score_sante >= 60, "À surveiller", "Prioritaire")
  )]
  dossiers[order(-score_urgence, score_sante, dossier)]
}

pilotage_dossier_operational_summary <- function(conn, dossier_id, reference_date = Sys.Date()) {
  id <- as.integer(dossier_id)
  scores <- pilotage_dossier_health_scores(conn, reference_date)
  score <- scores[dossier_id == id]
  signals <- pilotage_signals(conn, reference_date)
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

pilotage_dossier_readiness_summary <- function(conn, dossier_id, reference_date = Sys.Date()) {
  id <- as.integer(dossier_id)
  dossier <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM dossiers WHERE id = ?", params = list(id)))
  if (nrow(dossier) == 0) return(metric_empty())
  structure <- structure_indicators(conn, id)
  access <- access_security_summary(conn, id, reference_date)
  overview <- project_overview(conn)
  overview <- overview[overview[["dossier_id"]] == id]
  signals <- pilotage_signals(conn, reference_date)
  signals <- signals[dossier_id == id]

  cadrage_items <- c(
    dossier$risk_level[[1]] != "a_qualifier",
    dossier$mr_cnil[[1]] != "a_qualifier",
    if (dossier$personal_data[[1]] == 1) dossier$consent_level[[1]] != "a_preciser" else TRUE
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
  severity_for <- function(categories, default) {
    rows <- signals[categorie %in% categories]
    if (nrow(rows) == 0) return(default)
    rows[which.min(pilotage_severity_rank(rows$severite))]$severite[[1]]
  }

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
    severite = c(
      severity_for("Conformité", "moyenne"),
      severity_for("Synchronisation", "moyenne"),
      severity_for("Structure", "moyenne"),
      severity_for("Qualité", "moyenne"),
      severity_for("Droits", "haute"),
      "basse"
    )
  )
}

signal_empty <- function() {
  pilotage_signal_empty()[, .(categorie, dossier_id, dossier, pid, signal, detail, severite)]
}

severity_rank <- function(x) {
  pilotage_severity_rank(x)
}
