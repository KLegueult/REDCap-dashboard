create_dossier <- function(conn, title, project_type, personal_data = TRUE,
                           consent_level = "a_preciser", promoter = "",
                           multicenter = FALSE, risk_level = "a_qualifier",
                           mr_cnil = "a_qualifier", requires_cpp = FALSE,
                           requires_ansm = FALSE, pilotage_status = "a_cadrer",
                           priority = "standard", generate_roadmap = TRUE) {
  stopifnot(nzchar(title), nzchar(project_type))
  ts <- now_iso()
  DBI::dbExecute(
    conn,
    "INSERT INTO dossiers(
      title, project_type, personal_data, consent_level, promoter, multicenter,
      risk_level, mr_cnil, requires_cpp, requires_ansm, pilotage_status,
      priority, created_at, updated_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(
      title, project_type, truthy_int(personal_data), consent_level, promoter,
      truthy_int(multicenter), risk_level, mr_cnil, truthy_int(requires_cpp),
      truthy_int(requires_ansm), pilotage_status, priority, ts, ts
    )
  )
  dossier_id <- DBI::dbGetQuery(conn, "SELECT last_insert_rowid() AS id")$id[[1]]
  if (isTRUE(generate_roadmap)) generate_roadmap_tasks(conn, dossier_id)
  dossier_id
}

dossier_delete_summary <- function(conn, dossier_id) {
  dossier_id <- as.integer(dossier_id)
  if (is.na(dossier_id)) stop("Dossier invalide.", call. = FALSE)

  dossier <- DBI::dbGetQuery(
    conn,
    "SELECT id, title FROM dossiers WHERE id = ?",
    params = list(dossier_id)
  )
  if (nrow(dossier) != 1) stop("Dossier introuvable.", call. = FALSE)

  count_dossier_rows <- function(table) {
    sql <- sprintf("SELECT COUNT(*) AS n FROM %s WHERE dossier_id = ?", table)
    as.integer(DBI::dbGetQuery(conn, sql, params = list(dossier_id))$n[[1]])
  }
  count_project_rows <- function(table) {
    sql <- sprintf(
      "SELECT COUNT(*) AS n
       FROM %s s
       JOIN redcap_projects p ON p.id = s.redcap_project_id
       WHERE p.dossier_id = ?",
      table
    )
    as.integer(DBI::dbGetQuery(conn, sql, params = list(dossier_id))$n[[1]])
  }

  project_tables <- c(
    "user_access_snapshots", "data_quality_snapshots",
    "project_info_snapshots", "metadata_field_snapshots",
    "form_snapshots", "dag_snapshots", "role_snapshots",
    "user_snapshots", "user_role_snapshots", "record_metric_snapshots",
    "log_activity_snapshots", "api_capability_snapshots"
  )

  list(
    id = dossier$id[[1]],
    title = dossier$title[[1]],
    pid_count = count_dossier_rows("redcap_projects"),
    roadmap_count = count_dossier_rows("roadmap_tasks"),
    inclusion_rule_count = count_dossier_rows("inclusion_rules"),
    inclusion_snapshot_count = count_dossier_rows("inclusion_snapshots"),
    regulatory_document_count = count_dossier_rows("regulatory_documents"),
    api_snapshot_count = sum(vapply(project_tables, count_project_rows, integer(1)))
  )
}

delete_dossier <- function(conn, dossier_id) {
  summary <- dossier_delete_summary(conn, dossier_id)
  DBI::dbExecute(conn, "PRAGMA foreign_keys = ON")
  DBI::dbExecute(conn, "DELETE FROM dossiers WHERE id = ?", params = list(as.integer(summary$id)))
  remaining <- DBI::dbGetQuery(
    conn,
    "SELECT COUNT(*) AS n FROM dossiers WHERE id = ?",
    params = list(as.integer(summary$id))
  )$n[[1]]
  if (remaining != 0) stop("Suppression du dossier impossible.", call. = FALSE)
  summary
}

attach_redcap_project <- function(conn, dossier_id, pid, redcap_url = "",
                                  phase = "conception", project_role = "annexe",
                                  is_inclusion_source = FALSE,
                                  api_endpoint_key = NA_character_,
                                  token_key_name = NA_character_) {
  stopifnot(!is.na(as.integer(dossier_id)), nzchar(pid))
  token_key_name <- token_key_name %||% ""
  if (!nzchar(trimws(token_key_name))) token_key_name <- make_redcap_token_key_name(pid)
  ts <- now_iso()
  DBI::dbExecute(
    conn,
    "INSERT INTO redcap_projects(
      dossier_id, pid, redcap_url, project_role, is_inclusion_source, phase,
      api_endpoint_key, token_key_name, created_at, updated_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(
      dossier_id, pid, redcap_url, project_role, truthy_int(is_inclusion_source),
      phase, api_endpoint_key, token_key_name, ts, ts
    )
  )
  project_id <- DBI::dbGetQuery(conn, "SELECT last_insert_rowid() AS id")$id[[1]]
  if (isTRUE(is_inclusion_source)) set_pid_source(conn, dossier_id, project_id)
  project_id
}

set_pid_source <- function(conn, dossier_id, redcap_project_id) {
  belongs <- DBI::dbGetQuery(
    conn,
    "SELECT COUNT(*) AS n FROM redcap_projects WHERE id = ? AND dossier_id = ?",
    params = list(redcap_project_id, dossier_id)
  )$n[[1]]
  if (belongs != 1) stop("Le projet REDCap ne correspond pas au dossier.", call. = FALSE)

  DBI::dbExecute(conn, "UPDATE redcap_projects SET is_inclusion_source = 0 WHERE dossier_id = ?", params = list(dossier_id))
  DBI::dbExecute(
    conn,
    "UPDATE redcap_projects SET is_inclusion_source = 1, project_role = 'pid_source', updated_at = ? WHERE id = ?",
    params = list(now_iso(), redcap_project_id)
  )
  invisible(TRUE)
}

create_inclusion_rule <- function(conn, dossier_id, redcap_project_id,
                                  date_field, inclusion_condition = "",
                                  exclude_test_records_expression = "") {
  stopifnot(nzchar(date_field))
  ts <- now_iso()
  DBI::dbExecute(
    conn,
    "INSERT INTO inclusion_rules(
      dossier_id, redcap_project_id, date_field, inclusion_condition,
      exclude_test_records_expression, active, created_at, updated_at
    ) VALUES (?, ?, ?, ?, ?, 1, ?, ?)",
    params = list(
      dossier_id, redcap_project_id, date_field, inclusion_condition,
      exclude_test_records_expression, ts, ts
    )
  )
  DBI::dbGetQuery(conn, "SELECT last_insert_rowid() AS id")$id[[1]]
}

add_inclusion_snapshot <- function(conn, dossier_id, redcap_project_id,
                                   snapshot_date = Sys.Date(), included_count = 0,
                                   last_inclusion_date = NA_character_,
                                   records_evaluated = NA_integer_,
                                   included_7_days = NA_integer_,
                                   included_30_days = NA_integer_,
                                   daily_rate_30_days = NA_real_,
                                   source = "api") {
  DBI::dbExecute(
    conn,
    "INSERT INTO inclusion_snapshots(
      dossier_id, redcap_project_id, snapshot_date, included_count,
      included_7_days, included_30_days, daily_rate_30_days,
      last_inclusion_date, records_evaluated, source, created_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(
      dossier_id, redcap_project_id, as.character(as.Date(snapshot_date)),
      as.integer(included_count), as.integer(included_7_days),
      as.integer(included_30_days), as.numeric(daily_rate_30_days),
      as_iso_date(last_inclusion_date), records_evaluated, source, now_iso()
    )
  )
  invisible(TRUE)
}

insert_roadmap_task <- function(conn, dossier_id, task_group, title, owner = "Kevin",
                                external_dependency = "", due_date = NA_character_,
                                status = "a_faire", source_template = "default") {
  ts <- now_iso()
  DBI::dbExecute(
    conn,
    "INSERT INTO roadmap_tasks(
      dossier_id, task_group, title, owner, external_dependency,
      due_date, status, source_template, created_at, updated_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(
      dossier_id, task_group, title, owner, external_dependency,
      as_iso_date(due_date), status, source_template, ts, ts
    )
  )
  DBI::dbGetQuery(conn, "SELECT last_insert_rowid() AS id")$id[[1]]
}

generate_roadmap_tasks <- function(conn, dossier_id, force = FALSE, reference_date = Sys.Date()) {
  existing <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM roadmap_tasks WHERE dossier_id = ?", params = list(dossier_id))$n[[1]]
  if (existing > 0 && !isTRUE(force)) return(0L)

  dossier <- DBI::dbGetQuery(conn, "SELECT * FROM dossiers WHERE id = ?", params = list(dossier_id))
  if (nrow(dossier) != 1) stop("Dossier introuvable.", call. = FALSE)

  add <- function(group, title, days, owner = "Kevin", dependency = "") {
    insert_roadmap_task(
      conn, dossier_id, group, title, owner = owner,
      external_dependency = dependency,
      due_date = as.character(as.Date(reference_date) + days)
    )
  }

  n <- 0L
  n <- n + !is.na(add("Cadrage", "Qualifier le cadre réglementaire", 7))
  n <- n + !is.na(add("Conception", "Définir les formulaires et le dictionnaire REDCap", 14))
  n <- n + !is.na(add("Conception", "Configurer les rôles et droits REDCap", 14))
  n <- n + !is.na(add("Qualité", "Configurer les règles de qualité REDCap", 21))
  n <- n + !is.na(add("Exploitation", "Préparer l'extraction et la documentation", 28))

  if (dossier$personal_data[[1]] == 1) {
    n <- n + !is.na(add("Réglementaire", "Valider la minimisation des données", 14, dependency = "DPO"))
    n <- n + !is.na(add("Réglementaire", "Définir l'information et le consentement", 14, dependency = "Investigateur"))
  }
  if (dossier$requires_cpp[[1]] == 1) {
    n <- n + !is.na(add("Réglementaire", "Préparer le dossier CPP", 21, dependency = "DRCI"))
  }
  if (dossier$requires_ansm[[1]] == 1) {
    n <- n + !is.na(add("Réglementaire", "Préparer l'autorisation ANSM", 21, dependency = "DRCI"))
  }
  if (dossier$multicenter[[1]] == 1) {
    n <- n + !is.na(add("Partenaires", "Identifier les conventions ou accords nécessaires", 21, dependency = "Partenaires"))
  }

  as.integer(n)
}

upsert_regulatory_document <- function(conn, dossier_id, document_name,
                                       status = "attendu", local_path = "") {
  ts <- now_iso()
  DBI::dbExecute(
    conn,
    "INSERT INTO regulatory_documents(
      dossier_id, document_name, status, local_path, created_at, updated_at
    ) VALUES (?, ?, ?, ?, ?, ?)",
    params = list(dossier_id, document_name, status, local_path, ts, ts)
  )
  DBI::dbGetQuery(conn, "SELECT last_insert_rowid() AS id")$id[[1]]
}
