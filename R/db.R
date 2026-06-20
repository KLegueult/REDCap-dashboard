dashboard_db_path <- function(root = getwd()) {
  Sys.getenv("REDCAP_DASHBOARD_DB", file.path(root, "data", "redcap_dashboard.sqlite"))
}

dashboard_connect <- function(path = dashboard_db_path()) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  conn <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(conn, "PRAGMA foreign_keys = ON")
  conn
}

ensure_columns <- function(conn, table, columns) {
  existing <- DBI::dbListFields(conn, table)
  for (name in names(columns)) {
    if (!name %in% existing) {
      DBI::dbExecute(conn, sprintf("ALTER TABLE %s ADD COLUMN %s %s", table, name, columns[[name]]))
    }
  }
  invisible(TRUE)
}

initialize_database <- function(conn) {
  statements <- c(
    "CREATE TABLE IF NOT EXISTS dossiers (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      title TEXT NOT NULL,
      project_type TEXT NOT NULL,
      personal_data INTEGER NOT NULL DEFAULT 1,
      consent_level TEXT NOT NULL DEFAULT 'a_preciser',
      promoter TEXT,
      multicenter INTEGER NOT NULL DEFAULT 0,
      risk_level TEXT NOT NULL DEFAULT 'a_qualifier',
      mr_cnil TEXT NOT NULL DEFAULT 'a_qualifier',
      requires_cpp INTEGER NOT NULL DEFAULT 0,
      requires_ansm INTEGER NOT NULL DEFAULT 0,
      pilotage_status TEXT NOT NULL DEFAULT 'a_cadrer',
      priority TEXT NOT NULL DEFAULT 'standard',
      created_at TEXT NOT NULL,
      updated_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS redcap_projects (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      dossier_id INTEGER NOT NULL REFERENCES dossiers(id) ON DELETE CASCADE,
      pid TEXT NOT NULL,
      redcap_url TEXT,
      project_role TEXT NOT NULL DEFAULT 'annexe',
      is_inclusion_source INTEGER NOT NULL DEFAULT 0,
      phase TEXT NOT NULL DEFAULT 'conception',
      api_endpoint_key TEXT,
      token_key_name TEXT,
      last_sync_at TEXT,
      created_at TEXT NOT NULL,
      updated_at TEXT NOT NULL,
      UNIQUE(dossier_id, pid)
    )",
    "CREATE TABLE IF NOT EXISTS inclusion_rules (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      dossier_id INTEGER NOT NULL REFERENCES dossiers(id) ON DELETE CASCADE,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      date_field TEXT NOT NULL,
      inclusion_condition TEXT,
      exclude_test_records_expression TEXT,
      active INTEGER NOT NULL DEFAULT 1,
      created_at TEXT NOT NULL,
      updated_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS export_recipes (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      dossier_id INTEGER NOT NULL REFERENCES dossiers(id) ON DELETE CASCADE,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      name TEXT NOT NULL,
      description TEXT,
      arms_json TEXT NOT NULL DEFAULT '[]',
      dags_json TEXT NOT NULL DEFAULT '[]',
      events_json TEXT NOT NULL DEFAULT '[]',
      forms_json TEXT NOT NULL DEFAULT '[]',
      fields_json TEXT NOT NULL DEFAULT '[]',
      filter_logic TEXT,
      created_at TEXT NOT NULL,
      updated_at TEXT NOT NULL,
      UNIQUE(redcap_project_id, name)
    )",
    "CREATE TABLE IF NOT EXISTS inclusion_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      dossier_id INTEGER NOT NULL REFERENCES dossiers(id) ON DELETE CASCADE,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      included_count INTEGER NOT NULL DEFAULT 0,
      included_7_days INTEGER,
      included_30_days INTEGER,
      daily_rate_30_days REAL,
      last_inclusion_date TEXT,
      records_evaluated INTEGER,
      source TEXT NOT NULL DEFAULT 'api',
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS user_access_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      username TEXT NOT NULL,
      role_name TEXT,
      is_admin INTEGER NOT NULL DEFAULT 0,
      has_sensitive_rights INTEGER NOT NULL DEFAULT 0,
      last_activity_date TEXT,
      source TEXT NOT NULL DEFAULT 'csv',
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS data_quality_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      rule_count INTEGER NOT NULL DEFAULT 0,
      active_errors INTEGER NOT NULL DEFAULT 0,
      new_errors INTEGER NOT NULL DEFAULT 0,
      resolved_errors INTEGER NOT NULL DEFAULT 0,
      source TEXT NOT NULL DEFAULT 'csv',
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS roadmap_tasks (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      dossier_id INTEGER NOT NULL REFERENCES dossiers(id) ON DELETE CASCADE,
      redcap_project_id INTEGER REFERENCES redcap_projects(id) ON DELETE SET NULL,
      task_code TEXT,
      task_group TEXT NOT NULL,
      title TEXT NOT NULL,
      owner TEXT NOT NULL DEFAULT 'Kevin',
      external_dependency TEXT,
      due_date TEXT,
      importance TEXT NOT NULL DEFAULT 'normale',
      status TEXT NOT NULL DEFAULT 'a_faire',
      source_template TEXT,
      created_at TEXT NOT NULL,
      updated_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS regulatory_documents (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      dossier_id INTEGER NOT NULL REFERENCES dossiers(id) ON DELETE CASCADE,
      document_name TEXT NOT NULL,
      status TEXT NOT NULL DEFAULT 'attendu',
      local_path TEXT,
      created_at TEXT NOT NULL,
      updated_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS sync_runs (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER REFERENCES redcap_projects(id) ON DELETE SET NULL,
      started_at TEXT NOT NULL,
      finished_at TEXT,
      source TEXT NOT NULL,
      status TEXT NOT NULL,
      message TEXT
    )",
    "CREATE TABLE IF NOT EXISTS admin_import_batches (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      import_type TEXT NOT NULL,
      file_name TEXT NOT NULL,
      imported_at TEXT NOT NULL,
      row_count INTEGER NOT NULL DEFAULT 0,
      status TEXT NOT NULL,
      message TEXT
    )",
    "CREATE TABLE IF NOT EXISTS app_settings (
      setting_key TEXT PRIMARY KEY,
      setting_value TEXT,
      updated_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS project_info_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      project_title TEXT,
      redcap_version TEXT,
      project_status TEXT,
      purpose TEXT,
      creation_time TEXT,
      production_time TEXT,
      pi_name TEXT,
      pi_email TEXT,
      is_longitudinal INTEGER NOT NULL DEFAULT 0,
      surveys_enabled INTEGER NOT NULL DEFAULT 0,
      scheduling_enabled INTEGER NOT NULL DEFAULT 0,
      randomization_enabled INTEGER NOT NULL DEFAULT 0,
      repeating_enabled INTEGER NOT NULL DEFAULT 0,
      instrument_count INTEGER NOT NULL DEFAULT 0,
      event_count INTEGER NOT NULL DEFAULT 0,
      arm_count INTEGER NOT NULL DEFAULT 0,
      dag_count INTEGER,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS metadata_field_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      field_name TEXT NOT NULL,
      form_name TEXT,
      field_type TEXT,
      field_label TEXT,
      field_note TEXT,
      field_annotation TEXT,
      section_header TEXT,
      required_field INTEGER NOT NULL DEFAULT 0,
      identifier INTEGER NOT NULL DEFAULT 0,
      branching_logic TEXT,
      validation_type TEXT,
      validation_min TEXT,
      validation_max TEXT,
      choices TEXT,
      matrix_group_name TEXT,
      question_number TEXT,
      is_file INTEGER NOT NULL DEFAULT 0,
      is_calc INTEGER NOT NULL DEFAULT 0,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS arm_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      arm_num INTEGER,
      arm_name TEXT,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS event_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      event_name TEXT,
      unique_event_name TEXT,
      arm_num INTEGER,
      arm_name TEXT,
      custom_event_label TEXT,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS form_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      form_name TEXT NOT NULL,
      field_count INTEGER NOT NULL DEFAULT 0,
      required_count INTEGER NOT NULL DEFAULT 0,
      identifier_count INTEGER NOT NULL DEFAULT 0,
      file_field_count INTEGER NOT NULL DEFAULT 0,
      calc_field_count INTEGER NOT NULL DEFAULT 0,
      is_repeating INTEGER NOT NULL DEFAULT 0,
      completion_column TEXT,
      complete_count INTEGER,
      incomplete_count INTEGER,
      status_incomplete_count INTEGER,
      status_unverified_count INTEGER,
      status_complete_count INTEGER,
      status_missing_count INTEGER,
      pct_complete REAL,
      records_with_data INTEGER,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS inclusion_daily_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      inclusion_date TEXT NOT NULL,
      included_count INTEGER NOT NULL DEFAULT 0,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS form_activity_daily_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      activity_date TEXT NOT NULL,
      form_name TEXT NOT NULL,
      completion_events INTEGER NOT NULL DEFAULT 0,
      lock_events INTEGER NOT NULL DEFAULT 0,
      unlock_events INTEGER NOT NULL DEFAULT 0,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS user_activity_daily_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      activity_date TEXT NOT NULL,
      username TEXT NOT NULL,
      login_count INTEGER NOT NULL DEFAULT 0,
      activity_count INTEGER NOT NULL DEFAULT 0,
      inclusion_count INTEGER NOT NULL DEFAULT 0,
      completion_events INTEGER NOT NULL DEFAULT 0,
      lock_events INTEGER NOT NULL DEFAULT 0,
      unlock_events INTEGER NOT NULL DEFAULT 0,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS dag_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      unique_group_name TEXT,
      data_access_group_name TEXT,
      data_access_group_id INTEGER,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS role_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      unique_role_name TEXT,
      role_label TEXT,
      data_export_tool INTEGER NOT NULL DEFAULT 0,
      user_rights INTEGER NOT NULL DEFAULT 0,
      design INTEGER NOT NULL DEFAULT 0,
      api_export INTEGER NOT NULL DEFAULT 0,
      api_import INTEGER NOT NULL DEFAULT 0,
      record_delete INTEGER NOT NULL DEFAULT 0,
      logging INTEGER NOT NULL DEFAULT 0,
      data_quality_execute INTEGER NOT NULL DEFAULT 0,
      forms_json TEXT,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS user_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      username TEXT NOT NULL,
      firstname TEXT,
      lastname TEXT,
      email TEXT,
      expiration TEXT,
      unique_role_name TEXT,
      role_label TEXT,
      permission_type TEXT NOT NULL DEFAULT 'none',
      dag_unique_name TEXT,
      dag_label TEXT,
      data_export INTEGER NOT NULL DEFAULT 0,
      direct_form_count INTEGER NOT NULL DEFAULT 0,
      has_sensitive_rights INTEGER NOT NULL DEFAULT 0,
      design INTEGER NOT NULL DEFAULT 0,
      user_rights INTEGER NOT NULL DEFAULT 0,
      api_export INTEGER NOT NULL DEFAULT 0,
      api_import INTEGER NOT NULL DEFAULT 0,
      record_delete INTEGER NOT NULL DEFAULT 0,
      logging INTEGER NOT NULL DEFAULT 0,
      data_quality_execute INTEGER NOT NULL DEFAULT 0,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS user_role_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      username TEXT NOT NULL,
      unique_role_name TEXT,
      role_label TEXT,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS record_metric_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      total_records INTEGER NOT NULL DEFAULT 0,
      total_rows INTEGER NOT NULL DEFAULT 0,
      dag_count INTEGER NOT NULL DEFAULT 0,
      event_count INTEGER NOT NULL DEFAULT 0,
      repeating_instrument_count INTEGER NOT NULL DEFAULT 0,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS log_activity_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      days INTEGER NOT NULL DEFAULT 30,
      total_events INTEGER NOT NULL DEFAULT 0,
      active_users INTEGER NOT NULL DEFAULT 0,
      records_touched INTEGER NOT NULL DEFAULT 0,
      exports INTEGER NOT NULL DEFAULT 0,
      record_deletes INTEGER NOT NULL DEFAULT 0,
      record_edits INTEGER NOT NULL DEFAULT 0,
      user_changes INTEGER NOT NULL DEFAULT 0,
      permission_changes INTEGER NOT NULL DEFAULT 0,
      top_actions_json TEXT,
      created_at TEXT NOT NULL
    )",
    "CREATE TABLE IF NOT EXISTS api_capability_snapshots (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      redcap_project_id INTEGER NOT NULL REFERENCES redcap_projects(id) ON DELETE CASCADE,
      snapshot_date TEXT NOT NULL,
      endpoint_name TEXT NOT NULL,
      status TEXT NOT NULL,
      http_status INTEGER,
      message TEXT,
      created_at TEXT NOT NULL
    )"
  )

  for (statement in statements) DBI::dbExecute(conn, statement)
  ensure_columns(conn, "inclusion_snapshots", c(
    included_7_days = "INTEGER",
    included_30_days = "INTEGER",
    daily_rate_30_days = "REAL"
  ))
  ensure_columns(conn, "export_recipes", c(
    dags_json = "TEXT NOT NULL DEFAULT '[]'"
  ))
  ensure_columns(conn, "roadmap_tasks", c(
    redcap_project_id = "INTEGER REFERENCES redcap_projects(id) ON DELETE SET NULL",
    task_code = "TEXT",
    importance = "TEXT NOT NULL DEFAULT 'normale'"
  ))
  DBI::dbExecute(
    conn,
    "UPDATE roadmap_tasks
     SET task_code = 'D' || dossier_id || '-' || printf('%03d', id)
     WHERE task_code IS NULL OR task_code = ''"
  )
  ensure_columns(conn, "form_snapshots", c(
    status_incomplete_count = "INTEGER",
    status_unverified_count = "INTEGER",
    status_complete_count = "INTEGER",
    status_missing_count = "INTEGER"
  ))
  ensure_columns(conn, "metadata_field_snapshots", c(
    field_note = "TEXT",
    field_annotation = "TEXT",
    section_header = "TEXT",
    validation_min = "TEXT",
    validation_max = "TEXT",
    matrix_group_name = "TEXT",
    question_number = "TEXT"
  ))
  ensure_columns(conn, "role_snapshots", c(
    api_import = "INTEGER NOT NULL DEFAULT 0",
    record_delete = "INTEGER NOT NULL DEFAULT 0",
    logging = "INTEGER NOT NULL DEFAULT 0",
    data_quality_execute = "INTEGER NOT NULL DEFAULT 0"
  ))
  ensure_columns(conn, "user_snapshots", c(
    design = "INTEGER NOT NULL DEFAULT 0",
    user_rights = "INTEGER NOT NULL DEFAULT 0",
    api_export = "INTEGER NOT NULL DEFAULT 0",
    api_import = "INTEGER NOT NULL DEFAULT 0",
    record_delete = "INTEGER NOT NULL DEFAULT 0",
    logging = "INTEGER NOT NULL DEFAULT 0",
    data_quality_execute = "INTEGER NOT NULL DEFAULT 0"
  ))
  local_registry_assert_persistence_contract(conn)
  invisible(TRUE)
}

save_setting <- function(conn, key, value) {
  stop_if_secret_value(key, value)
  DBI::dbExecute(
    conn,
    "INSERT INTO app_settings(setting_key, setting_value, updated_at)
     VALUES(?, ?, ?)
     ON CONFLICT(setting_key) DO UPDATE SET
       setting_value = excluded.setting_value,
       updated_at = excluded.updated_at",
    params = list(key, value, now_iso())
  )
  invisible(TRUE)
}

get_setting <- function(conn, key, default = NULL) {
  out <- DBI::dbGetQuery(conn, "SELECT setting_value FROM app_settings WHERE setting_key = ?", params = list(key))
  if (nrow(out) == 0) default else out$setting_value[[1]]
}
