local_registry_persistence_contract <- function() {
  expected_tables <- data.table::rbindlist(
    list(
      data.table::data.table(
        family = "pilotage",
        table = c(
          "dossiers",
          "redcap_projects",
          "inclusion_rules",
          "export_recipes",
          "roadmap_tasks",
          "regulatory_documents"
        )
      ),
      data.table::data.table(
        family = "synchronisation",
        table = c(
          "sync_runs",
          "admin_import_batches",
          "app_settings"
        )
      ),
      data.table::data.table(
        family = "snapshot_agrege",
        table = c(
          "inclusion_snapshots",
          "user_access_snapshots",
          "data_quality_snapshots",
          "record_metric_snapshots",
          "log_activity_snapshots",
          "api_capability_snapshots"
        )
      ),
      data.table::data.table(
        family = "snapshot_redcap",
        table = c(
          "project_info_snapshots",
          "metadata_field_snapshots",
          "arm_snapshots",
          "event_snapshots",
          "form_snapshots",
          "inclusion_daily_snapshots",
          "form_activity_daily_snapshots",
          "user_activity_daily_snapshots",
          "dag_snapshots",
          "role_snapshots",
          "user_snapshots",
          "user_role_snapshots"
        )
      )
    ),
    use.names = TRUE
  )

  list(
    expected_tables = expected_tables,
    forbidden_tables = c(
      "records",
      "redcap_records",
      "raw_records",
      "raw_redcap_records",
      "record_exports",
      "redcap_record_exports",
      "patient_records",
      "patients",
      "patient_data",
      "patient_snapshots"
    ),
    forbidden_columns = c(
      "record",
      "record_id",
      "patient_id",
      "patient_identifier",
      "person_id",
      "medical_record_number",
      "mrn",
      "ipp",
      "nipp",
      "nom_patient",
      "prenom_patient",
      "date_naissance",
      "date_of_birth",
      "birth_date",
      "birthdate",
      "dob",
      "redcap_token",
      "api_token",
      "token",
      "password",
      "secret",
      "mot_de_passe",
      "mot de passe"
    ),
    secret_column_pattern = "(^|_)(token|password|secret|mot_de_passe)($|_)",
    allowed_secret_reference_columns = data.table::data.table(
      table = "redcap_projects",
      column = "token_key_name"
    )
  )
}

local_registry_expected_tables <- function() {
  local_registry_persistence_contract()$expected_tables$table
}

local_registry_forbidden_columns <- function() {
  local_registry_persistence_contract()$forbidden_columns
}

local_registry_normalize_identifier <- function(x) {
  tolower(trimws(as.character(x)))
}

local_registry_schema_columns <- function(conn) {
  tables <- DBI::dbListTables(conn)
  if (length(tables) == 0) {
    return(data.table::data.table(table = character(), column = character()))
  }

  data.table::rbindlist(
    lapply(tables, function(table) {
      data.table::data.table(
        table = table,
        column = DBI::dbListFields(conn, table)
      )
    }),
    use.names = TRUE,
    fill = TRUE
  )
}

local_registry_pair_key <- function(table, column) {
  paste(
    local_registry_normalize_identifier(table),
    local_registry_normalize_identifier(column),
    sep = "."
  )
}

local_registry_unsafe_settings <- function(conn) {
  if (!"app_settings" %in% DBI::dbListTables(conn)) {
    return(data.table::data.table(setting_key = character(), reason = character()))
  }

  settings <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT setting_key, setting_value FROM app_settings"
  ))
  if (nrow(settings) == 0) {
    return(data.table::data.table(setting_key = character(), reason = character()))
  }

  violations <- lapply(seq_len(nrow(settings)), function(i) {
    message <- tryCatch(
      {
        stop_if_secret_value(settings$setting_key[[i]], settings$setting_value[[i]])
        NA_character_
      },
      error = function(err) conditionMessage(err)
    )
    if (is.na(message)) return(NULL)
    data.table::data.table(
      setting_key = settings$setting_key[[i]],
      reason = message
    )
  })
  violations <- Filter(Negate(is.null), violations)
  if (length(violations) == 0) {
    return(data.table::data.table(setting_key = character(), reason = character()))
  }

  data.table::rbindlist(violations, use.names = TRUE, fill = TRUE)
}

local_registry_contract_report <- function(conn) {
  contract <- local_registry_persistence_contract()
  existing_tables <- DBI::dbListTables(conn)
  columns <- local_registry_schema_columns(conn)

  expected_tables <- contract$expected_tables$table
  missing_tables <- setdiff(expected_tables, existing_tables)
  forbidden_tables <- existing_tables[
    local_registry_normalize_identifier(existing_tables) %in%
      local_registry_normalize_identifier(contract$forbidden_tables)
  ]

  forbidden_columns <- columns[
    local_registry_normalize_identifier(column) %in%
      local_registry_normalize_identifier(contract$forbidden_columns)
  ]

  secret_columns <- columns[
    grepl(contract$secret_column_pattern, column, ignore.case = TRUE, perl = TRUE)
  ]
  if (nrow(secret_columns) > 0) {
    allowed_keys <- local_registry_pair_key(
      contract$allowed_secret_reference_columns$table,
      contract$allowed_secret_reference_columns$column
    )
    secret_columns <- secret_columns[
      !local_registry_pair_key(table, column) %in% allowed_keys
    ]
  }

  unsafe_settings <- local_registry_unsafe_settings(conn)
  ok <- length(missing_tables) == 0 &&
    length(forbidden_tables) == 0 &&
    nrow(forbidden_columns) == 0 &&
    nrow(secret_columns) == 0 &&
    nrow(unsafe_settings) == 0

  list(
    ok = ok,
    missing_tables = missing_tables,
    forbidden_tables = forbidden_tables,
    forbidden_columns = forbidden_columns,
    secret_columns = secret_columns,
    unsafe_settings = unsafe_settings
  )
}

local_registry_contract_message <- function(report) {
  parts <- character()

  if (length(report$missing_tables) > 0) {
    parts <- c(parts, paste("tables manquantes:", paste(report$missing_tables, collapse = ", ")))
  }
  if (length(report$forbidden_tables) > 0) {
    parts <- c(parts, paste("tables interdites:", paste(report$forbidden_tables, collapse = ", ")))
  }
  if (nrow(report$forbidden_columns) > 0) {
    labels <- paste(report$forbidden_columns$table, report$forbidden_columns$column, sep = ".")
    parts <- c(parts, paste("colonnes interdites:", paste(labels, collapse = ", ")))
  }
  if (nrow(report$secret_columns) > 0) {
    labels <- paste(report$secret_columns$table, report$secret_columns$column, sep = ".")
    parts <- c(parts, paste("colonnes de secret interdites:", paste(labels, collapse = ", ")))
  }
  if (nrow(report$unsafe_settings) > 0) {
    parts <- c(parts, paste("paramètres dangereux:", paste(report$unsafe_settings$setting_key, collapse = ", ")))
  }

  if (length(parts) == 0) return("aucune violation détaillée")
  paste(parts, collapse = "; ")
}

local_registry_assert_persistence_contract <- function(conn) {
  report <- local_registry_contract_report(conn)
  if (!isTRUE(report$ok)) {
    stop(
      "Contrat de persistance du registre local violé: ",
      local_registry_contract_message(report),
      call. = FALSE
    )
  }
  invisible(TRUE)
}
