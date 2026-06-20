local_registry_sql_identifier <- function(x) {
  x <- as.character(x)
  if (length(x) != 1 || !grepl("^[A-Za-z_][A-Za-z0-9_]*$", x)) {
    stop("Identifiant SQL invalide pour le registre local.", call. = FALSE)
  }
  x
}

local_registry_snapshot_key <- function(alias, expression = alias, row_expression = paste0("s.", alias)) {
  alias <- local_registry_sql_identifier(alias)
  list(
    alias = alias,
    expression = as.character(expression),
    row_expression = as.character(row_expression)
  )
}

local_registry_snapshot_keys <- function(keys) {
  if (is.character(keys)) {
    return(lapply(keys, local_registry_snapshot_key))
  }
  lapply(keys, function(key) {
    if (is.character(key)) return(local_registry_snapshot_key(key))
    local_registry_snapshot_key(
      alias = key$alias,
      expression = key$expression %||% key$alias,
      row_expression = key$row_expression %||% paste0("s.", key$alias)
    )
  })
}

local_registry_latest_snapshot_rows <- function(conn, table, by,
                                                join_project = TRUE,
                                                marker = c("row", "date")) {
  table <- local_registry_sql_identifier(table)
  marker <- match.arg(marker)
  keys <- local_registry_snapshot_keys(by)
  if (length(keys) == 0) stop("Une clé métier est requise pour le snapshot.", call. = FALSE)

  key_select <- paste(
    vapply(keys, function(key) paste0(key$expression, " AS ", key$alias), character(1)),
    collapse = ", "
  )
  key_group <- paste(vapply(keys, `[[`, character(1), "expression"), collapse = ", ")
  key_join <- paste(
    vapply(keys, function(key) paste0("latest.", key$alias, " = ", key$row_expression), character(1)),
    collapse = " AND "
  )
  marker_select <- if (marker == "row") {
    "MAX(snapshot_date || printf('%010d', id)) AS snapshot_marker"
  } else {
    "MAX(snapshot_date) AS snapshot_marker"
  }
  marker_join <- if (marker == "row") {
    "latest.snapshot_marker = s.snapshot_date || printf('%010d', s.id)"
  } else {
    "latest.snapshot_marker = s.snapshot_date"
  }
  select_clause <- if (join_project) "s.*, p.dossier_id, p.pid" else "s.*"
  project_join <- if (join_project) "JOIN redcap_projects p ON p.id = s.redcap_project_id" else ""

  sql <- sprintf(
    "SELECT %s
     FROM %s s
     %s
     JOIN (
       SELECT %s, %s
       FROM %s
       GROUP BY %s
     ) latest
       ON %s
      AND %s",
    select_clause,
    table,
    project_join,
    key_select,
    marker_select,
    table,
    key_group,
    key_join,
    marker_join
  )
  data.table::as.data.table(DBI::dbGetQuery(conn, sql))
}

local_registry_latest_project_snapshots <- function(conn, table, by = "redcap_project_id") {
  local_registry_latest_snapshot_rows(conn, table, by = by, join_project = TRUE, marker = "row")
}

local_registry_latest_project_daily_snapshots <- function(conn, table) {
  local_registry_latest_snapshot_rows(
    conn,
    table,
    by = "redcap_project_id",
    join_project = TRUE,
    marker = "date"
  )
}

local_registry_snapshot_summary <- function(conn, table, redcap_project_id = NULL) {
  table <- local_registry_sql_identifier(table)
  redcap_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  where <- if (is.na(redcap_project_id)) "" else "WHERE redcap_project_id = ?"
  params <- if (is.na(redcap_project_id)) list() else list(redcap_project_id)

  sql <- sprintf(
    "SELECT snapshot_date, COUNT(*) AS rows
     FROM %s
     %s
     GROUP BY snapshot_date
     ORDER BY snapshot_date DESC
     LIMIT 1",
    table,
    where
  )
  latest <- if (length(params) == 0) {
    DBI::dbGetQuery(conn, sql)
  } else {
    DBI::dbGetQuery(conn, sql, params = params)
  }

  total_sql <- sprintf("SELECT COUNT(*) AS total_rows FROM %s %s", table, where)
  total <- if (length(params) == 0) {
    DBI::dbGetQuery(conn, total_sql)
  } else {
    DBI::dbGetQuery(conn, total_sql, params = params)
  }

  list(
    snapshot_date = if (nrow(latest) == 0) NA_character_ else latest$snapshot_date[[1]] %||% NA_character_,
    rows = if (nrow(latest) == 0) 0L else as.integer(latest$rows[[1]] %||% 0L),
    total_rows = as.integer(total$total_rows[[1]] %||% 0L)
  )
}

latest_inclusion_snapshots <- function(conn) {
  local_registry_latest_snapshot_rows(
    conn,
    "inclusion_snapshots",
    by = "dossier_id",
    join_project = FALSE,
    marker = "row"
  )
}

latest_quality_snapshots <- function(conn) {
  local_registry_latest_project_snapshots(conn, "data_quality_snapshots")
}

latest_project_info_snapshots <- function(conn) {
  local_registry_latest_project_snapshots(conn, "project_info_snapshots")
}

latest_form_snapshots <- function(conn) {
  local_registry_latest_project_snapshots(conn, "form_snapshots", by = c("redcap_project_id", "form_name"))
}

latest_user_snapshots <- function(conn) {
  local_registry_latest_project_snapshots(conn, "user_snapshots", by = c("redcap_project_id", "username"))
}

latest_record_metric_snapshots <- function(conn) {
  local_registry_latest_project_snapshots(conn, "record_metric_snapshots")
}

latest_log_activity_snapshots <- function(conn) {
  local_registry_latest_project_snapshots(conn, "log_activity_snapshots")
}

latest_inclusion_daily_snapshots <- function(conn) {
  local_registry_latest_project_daily_snapshots(conn, "inclusion_daily_snapshots")
}

latest_form_activity_daily_snapshots <- function(conn) {
  local_registry_latest_project_daily_snapshots(conn, "form_activity_daily_snapshots")
}

latest_user_activity_daily_snapshots <- function(conn) {
  local_registry_latest_project_daily_snapshots(conn, "user_activity_daily_snapshots")
}

latest_api_capability_snapshots <- function(conn) {
  local_registry_latest_project_snapshots(
    conn,
    "api_capability_snapshots",
    by = c("redcap_project_id", "endpoint_name")
  )
}

latest_metadata_field_snapshots <- function(conn) {
  local_registry_latest_project_snapshots(
    conn,
    "metadata_field_snapshots",
    by = c("redcap_project_id", "field_name")
  )
}

latest_arm_snapshots <- function(conn) {
  local_registry_latest_project_snapshots(
    conn,
    "arm_snapshots",
    by = list(
      local_registry_snapshot_key(
        "redcap_project_id",
        expression = "redcap_project_id",
        row_expression = "s.redcap_project_id"
      ),
      local_registry_snapshot_key(
        "arm_key",
        expression = "IFNULL(CAST(arm_num AS TEXT), '')",
        row_expression = "IFNULL(CAST(s.arm_num AS TEXT), '')"
      )
    )
  )
}

latest_event_snapshots <- function(conn) {
  local_registry_latest_project_snapshots(
    conn,
    "event_snapshots",
    by = list(
      local_registry_snapshot_key(
        "redcap_project_id",
        expression = "redcap_project_id",
        row_expression = "s.redcap_project_id"
      ),
      local_registry_snapshot_key(
        "event_key",
        expression = "IFNULL(unique_event_name, event_name)",
        row_expression = "IFNULL(s.unique_event_name, s.event_name)"
      )
    )
  )
}

latest_dag_snapshots <- function(conn) {
  local_registry_latest_project_snapshots(
    conn,
    "dag_snapshots",
    by = list(
      local_registry_snapshot_key(
        "redcap_project_id",
        expression = "redcap_project_id",
        row_expression = "s.redcap_project_id"
      ),
      local_registry_snapshot_key(
        "dag_key",
        expression = "IFNULL(unique_group_name, '')",
        row_expression = "IFNULL(s.unique_group_name, '')"
      )
    )
  )
}

latest_role_snapshots <- function(conn) {
  local_registry_latest_project_snapshots(
    conn,
    "role_snapshots",
    by = c("redcap_project_id", "unique_role_name")
  )
}
