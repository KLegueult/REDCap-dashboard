record_admin_import_batch <- function(conn, import_type, file_name, row_count,
                                      status = "success", message = "") {
  DBI::dbExecute(
    conn,
    "INSERT INTO admin_import_batches(import_type, file_name, imported_at, row_count, status, message)
     VALUES(?, ?, ?, ?, ?, ?)",
    params = list(import_type, basename(file_name), now_iso(), as.integer(row_count), status, message)
  )
  invisible(TRUE)
}

resolve_redcap_project_id <- function(conn, pid = NULL, redcap_project_id = NULL) {
  if (!is.null(redcap_project_id) && !is.na(redcap_project_id)) return(as.integer(redcap_project_id))
  if (is.null(pid) || is.na(pid) || !nzchar(pid)) stop("PID absent.", call. = FALSE)

  found <- DBI::dbGetQuery(conn, "SELECT id FROM redcap_projects WHERE pid = ? ORDER BY id LIMIT 2", params = list(pid))
  if (nrow(found) == 0) stop("Aucun projet REDCap connu pour le PID ", pid, ".", call. = FALSE)
  if (nrow(found) > 1) stop("PID ambigu: sélectionnez le projet REDCap explicitement.", call. = FALSE)
  found$id[[1]]
}

previous_quality_errors <- function(conn, redcap_project_id, before_date) {
  out <- DBI::dbGetQuery(
    conn,
    "SELECT active_errors FROM data_quality_snapshots
     WHERE redcap_project_id = ? AND snapshot_date < ?
     ORDER BY snapshot_date DESC, id DESC LIMIT 1",
    params = list(redcap_project_id, as.character(as.Date(before_date)))
  )
  if (nrow(out) == 0) 0L else as.integer(out$active_errors[[1]])
}

import_user_access_csv <- function(conn, path, redcap_project_id = NULL,
                                   snapshot_date = Sys.Date()) {
  data <- data.table::fread(path, encoding = "UTF-8")
  require_columns(data, c("username"))
  if (is.null(redcap_project_id)) require_columns(data, c("pid"))

  optional <- c("role_name", "is_admin", "has_sensitive_rights", "last_activity_date")
  for (col in optional) if (!col %in% names(data)) data[, (col) := NA_character_]

  for (i in seq_len(nrow(data))) {
    project_id <- resolve_redcap_project_id(conn, data$pid[[i]] %||% NULL, redcap_project_id)
    DBI::dbExecute(
      conn,
      "INSERT INTO user_access_snapshots(
        redcap_project_id, snapshot_date, username, role_name, is_admin,
        has_sensitive_rights, last_activity_date, source, created_at
      ) VALUES (?, ?, ?, ?, ?, ?, ?, 'csv', ?)",
      params = list(
        project_id, as.character(as.Date(snapshot_date)), data$username[[i]],
        data$role_name[[i]] %||% "", truthy_int(data$is_admin[[i]]),
        truthy_int(data$has_sensitive_rights[[i]]),
        as_iso_date(data$last_activity_date[[i]]), now_iso()
      )
    )
  }

  record_admin_import_batch(conn, "user_access", path, nrow(data))
  nrow(data)
}

import_data_quality_csv <- function(conn, path, redcap_project_id = NULL,
                                    snapshot_date = Sys.Date()) {
  data <- data.table::fread(path, encoding = "UTF-8")
  if (is.null(redcap_project_id)) require_columns(data, c("pid"))
  require_columns(data, c("active_errors"))

  if ("rule_count" %in% names(data)) {
    data[, rule_count_calc := as.integer(rule_count)]
  } else if ("rule_name" %in% names(data)) {
    data[, rule_count_calc := .N, by = if ("pid" %in% names(data)) "pid" else NULL]
  } else {
    data[, rule_count_calc := 1L]
  }

  if (!"new_errors" %in% names(data)) data[, new_errors := NA_integer_]
  if (!"resolved_errors" %in% names(data)) data[, resolved_errors := NA_integer_]

  if ("pid" %in% names(data)) {
    summary <- data[, .(
      rule_count = max(as.integer(rule_count_calc), na.rm = TRUE),
      active_errors = sum(as.integer(active_errors), na.rm = TRUE),
      new_errors = if (all(is.na(new_errors))) NA_integer_ else sum(as.integer(new_errors), na.rm = TRUE),
      resolved_errors = if (all(is.na(resolved_errors))) NA_integer_ else sum(as.integer(resolved_errors), na.rm = TRUE)
    ), by = pid]
  } else {
    summary <- data[, .(
      pid = NA_character_,
      rule_count = max(as.integer(rule_count_calc), na.rm = TRUE),
      active_errors = sum(as.integer(active_errors), na.rm = TRUE),
      new_errors = if (all(is.na(new_errors))) NA_integer_ else sum(as.integer(new_errors), na.rm = TRUE),
      resolved_errors = if (all(is.na(resolved_errors))) NA_integer_ else sum(as.integer(resolved_errors), na.rm = TRUE)
    )]
  }

  for (i in seq_len(nrow(summary))) {
    project_id <- resolve_redcap_project_id(conn, summary$pid[[i]], redcap_project_id)
    previous <- previous_quality_errors(conn, project_id, snapshot_date)
    new_errors <- summary$new_errors[[i]]
    resolved_errors <- summary$resolved_errors[[i]]
    if (is.na(new_errors)) new_errors <- max(as.integer(summary$active_errors[[i]]) - previous, 0L)
    if (is.na(resolved_errors)) resolved_errors <- max(previous - as.integer(summary$active_errors[[i]]), 0L)

    DBI::dbExecute(
      conn,
      "INSERT INTO data_quality_snapshots(
        redcap_project_id, snapshot_date, rule_count, active_errors,
        new_errors, resolved_errors, source, created_at
      ) VALUES (?, ?, ?, ?, ?, ?, 'csv', ?)",
      params = list(
        project_id, as.character(as.Date(snapshot_date)),
        as.integer(summary$rule_count[[i]]), as.integer(summary$active_errors[[i]]),
        as.integer(new_errors), as.integer(resolved_errors), now_iso()
      )
    )
  }

  record_admin_import_batch(conn, "data_quality", path, nrow(data))
  nrow(summary)
}

import_admin_csv <- function(conn, path, import_type, redcap_project_id = NULL,
                             snapshot_date = Sys.Date()) {
  if (import_type == "user_access") {
    return(import_user_access_csv(conn, path, redcap_project_id, snapshot_date))
  }
  if (import_type == "data_quality") {
    return(import_data_quality_csv(conn, path, redcap_project_id, snapshot_date))
  }
  stop("Type d'import inconnu: ", import_type, call. = FALSE)
}

