redcap_project_credentials <- function(conn, redcap_project_id, service = "redcap-dashboard",
                                       token_provider = get_redcap_token) {
  project <- DBI::dbGetQuery(
    conn,
    "SELECT id, dossier_id, pid, redcap_url, token_key_name
     FROM redcap_projects WHERE id = ?",
    params = list(as.integer(redcap_project_id))
  )
  if (nrow(project) != 1) stop("Projet REDCap introuvable.", call. = FALSE)

  endpoint <- trimws(project$redcap_url[[1]] %||% "")
  if (!nzchar(endpoint)) endpoint <- trimws(get_setting(conn, "redcap_api_endpoint", "") %||% "")

  token_key <- trimws(project$token_key_name[[1]] %||% "")
  if (!nzchar(token_key)) token_key <- trimws(get_setting(conn, "redcap_token_key_name", "") %||% "")

  if (!nzchar(endpoint)) stop("Endpoint API REDCap manquant pour le PID ", project$pid[[1]], ".", call. = FALSE)
  if (!nzchar(token_key)) stop("Nom de clé token manquant pour le PID ", project$pid[[1]], ".", call. = FALSE)

  token <- token_provider(token_key, service = service)
  list(project = project, endpoint = endpoint, token_key = token_key, token = token)
}

endpoint_status <- function(result) {
  if (isTRUE(result$ok)) return("ok")
  text <- paste(result$error %||% "", result$text %||% "")
  if (!is.na(result$status %||% NA_integer_) && result$status %in% c(401L, 403L)) return("refuse")
  if (grepl("permission|privilege|not authorized|forbidden|refus|unauthorized", text, ignore.case = TRUE)) return("refuse")
  "erreur"
}

record_api_capability <- function(conn, redcap_project_id, endpoint_name, result,
                                  snapshot_date = Sys.Date()) {
  DBI::dbExecute(
    conn,
    "INSERT INTO api_capability_snapshots(
      redcap_project_id, snapshot_date, endpoint_name, status,
      http_status, message, created_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?)",
    params = list(
      redcap_project_id,
      as.character(as.Date(snapshot_date)),
      endpoint_name,
      endpoint_status(result),
      as.integer(result$status %||% NA_integer_),
      substr(result$error %||% "", 1, 500),
      now_iso()
    )
  )
  invisible(TRUE)
}

as_dt <- function(x) {
  if (is.null(x)) return(data.table::data.table())
  if (is.data.frame(x)) return(data.table::as.data.table(x))
  if (is.list(x) && length(x) == 0) return(data.table::data.table())
  data.table::as.data.table(x)
}

get_col <- function(dt, names, default = NA_character_) {
  for (nm in names) {
    if (nm %in% names(dt)) return(dt[[nm]])
  }
  rep(default, nrow(dt))
}

collapse_forms <- function(x) {
  if (is.null(x)) return(NA_character_)
  if (is.character(x) || is.numeric(x) || is.logical(x)) return(paste(as.character(x), collapse = ","))
  if (is.list(x)) return(paste(names(x), collapse = ","))
  NA_character_
}

parse_log_dates <- function(logs, fallback_date = Sys.Date()) {
  raw <- as.character(get_col(logs, c("timestamp", "datetime", "event_time", "log_time", "date", "time"), NA_character_))
  out <- suppressWarnings(as.Date(substr(raw, 1, 10)))
  out[is.na(out)] <- as.Date(fallback_date)
  out
}

log_text <- function(logs) {
  cols <- c("action", "details", "description", "message", "item", "field_name", "changes")
  pieces <- lapply(cols, function(col) as.character(get_col(logs, col, "")))
  tolower(trimws(do.call(paste, c(pieces, sep = " "))))
}

extract_form_from_log <- function(text, known_forms = character()) {
  known_forms <- unique(known_forms[!is.na(known_forms) & nzchar(known_forms)])
  vapply(text, function(one) {
    hit <- regmatches(one, regexpr("[A-Za-z0-9_]+_complete", one, perl = TRUE))
    if (length(hit) == 1 && nzchar(hit)) {
      return(sub("_complete$", "", hit))
    }
    matched <- known_forms[vapply(known_forms, function(form) {
      grepl(tolower(form), one, fixed = TRUE)
    }, logical(1))]
    if (length(matched) > 0) matched[[1]] else "Non attribué"
  }, character(1), USE.NAMES = FALSE)
}

insert_aggregate_rows <- function(conn, table, rows, columns) {
  if (nrow(rows) == 0) return(invisible(FALSE))
  placeholders <- paste(rep("?", length(columns)), collapse = ", ")
  sql <- sprintf(
    "INSERT INTO %s(%s) VALUES (%s)",
    table,
    paste(columns, collapse = ", "),
    placeholders
  )
  for (i in seq_len(nrow(rows))) {
    DBI::dbExecute(conn, sql, params = unname(as.list(rows[i, ..columns])))
  }
  invisible(TRUE)
}

store_project_info_snapshot <- function(conn, redcap_project_id, project, version_result,
                                        project_result, arms_result, events_result,
                                        instruments_result, repeating_result,
                                        dags_result = NULL,
                                        snapshot_date = Sys.Date()) {
  info <- project_result$data
  if (!isTRUE(project_result$ok) || is.null(info)) return(invisible(FALSE))
  if (is.data.frame(info) && nrow(info) > 0) info <- as.list(info[1, , drop = TRUE])

  version <- if (isTRUE(version_result$ok)) trimws(version_result$data %||% version_result$text %||% "") else NA_character_
  instruments <- as_dt(instruments_result$data)
  events <- as_dt(events_result$data)
  arms <- as_dt(arms_result$data)
  repeating <- as_dt(repeating_result$data)
  dags <- if (is.null(dags_result)) data.table::data.table() else as_dt(dags_result$data)

  project_status <- NA_character_
  in_prod <- suppressWarnings(as.integer(info$in_production %||% NA_integer_))
  if (!is.na(in_prod)) project_status <- c("Développement", "Production", "Analyse", "Terminé")[in_prod + 1L] %||% NA_character_
  has_repeating <- truthy_int(info$has_repeating_instruments_or_events %||% FALSE) == 1L || nrow(repeating) > 0

  DBI::dbExecute(
    conn,
    "INSERT INTO project_info_snapshots(
      redcap_project_id, snapshot_date, project_title, redcap_version,
      project_status, purpose, creation_time, production_time,
      pi_name, pi_email, is_longitudinal, surveys_enabled,
      scheduling_enabled, randomization_enabled, repeating_enabled,
      instrument_count, event_count, arm_count, dag_count, created_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(
      redcap_project_id,
      as.character(as.Date(snapshot_date)),
      info$project_title %||% NA_character_,
      version,
      project_status,
      as.character(info$purpose %||% NA_character_),
      as.character(info$creation_time %||% NA_character_),
      as.character(info$production_time %||% NA_character_),
      trimws(paste(info$project_pi_firstname %||% "", info$project_pi_lastname %||% "")),
      info$project_pi_email %||% NA_character_,
      truthy_int(info$is_longitudinal %||% FALSE),
      truthy_int(info$surveys_enabled %||% FALSE),
      truthy_int(info$scheduling_enabled %||% FALSE),
      truthy_int(info$randomization_enabled %||% FALSE),
      truthy_int(has_repeating),
      nrow(instruments),
      nrow(events),
      nrow(arms),
      nrow(dags),
      now_iso()
    )
  )
  invisible(TRUE)
}

store_arm_event_snapshots <- function(conn, redcap_project_id, arms_result,
                                      events_result, snapshot_date = Sys.Date()) {
  snapshot_date <- as.character(as.Date(snapshot_date))
  arms <- as_dt(arms_result$data)

  if (isTRUE(arms_result$ok)) {
    DBI::dbExecute(
      conn,
      "DELETE FROM arm_snapshots WHERE redcap_project_id = ? AND snapshot_date = ?",
      params = list(redcap_project_id, snapshot_date)
    )

    if (nrow(arms) > 0) {
      arm_rows <- data.table::data.table(
        redcap_project_id = as.integer(redcap_project_id),
        snapshot_date = snapshot_date,
        arm_num = suppressWarnings(as.integer(get_col(arms, c("arm_num", "arm_number"), NA_integer_))),
        arm_name = as.character(get_col(arms, c("name", "arm_name"), NA_character_)),
        created_at = now_iso()
      )
      insert_aggregate_rows(
        conn,
        "arm_snapshots",
        arm_rows,
        c("redcap_project_id", "snapshot_date", "arm_num", "arm_name", "created_at")
      )
    }
  }

  if (!isTRUE(events_result$ok)) return(invisible(TRUE))

  DBI::dbExecute(
    conn,
    "DELETE FROM event_snapshots WHERE redcap_project_id = ? AND snapshot_date = ?",
    params = list(redcap_project_id, snapshot_date)
  )

  events <- as_dt(events_result$data)
  if (nrow(events) == 0) return(invisible(TRUE))

  arm_names <- if (nrow(arms) > 0) {
    arm_nums <- as.character(suppressWarnings(as.integer(get_col(arms, c("arm_num", "arm_number"), NA_integer_))))
    stats::setNames(as.character(get_col(arms, c("name", "arm_name"), NA_character_)), arm_nums)
  } else {
    character()
  }
  event_arm_num <- suppressWarnings(as.integer(get_col(events, c("arm_num", "arm_number"), NA_integer_)))
  event_rows <- data.table::data.table(
    redcap_project_id = as.integer(redcap_project_id),
    snapshot_date = snapshot_date,
    event_name = as.character(get_col(events, "event_name", NA_character_)),
    unique_event_name = as.character(get_col(events, "unique_event_name", NA_character_)),
    arm_num = event_arm_num,
    arm_name = vapply(as.character(event_arm_num), function(arm_num) {
      named_lookup(arm_names, arm_num, NA_character_)
    }, character(1)),
    custom_event_label = as.character(get_col(events, c("custom_event_label", "custom_event_name"), NA_character_)),
    created_at = now_iso()
  )
  insert_aggregate_rows(
    conn,
    "event_snapshots",
    event_rows,
    c(
      "redcap_project_id", "snapshot_date", "event_name", "unique_event_name",
      "arm_num", "arm_name", "custom_event_label", "created_at"
    )
  )
  invisible(TRUE)
}

store_metadata_snapshots <- function(conn, redcap_project_id, metadata_result,
                                     records = NULL, repeating_result = NULL,
                                     snapshot_date = Sys.Date()) {
  if (!isTRUE(metadata_result$ok)) return(invisible(FALSE))
  metadata <- as_dt(metadata_result$data)
  if (nrow(metadata) == 0) return(invisible(FALSE))

  metadata[, field_name := as.character(get_col(.SD, "field_name"))]
  metadata[, form_name := as.character(get_col(.SD, "form_name"))]
  metadata[, field_type := as.character(get_col(.SD, "field_type"))]
  metadata[, field_label := as.character(get_col(.SD, "field_label"))]
  metadata[, field_note := as.character(get_col(.SD, "field_note"))]
  metadata[, field_annotation := as.character(get_col(.SD, "field_annotation"))]
  metadata[, section_header := as.character(get_col(.SD, "section_header"))]
  metadata[, choices := as.character(get_col(.SD, "select_choices_or_calculations"))]
  metadata[, validation_type := as.character(get_col(.SD, "text_validation_type_or_show_slider_number"))]
  metadata[, validation_min := as.character(get_col(.SD, "text_validation_min"))]
  metadata[, validation_max := as.character(get_col(.SD, "text_validation_max"))]
  metadata[, branching_logic := as.character(get_col(.SD, "branching_logic"))]
  metadata[, required_field := as.character(get_col(.SD, "required_field"))]
  metadata[, identifier := as.character(get_col(.SD, "identifier"))]
  metadata[, matrix_group_name := as.character(get_col(.SD, "matrix_group_name"))]
  metadata[, question_number := as.character(get_col(.SD, "question_number"))]

  for (i in seq_len(nrow(metadata))) {
    DBI::dbExecute(
      conn,
      "INSERT INTO metadata_field_snapshots(
        redcap_project_id, snapshot_date, field_name, form_name, field_type,
        field_label, field_note, field_annotation, section_header,
        required_field, identifier, branching_logic, validation_type,
        validation_min, validation_max, choices, matrix_group_name,
        question_number, is_file, is_calc, created_at
      ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      params = list(
        redcap_project_id, as.character(as.Date(snapshot_date)),
        metadata$field_name[[i]], metadata$form_name[[i]], metadata$field_type[[i]],
        metadata$field_label[[i]], metadata$field_note[[i]],
        metadata$field_annotation[[i]], metadata$section_header[[i]],
        truthy_int(metadata$required_field[[i]]),
        truthy_int(metadata$identifier[[i]]), metadata$branching_logic[[i]],
        metadata$validation_type[[i]], metadata$validation_min[[i]],
        metadata$validation_max[[i]], metadata$choices[[i]],
        metadata$matrix_group_name[[i]], metadata$question_number[[i]],
        truthy_int(metadata$field_type[[i]] == "file"),
        truthy_int(metadata$field_type[[i]] == "calc"),
        now_iso()
      )
    )
  }

  records_dt <- as_dt(records)
  repeating_dt <- as_dt(repeating_result$data)
  repeating_forms <- unique(as.character(get_col(repeating_dt, c("form_name", "redcap_repeat_instrument"), "")))
  repeating_forms <- repeating_forms[nzchar(repeating_forms)]

  forms <- unique(metadata$form_name)
  forms <- forms[!is.na(forms) & nzchar(forms)]
  for (form in forms) {
    fields <- metadata$form_name == form
    completion_col <- paste0(form, "_complete")
    complete_count <- incomplete_count <- records_with_data <- NA_integer_
    status_incomplete_count <- status_unverified_count <- status_complete_count <- status_missing_count <- NA_integer_
    pct_complete <- NA_real_

    if (nrow(records_dt) > 0) {
      form_fields <- intersect(metadata$field_name[fields], names(records_dt))
      if (completion_col %in% names(records_dt)) {
        values <- trimws(as.character(records_dt[[completion_col]]))
        denominator <- sum(!is.na(values) & nzchar(values))
        status_incomplete_count <- sum(values == "0", na.rm = TRUE)
        status_unverified_count <- sum(values == "1", na.rm = TRUE)
        status_complete_count <- sum(values == "2", na.rm = TRUE)
        status_missing_count <- sum(is.na(values) | !nzchar(values), na.rm = TRUE)
        complete_count <- status_complete_count
        incomplete_count <- status_incomplete_count + status_unverified_count
        pct_complete <- if (denominator > 0) round(100 * complete_count / denominator, 1) else NA_real_
      }
      if (length(form_fields) > 0) {
        non_empty <- Reduce(`|`, lapply(records_dt[, form_fields, with = FALSE], function(x) {
          !is.na(x) & nzchar(trimws(as.character(x)))
        }))
        records_with_data <- sum(non_empty, na.rm = TRUE)
      }
    }

    DBI::dbExecute(
      conn,
      "INSERT INTO form_snapshots(
        redcap_project_id, snapshot_date, form_name, field_count,
        required_count, identifier_count, file_field_count, calc_field_count,
        is_repeating, completion_column, complete_count, incomplete_count,
        status_incomplete_count, status_unverified_count, status_complete_count,
        status_missing_count, pct_complete, records_with_data, created_at
      ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      params = list(
        redcap_project_id, as.character(as.Date(snapshot_date)), form,
        sum(fields), sum(metadata$required_field[fields] %in% c("y", "1", "TRUE", "true"), na.rm = TRUE),
        sum(metadata$identifier[fields] %in% c("y", "1", "TRUE", "true"), na.rm = TRUE),
        sum(metadata$field_type[fields] == "file", na.rm = TRUE),
        sum(metadata$field_type[fields] == "calc", na.rm = TRUE),
        truthy_int(form %in% repeating_forms),
        if (completion_col %in% names(records_dt)) completion_col else NA_character_,
        complete_count, incomplete_count, status_incomplete_count, status_unverified_count,
        status_complete_count, status_missing_count, pct_complete, records_with_data,
        now_iso()
      )
    )
  }

  invisible(TRUE)
}

store_dag_snapshots <- function(conn, redcap_project_id, dags_result, snapshot_date = Sys.Date()) {
  if (!isTRUE(dags_result$ok)) return(invisible(FALSE))
  dags <- as_dt(dags_result$data)
  if (nrow(dags) == 0) return(invisible(TRUE))
  for (i in seq_len(nrow(dags))) {
    DBI::dbExecute(
      conn,
      "INSERT INTO dag_snapshots(
        redcap_project_id, snapshot_date, unique_group_name,
        data_access_group_name, data_access_group_id, created_at
      ) VALUES (?, ?, ?, ?, ?, ?)",
      params = list(
        redcap_project_id, as.character(as.Date(snapshot_date)),
        get_col(dags[i], "unique_group_name")[[1]],
        get_col(dags[i], "data_access_group_name")[[1]],
        suppressWarnings(as.integer(get_col(dags[i], "data_access_group_id")[[1]])),
        now_iso()
      )
    )
  }
  invisible(TRUE)
}

store_role_snapshots <- function(conn, redcap_project_id, roles_result, snapshot_date = Sys.Date()) {
  if (!isTRUE(roles_result$ok)) return(invisible(FALSE))
  roles <- as_dt(roles_result$data)
  if (nrow(roles) == 0) return(invisible(TRUE))
  for (i in seq_len(nrow(roles))) {
    data_export_tool <- suppressWarnings(as.integer(get_col(roles[i], "data_export_tool", 0)[[1]]))
    if (is.na(data_export_tool)) data_export_tool <- 0L
    DBI::dbExecute(
      conn,
      "INSERT INTO role_snapshots(
        redcap_project_id, snapshot_date, unique_role_name, role_label,
        data_export_tool, user_rights, design, api_export, api_import,
        record_delete, logging, data_quality_execute, forms_json, created_at
      ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      params = list(
        redcap_project_id, as.character(as.Date(snapshot_date)),
        get_col(roles[i], "unique_role_name")[[1]],
        get_col(roles[i], "role_label")[[1]],
        data_export_tool,
        truthy_int(get_col(roles[i], c("user_rights", "user_right"), 0)[[1]]),
        truthy_int(get_col(roles[i], "design", 0)[[1]]),
        truthy_int(get_col(roles[i], "api_export", 0)[[1]]),
        truthy_int(get_col(roles[i], "api_import", 0)[[1]]),
        truthy_int(get_col(roles[i], "record_delete", 0)[[1]]),
        truthy_int(get_col(roles[i], "logging", 0)[[1]]),
        truthy_int(get_col(roles[i], c("data_quality_execute", "data_quality"), 0)[[1]]),
        jsonlite::toJSON(if ("forms" %in% names(roles)) roles$forms[[i]] %||% list() else list(), auto_unbox = TRUE),
        now_iso()
      )
    )
  }
  invisible(TRUE)
}

store_user_snapshots <- function(conn, redcap_project_id, users_result, roles_result,
                                 mapping_result, dags_result, snapshot_date = Sys.Date()) {
  if (!isTRUE(users_result$ok)) return(invisible(FALSE))
  users <- as_dt(users_result$data)
  roles <- as_dt(roles_result$data)
  mapping <- as_dt(mapping_result$data)
  dags <- as_dt(dags_result$data)
  if (nrow(users) == 0) return(invisible(TRUE))

  role_labels <- if (nrow(roles) > 0 && all(c("unique_role_name", "role_label") %in% names(roles))) {
    stats::setNames(as.character(roles$role_label), as.character(roles$unique_role_name))
  } else character()

  user_roles <- if (nrow(mapping) > 0 && all(c("username", "unique_role_name") %in% names(mapping))) {
    stats::setNames(as.character(mapping$unique_role_name), as.character(mapping$username))
  } else character()

  dag_labels <- if (nrow(dags) > 0 && all(c("unique_group_name", "data_access_group_name") %in% names(dags))) {
    stats::setNames(as.character(dags$data_access_group_name), as.character(dags$unique_group_name))
  } else character()

  for (i in seq_len(nrow(users))) {
    username <- as.character(get_col(users[i], c("username", "user_name"), "")[[1]])
    role_name <- named_lookup(user_roles, username, get_col(users[i], c("unique_role_name", "role_name"), NA_character_)[[1]])
    role_label <- named_lookup(role_labels, role_name, NA_character_)
    dag_name <- get_col(users[i], c("data_access_group", "dag", "unique_group_name"), NA_character_)[[1]]
    dag_label <- named_lookup(dag_labels, dag_name, dag_name)
    data_export <- suppressWarnings(as.integer(get_col(users[i], c("data_export", "data_export_tool", "export_tool"), 0)[[1]]))
    if (is.na(data_export)) data_export <- 0L
    design <- truthy_int(get_col(users[i], "design", 0)[[1]])
    user_rights <- truthy_int(get_col(users[i], c("user_rights", "user_right"), 0)[[1]])
    api_export <- truthy_int(get_col(users[i], "api_export", 0)[[1]])
    api_import <- truthy_int(get_col(users[i], "api_import", 0)[[1]])
    record_delete <- truthy_int(get_col(users[i], "record_delete", 0)[[1]])
    logging <- truthy_int(get_col(users[i], "logging", 0)[[1]])
    data_quality_execute <- truthy_int(get_col(users[i], c("data_quality_execute", "data_quality"), 0)[[1]])
    forms <- if ("forms" %in% names(users)) users$forms[[i]] %||% list() else list()
    direct_forms <- if (is.list(forms)) length(forms) else 0L
    has_role <- !is.na(role_name) && nzchar(role_name)
    permission_type <- if (has_role) "role" else if (direct_forms > 0) "direct" else "none"
    has_sensitive_rights <- data_export >= 2L ||
      design == 1L ||
      user_rights == 1L ||
      api_export == 1L ||
      api_import == 1L ||
      record_delete == 1L

    DBI::dbExecute(
      conn,
      "INSERT INTO user_snapshots(
        redcap_project_id, snapshot_date, username, firstname, lastname,
        email, expiration, unique_role_name, role_label, permission_type,
        dag_unique_name, dag_label, data_export, direct_form_count,
        has_sensitive_rights, design, user_rights, api_export, api_import,
        record_delete, logging, data_quality_execute, created_at
      ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      params = list(
        redcap_project_id, as.character(as.Date(snapshot_date)), username,
        get_col(users[i], c("firstname", "user_firstname"), NA_character_)[[1]],
        get_col(users[i], c("lastname", "user_lastname"), NA_character_)[[1]],
        get_col(users[i], c("email", "user_email"), NA_character_)[[1]],
        get_col(users[i], c("expiration", "user_expiration", "expiration_date"), NA_character_)[[1]],
        role_name, role_label, permission_type, dag_name, dag_label,
        data_export, direct_forms, truthy_int(has_sensitive_rights),
        design, user_rights, api_export, api_import, record_delete,
        logging, data_quality_execute, now_iso()
      )
    )

    if (!is.na(role_name) && nzchar(role_name)) {
      DBI::dbExecute(
        conn,
        "INSERT INTO user_role_snapshots(
          redcap_project_id, snapshot_date, username, unique_role_name, role_label, created_at
        ) VALUES (?, ?, ?, ?, ?, ?)",
        params = list(redcap_project_id, as.character(as.Date(snapshot_date)), username, role_name, role_label, now_iso())
      )
    }
  }
  invisible(TRUE)
}

store_record_metrics <- function(conn, redcap_project_id, records_result,
                                 logs_result = NULL, snapshot_date = Sys.Date()) {
  if (!isTRUE(records_result$ok)) return(invisible(FALSE))
  records <- as_dt(records_result$data)

  id_field <- if (ncol(records) > 0) names(records)[[1]] else NA_character_
  total_records <- if (nrow(records) > 0 && !is.na(id_field)) {
    data.table::uniqueN(records[[id_field]], na.rm = TRUE)
  } else {
    0L
  }
  dag_count <- if ("redcap_data_access_group" %in% names(records)) data.table::uniqueN(records$redcap_data_access_group[!is.na(records$redcap_data_access_group) & nzchar(records$redcap_data_access_group)]) else 0L
  event_count <- if ("redcap_event_name" %in% names(records)) data.table::uniqueN(records$redcap_event_name[!is.na(records$redcap_event_name) & nzchar(records$redcap_event_name)]) else 0L
  repeat_count <- if ("redcap_repeat_instrument" %in% names(records)) data.table::uniqueN(records$redcap_repeat_instrument[!is.na(records$redcap_repeat_instrument) & nzchar(records$redcap_repeat_instrument)]) else 0L

  DBI::dbExecute(
    conn,
    "INSERT INTO record_metric_snapshots(
      redcap_project_id, snapshot_date, total_records, total_rows,
      dag_count, event_count, repeating_instrument_count, created_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(
      redcap_project_id, as.character(as.Date(snapshot_date)), total_records,
      nrow(records), dag_count, event_count, repeat_count, now_iso()
    )
  )

  if (ncol(records) > 0) update_inclusion_snapshots_from_records(conn, redcap_project_id, records, snapshot_date)
  invisible(TRUE)
}

update_inclusion_snapshots_from_records <- function(conn, redcap_project_id, records,
                                                   snapshot_date = Sys.Date()) {
  rules <- DBI::dbGetQuery(
    conn,
    "SELECT id, dossier_id, date_field FROM inclusion_rules
     WHERE redcap_project_id = ? AND active = 1",
    params = list(redcap_project_id)
  )
  if (nrow(rules) == 0) return(invisible(FALSE))
  DBI::dbExecute(
    conn,
    "DELETE FROM inclusion_daily_snapshots WHERE redcap_project_id = ? AND snapshot_date = ?",
    params = list(redcap_project_id, as.character(as.Date(snapshot_date)))
  )
  for (i in seq_len(nrow(rules))) {
    date_field <- rules$date_field[[i]]
    if (!date_field %in% names(records)) next
    dates <- suppressWarnings(as.Date(records[[date_field]]))
    ref_date <- as.Date(snapshot_date)
    included_7_days <- sum(!is.na(dates) & dates >= ref_date - 6 & dates <= ref_date)
    included_30_days <- sum(!is.na(dates) & dates >= ref_date - 29 & dates <= ref_date)
    daily <- data.table::data.table(inclusion_date = dates[!is.na(dates)])
    if (nrow(daily) > 0) {
      daily <- daily[, .(included_count = .N), by = inclusion_date][order(inclusion_date)]
      daily[, redcap_project_id := as.integer(redcap_project_id)]
      daily[, snapshot_date := as.character(as.Date(snapshot_date))]
      daily[, inclusion_date := as.character(inclusion_date)]
      daily[, created_at := now_iso()]
      insert_aggregate_rows(
        conn,
        "inclusion_daily_snapshots",
        daily,
        c("redcap_project_id", "snapshot_date", "inclusion_date", "included_count", "created_at")
      )
    }
    add_inclusion_snapshot(
      conn,
      dossier_id = rules$dossier_id[[i]],
      redcap_project_id = redcap_project_id,
      snapshot_date = snapshot_date,
      included_count = sum(!is.na(dates)),
      last_inclusion_date = if (all(is.na(dates))) NA_character_ else max(dates, na.rm = TRUE),
      records_evaluated = nrow(records),
      included_7_days = included_7_days,
      included_30_days = included_30_days,
      daily_rate_30_days = round(included_30_days / 30, 2),
      source = "api"
    )
  }
  invisible(TRUE)
}

store_form_activity_daily <- function(conn, redcap_project_id, logs_result,
                                      metadata_result = NULL,
                                      snapshot_date = Sys.Date()) {
  if (!isTRUE(logs_result$ok)) return(invisible(FALSE))
  logs <- as_dt(logs_result$data)
  DBI::dbExecute(
    conn,
    "DELETE FROM form_activity_daily_snapshots WHERE redcap_project_id = ? AND snapshot_date = ?",
    params = list(redcap_project_id, as.character(as.Date(snapshot_date)))
  )
  if (nrow(logs) == 0) return(invisible(TRUE))

  metadata <- if (is.null(metadata_result)) data.table::data.table() else as_dt(metadata_result$data)
  known_forms <- if ("form_name" %in% names(metadata)) unique(as.character(metadata$form_name)) else character()
  text <- log_text(logs)
  unlock_events <- grepl("unlock|unlocked|déverrou|deverrou", text, ignore.case = TRUE)
  lock_events <- grepl("lock|locked|verrou", text, ignore.case = TRUE) & !unlock_events
  completion_events <- grepl("_complete|complete|completed|complété|complete form", text, ignore.case = TRUE)
  keep <- completion_events | lock_events | unlock_events
  if (!any(keep)) return(invisible(TRUE))

  activity <- data.table::data.table(
    activity_date = parse_log_dates(logs, snapshot_date),
    form_name = extract_form_from_log(text, known_forms),
    completion_events = as.integer(completion_events),
    lock_events = as.integer(lock_events),
    unlock_events = as.integer(unlock_events)
  )[keep]
  activity <- activity[, .(
    completion_events = sum(completion_events, na.rm = TRUE),
    lock_events = sum(lock_events, na.rm = TRUE),
    unlock_events = sum(unlock_events, na.rm = TRUE)
  ), by = .(activity_date, form_name)]
  activity[, redcap_project_id := as.integer(redcap_project_id)]
  activity[, snapshot_date := as.character(as.Date(snapshot_date))]
  activity[, activity_date := as.character(activity_date)]
  activity[, created_at := now_iso()]

  insert_aggregate_rows(
    conn,
    "form_activity_daily_snapshots",
    activity,
    c(
      "redcap_project_id", "snapshot_date", "activity_date", "form_name",
      "completion_events", "lock_events", "unlock_events", "created_at"
    )
  )
}

is_record_creation_log <- function(text) {
  creation_patterns <- c(
    "create[sd]?\\s+(a\\s+)?record",
    "record\\s+(was\\s+)?create[sd]?",
    "new\\s+record",
    "add(ed)?\\s+(a\\s+)?record",
    "création\\s+d['’ ]?un\\s+enregistrement",
    "enregistrement\\s+créé"
  )
  created <- Reduce(`|`, lapply(creation_patterns, grepl, x = text, ignore.case = TRUE, perl = TRUE))
  excluded <- grepl(
    "delete|deleted|remove|removed|export|user|role|rights|permission|dag|field|form|survey",
    text,
    ignore.case = TRUE
  )
  created & !excluded
}

store_user_activity_daily <- function(conn, redcap_project_id, logs_result,
                                      snapshot_date = Sys.Date()) {
  if (!isTRUE(logs_result$ok)) return(invisible(FALSE))
  logs <- as_dt(logs_result$data)
  DBI::dbExecute(
    conn,
    "DELETE FROM user_activity_daily_snapshots WHERE redcap_project_id = ? AND snapshot_date = ?",
    params = list(redcap_project_id, as.character(as.Date(snapshot_date)))
  )
  if (nrow(logs) == 0) return(invisible(TRUE))

  username <- as.character(get_col(logs, c("username", "user"), ""))
  text <- log_text(logs)
  activity_date <- parse_log_dates(logs, snapshot_date)
  unlock_events <- grepl("unlock|unlocked|déverrou|deverrou", text, ignore.case = TRUE)
  lock_events <- grepl("lock|locked|verrou", text, ignore.case = TRUE) & !unlock_events
  completion_events <- grepl("_complete|complete|completed|complété|complete form", text, ignore.case = TRUE)
  login_events <- grepl("login|log in|connexion|connecté|connected", text, ignore.case = TRUE)
  record_creation_events <- is_record_creation_log(text)

  activity <- data.table::data.table(
    activity_date = activity_date,
    username = username,
    login_count = as.integer(login_events),
    activity_count = 1L,
    inclusion_count = as.integer(record_creation_events),
    completion_events = as.integer(completion_events),
    lock_events = as.integer(lock_events),
    unlock_events = as.integer(unlock_events)
  )[!is.na(username) & nzchar(username)]

  if (nrow(activity) > 0) {
    activity <- activity[, .(
      login_count = sum(login_count, na.rm = TRUE),
      activity_count = sum(activity_count, na.rm = TRUE),
      inclusion_count = sum(inclusion_count, na.rm = TRUE),
      completion_events = sum(completion_events, na.rm = TRUE),
      lock_events = sum(lock_events, na.rm = TRUE),
      unlock_events = sum(unlock_events, na.rm = TRUE)
    ), by = .(activity_date, username)]
  }

  if (nrow(activity) == 0) return(invisible(TRUE))
  activity <- activity[, .(
    login_count = sum(login_count, na.rm = TRUE),
    activity_count = sum(activity_count, na.rm = TRUE),
    inclusion_count = sum(inclusion_count, na.rm = TRUE),
    completion_events = sum(completion_events, na.rm = TRUE),
    lock_events = sum(lock_events, na.rm = TRUE),
    unlock_events = sum(unlock_events, na.rm = TRUE)
  ), by = .(activity_date, username)]
  activity[, redcap_project_id := as.integer(redcap_project_id)]
  activity[, snapshot_date := as.character(as.Date(snapshot_date))]
  activity[, activity_date := as.character(activity_date)]
  activity[, created_at := now_iso()]

  insert_aggregate_rows(
    conn,
    "user_activity_daily_snapshots",
    activity,
    c(
      "redcap_project_id", "snapshot_date", "activity_date", "username",
      "login_count", "activity_count", "inclusion_count", "completion_events",
      "lock_events", "unlock_events", "created_at"
    )
  )
}

store_log_activity <- function(conn, redcap_project_id, logs_result, days = 30,
                               snapshot_date = Sys.Date()) {
  if (!isTRUE(logs_result$ok)) return(invisible(FALSE))
  logs <- as_dt(logs_result$data)
  if (nrow(logs) == 0) {
    total_events <- active_users <- records_touched <- exports <- record_deletes <- record_edits <- user_changes <- permission_changes <- 0L
    top_actions <- "[]"
  } else {
    action <- tolower(as.character(get_col(logs, "action", "")))
    username <- as.character(get_col(logs, c("username", "user"), ""))
    record <- as.character(get_col(logs, "record", ""))
    total_events <- nrow(logs)
    active_users <- data.table::uniqueN(username[nzchar(username)])
    records_touched <- data.table::uniqueN(record[nzchar(record)])
    exports <- sum(grepl("export", action), na.rm = TRUE)
    record_deletes <- sum(grepl("delete", action), na.rm = TRUE)
    record_edits <- sum(grepl("edit|create|add", action), na.rm = TRUE)
    user_changes <- sum(grepl("user", action), na.rm = TRUE)
    permission_changes <- sum(grepl("right|role|permission", action), na.rm = TRUE)
    top <- sort(table(action[nzchar(action)]), decreasing = TRUE)
    top_actions <- jsonlite::toJSON(utils::head(as.list(top), 10), auto_unbox = TRUE)
  }

  DBI::dbExecute(
    conn,
    "INSERT INTO log_activity_snapshots(
      redcap_project_id, snapshot_date, days, total_events, active_users,
      records_touched, exports, record_deletes, record_edits,
      user_changes, permission_changes, top_actions_json, created_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(
      redcap_project_id, as.character(as.Date(snapshot_date)), days,
      total_events, active_users, records_touched, exports, record_deletes,
      record_edits, user_changes, permission_changes, top_actions, now_iso()
    )
  )
  invisible(TRUE)
}

sync_redcap_project <- function(conn, redcap_project_id, days = 30,
                                transport = NULL,
                                token_provider = get_redcap_token,
                                service = "redcap-dashboard",
                                snapshot_date = Sys.Date()) {
  started <- now_iso()
  creds <- tryCatch(
    redcap_project_credentials(conn, redcap_project_id, service, token_provider),
    error = function(err) err
  )
  if (inherits(creds, "error")) {
    result <- list(ok = FALSE, status = NA_integer_, text = "", error = conditionMessage(creds))
    record_api_capability(conn, redcap_project_id, "configuration", result, snapshot_date)
    record_sync_run(conn, redcap_project_id, "api", "failed", conditionMessage(creds), started)
    return(invisible(list(ok = FALSE, error = conditionMessage(creds))))
  }

  endpoint <- creds$endpoint
  token <- creds$token

  calls <- list(
    version = function() redcap_export_version(endpoint, token, transport),
    project = function() redcap_export_project(endpoint, token, transport),
    metadata = function() redcap_export_metadata(endpoint, token, transport),
    records = function() redcap_export_records(endpoint, token, transport = transport),
    users = function() redcap_export_users(endpoint, token, transport),
    roles = function() redcap_export_roles(endpoint, token, transport),
    user_role_mapping = function() redcap_export_user_role_mapping(endpoint, token, transport),
    dags = function() redcap_export_dags(endpoint, token, transport),
    arms = function() redcap_export_arms(endpoint, token, transport),
    events = function() redcap_export_events(endpoint, token, transport),
    instruments = function() redcap_export_instruments(endpoint, token, transport),
    repeating = function() redcap_export_repeating(endpoint, token, transport),
    logs = function() redcap_export_logs(endpoint, token, days, transport = transport)
  )

  results <- list()
  for (nm in names(calls)) {
    results[[nm]] <- tryCatch(
      calls[[nm]](),
      error = function(err) list(ok = FALSE, content = nm, status = NA_integer_, text = "", data = NULL, error = conditionMessage(err))
    )
    record_api_capability(conn, redcap_project_id, nm, results[[nm]], snapshot_date)
  }

  store_project_info_snapshot(
    conn, redcap_project_id, creds$project, results$version, results$project,
    results$arms, results$events, results$instruments, results$repeating,
    dags_result = results$dags, snapshot_date = snapshot_date
  )
  store_arm_event_snapshots(conn, redcap_project_id, results$arms, results$events, snapshot_date)
  store_metadata_snapshots(conn, redcap_project_id, results$metadata, records = results$records$data, repeating_result = results$repeating, snapshot_date = snapshot_date)
  store_dag_snapshots(conn, redcap_project_id, results$dags, snapshot_date)
  store_role_snapshots(conn, redcap_project_id, results$roles, snapshot_date)
  store_user_snapshots(conn, redcap_project_id, results$users, results$roles, results$user_role_mapping, results$dags, snapshot_date)
  store_record_metrics(conn, redcap_project_id, results$records, results$logs, snapshot_date)
  store_log_activity(conn, redcap_project_id, results$logs, days, snapshot_date)
  store_form_activity_daily(conn, redcap_project_id, results$logs, results$metadata, snapshot_date)
  store_user_activity_daily(conn, redcap_project_id, results$logs, snapshot_date)

  ok_count <- sum(vapply(results, function(x) isTRUE(x$ok), logical(1)))
  status <- if (ok_count > 0) "success" else "failed"
  message <- sprintf("%d/%d endpoint(s) synchronisés.", ok_count, length(results))
  DBI::dbExecute(conn, "UPDATE redcap_projects SET last_sync_at = ?, updated_at = ? WHERE id = ?", params = list(now_iso(), now_iso(), redcap_project_id))
  record_sync_run(conn, redcap_project_id, "api", status, message, started)

  invisible(list(ok = ok_count > 0, results = results, message = message))
}

sync_all_redcap_projects <- function(conn, only_active = TRUE, ...) {
  projects <- DBI::dbGetQuery(
    conn,
    "SELECT id FROM redcap_projects
     WHERE (? = 0 OR phase != 'archive')
     ORDER BY id",
    params = list(truthy_int(only_active))
  )
  lapply(projects$id, function(id) sync_redcap_project(conn, id, ...))
}
