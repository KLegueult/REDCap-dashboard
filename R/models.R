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

get_dossier <- function(conn, dossier_id) {
  dossier_id <- as.integer(dossier_id)
  if (is.na(dossier_id)) stop("Dossier invalide.", call. = FALSE)
  dossier <- DBI::dbGetQuery(conn, "SELECT * FROM dossiers WHERE id = ?", params = list(dossier_id))
  if (nrow(dossier) != 1) stop("Dossier introuvable.", call. = FALSE)
  dossier
}

update_dossier <- function(conn, dossier_id, title, project_type, personal_data = TRUE,
                           multicenter = FALSE, requires_cpp = FALSE,
                           requires_ansm = FALSE, pilotage_status = "a_cadrer",
                           priority = "standard") {
  dossier_id <- as.integer(dossier_id)
  title <- trimws(as.character(title %||% ""))
  project_type <- as.character(project_type %||% "")
  if (is.na(dossier_id)) stop("Dossier invalide.", call. = FALSE)
  if (!nzchar(title)) stop("Titre du dossier requis.", call. = FALSE)
  if (!nzchar(project_type)) stop("Type de projet requis.", call. = FALSE)

  DBI::dbExecute(
    conn,
    "UPDATE dossiers
     SET title = ?, project_type = ?, personal_data = ?, multicenter = ?,
         requires_cpp = ?, requires_ansm = ?, pilotage_status = ?,
         priority = ?, updated_at = ?
     WHERE id = ?",
    params = list(
      title, project_type, truthy_int(personal_data), truthy_int(multicenter),
      truthy_int(requires_cpp), truthy_int(requires_ansm), pilotage_status,
      priority, now_iso(), dossier_id
    )
  )
  get_dossier(conn, dossier_id)
}

dossier_redcap_phase <- function(conn, dossier_id, default = "conception") {
  dossier_id <- as.integer(dossier_id)
  if (is.na(dossier_id)) return(default)
  phases <- DBI::dbGetQuery(
    conn,
    "SELECT DISTINCT phase FROM redcap_projects WHERE dossier_id = ? ORDER BY phase",
    params = list(dossier_id)
  )$phase
  phases <- phases[!is.na(phases) & nzchar(trimws(phases))]
  if (length(phases) == 0) default else phases[[1]]
}

update_dossier_redcap_phase <- function(conn, dossier_id, phase) {
  dossier_id <- as.integer(dossier_id)
  phase <- trimws(as.character(phase %||% ""))
  if (is.na(dossier_id)) stop("Dossier invalide.", call. = FALSE)
  if (!phase %in% names(REDCAP_PHASES)) stop("Phase REDCap invalide.", call. = FALSE)
  DBI::dbExecute(
    conn,
    "UPDATE redcap_projects SET phase = ?, updated_at = ? WHERE dossier_id = ?",
    params = list(phase, now_iso(), dossier_id)
  )
  invisible(TRUE)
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

get_redcap_project <- function(conn, dossier_id, redcap_project_id) {
  dossier_id <- as.integer(dossier_id)
  redcap_project_id <- as.integer(redcap_project_id)
  if (is.na(dossier_id) || is.na(redcap_project_id)) stop("PID REDCap invalide.", call. = FALSE)
  project <- DBI::dbGetQuery(
    conn,
    "SELECT * FROM redcap_projects WHERE id = ? AND dossier_id = ?",
    params = list(redcap_project_id, dossier_id)
  )
  if (nrow(project) != 1) stop("PID REDCap introuvable pour ce dossier.", call. = FALSE)
  project
}

list_dossier_redcap_projects <- function(conn, dossier_id) {
  dossier_id <- as.integer(dossier_id)
  if (is.na(dossier_id)) stop("Dossier invalide.", call. = FALSE)
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT p.id, p.dossier_id, p.pid, p.phase, p.is_inclusion_source,
            p.token_key_name, r.id AS inclusion_rule_id, r.date_field,
            r.inclusion_condition
     FROM redcap_projects p
     LEFT JOIN inclusion_rules r ON r.id = (
       SELECT ir.id
       FROM inclusion_rules ir
       WHERE ir.redcap_project_id = p.id AND ir.active = 1
       ORDER BY ir.id DESC
       LIMIT 1
     )
     WHERE p.dossier_id = ?
     ORDER BY p.pid",
    params = list(dossier_id)
  ))
}

save_project_inclusion_rule <- function(conn, dossier_id, redcap_project_id,
                                        date_field, inclusion_condition = "") {
  project <- get_redcap_project(conn, dossier_id, redcap_project_id)
  date_field <- trimws(as.character(date_field %||% ""))
  inclusion_condition <- trimws(as.character(inclusion_condition %||% ""))
  ts <- now_iso()

  if (!nzchar(date_field)) {
    DBI::dbExecute(
      conn,
      "UPDATE inclusion_rules SET active = 0, updated_at = ?
       WHERE dossier_id = ? AND redcap_project_id = ? AND active = 1",
      params = list(ts, as.integer(project$dossier_id[[1]]), as.integer(project$id[[1]]))
    )
    return(NA_integer_)
  }

  existing <- DBI::dbGetQuery(
    conn,
    "SELECT id FROM inclusion_rules
     WHERE dossier_id = ? AND redcap_project_id = ? AND active = 1
     ORDER BY id DESC",
    params = list(as.integer(project$dossier_id[[1]]), as.integer(project$id[[1]]))
  )

  if (nrow(existing) == 0) {
    return(create_inclusion_rule(
      conn,
      dossier_id = as.integer(project$dossier_id[[1]]),
      redcap_project_id = as.integer(project$id[[1]]),
      date_field = date_field,
      inclusion_condition = inclusion_condition
    ))
  }

  keep_id <- as.integer(existing$id[[1]])
  DBI::dbExecute(
    conn,
    "UPDATE inclusion_rules
     SET date_field = ?, inclusion_condition = ?, updated_at = ?
     WHERE id = ?",
    params = list(date_field, inclusion_condition, ts, keep_id)
  )
  if (nrow(existing) > 1) {
    DBI::dbExecute(
      conn,
      sprintf(
        "UPDATE inclusion_rules SET active = 0, updated_at = ?
         WHERE id IN (%s)",
        paste(rep("?", nrow(existing) - 1L), collapse = ",")
      ),
      params = c(list(ts), as.list(as.integer(existing$id[-1])))
    )
  }
  keep_id
}

update_redcap_project_token_key <- function(conn, dossier_id, redcap_project_id, token_key_name) {
  project <- get_redcap_project(conn, dossier_id, redcap_project_id)
  token_key_name <- trimws(as.character(token_key_name %||% ""))
  if (!nzchar(token_key_name)) token_key_name <- make_redcap_token_key_name(project$pid[[1]])
  DBI::dbExecute(
    conn,
    "UPDATE redcap_projects SET token_key_name = ?, updated_at = ? WHERE id = ?",
    params = list(token_key_name, now_iso(), as.integer(project$id[[1]]))
  )
  token_key_name
}

delete_redcap_project <- function(conn, dossier_id, redcap_project_id) {
  project <- get_redcap_project(conn, dossier_id, redcap_project_id)
  DBI::dbExecute(conn, "PRAGMA foreign_keys = ON")
  DBI::dbExecute(
    conn,
    "DELETE FROM redcap_projects WHERE id = ? AND dossier_id = ?",
    params = list(as.integer(project$id[[1]]), as.integer(project$dossier_id[[1]]))
  )
  remaining <- DBI::dbGetQuery(
    conn,
    "SELECT COUNT(*) AS n FROM redcap_projects WHERE id = ?",
    params = list(as.integer(project$id[[1]]))
  )$n[[1]]
  if (remaining != 0) stop("Suppression du PID impossible.", call. = FALSE)
  project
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

export_recipe_values <- function(x) {
  if (is.null(x) || length(x) == 0) return(character())
  values <- unique(trimws(as.character(x)))
  values[!is.na(values) & nzchar(values)]
}

export_recipe_json <- function(x) {
  jsonlite::toJSON(as.list(export_recipe_values(x)), auto_unbox = TRUE)
}

export_recipe_from_json <- function(x) {
  x <- trimws(as.character(x %||% "[]"))
  if (!nzchar(x)) x <- "[]"
  values <- tryCatch(jsonlite::fromJSON(x, simplifyVector = TRUE), error = function(e) character())
  export_recipe_values(values)
}

upsert_export_recipe <- function(conn, redcap_project_id, name,
                                 description = "", arms = NULL,
                                 dags = NULL,
                                 events = NULL, forms = NULL,
                                 fields = NULL, filter_logic = "") {
  redcap_project_id <- as.integer(redcap_project_id)
  name <- trimws(as.character(name %||% ""))
  if (is.na(redcap_project_id)) stop("Projet REDCap invalide.", call. = FALSE)
  if (!nzchar(name)) stop("Nom de recette requis.", call. = FALSE)

  project <- DBI::dbGetQuery(
    conn,
    "SELECT id, dossier_id FROM redcap_projects WHERE id = ?",
    params = list(redcap_project_id)
  )
  if (nrow(project) != 1) stop("Projet REDCap introuvable.", call. = FALSE)

  ts <- now_iso()
  DBI::dbExecute(
    conn,
    "INSERT INTO export_recipes(
      dossier_id, redcap_project_id, name, description,
      arms_json, dags_json, events_json, forms_json, fields_json,
      filter_logic, created_at, updated_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
    ON CONFLICT(redcap_project_id, name) DO UPDATE SET
      description = excluded.description,
      arms_json = excluded.arms_json,
      dags_json = excluded.dags_json,
      events_json = excluded.events_json,
      forms_json = excluded.forms_json,
      fields_json = excluded.fields_json,
      filter_logic = excluded.filter_logic,
      updated_at = excluded.updated_at",
    params = list(
      as.integer(project$dossier_id[[1]]),
      redcap_project_id,
      name,
      as.character(description %||% ""),
      export_recipe_json(arms),
      export_recipe_json(dags),
      export_recipe_json(events),
      export_recipe_json(forms),
      export_recipe_json(fields),
      trimws(as.character(filter_logic %||% "")),
      ts,
      ts
    )
  )
  DBI::dbGetQuery(
    conn,
    "SELECT id FROM export_recipes WHERE redcap_project_id = ? AND name = ?",
    params = list(redcap_project_id, name)
  )$id[[1]]
}

list_export_recipes <- function(conn, dossier_id = NULL, redcap_project_id = NULL) {
  clauses <- character()
  params <- list()
  if (!is.null(dossier_id) && !is.na(as.integer(dossier_id))) {
    clauses <- c(clauses, "r.dossier_id = ?")
    params <- c(params, list(as.integer(dossier_id)))
  }
  if (!is.null(redcap_project_id) && !is.na(as.integer(redcap_project_id))) {
    clauses <- c(clauses, "r.redcap_project_id = ?")
    params <- c(params, list(as.integer(redcap_project_id)))
  }
  where <- if (length(clauses) == 0) "" else paste("WHERE", paste(clauses, collapse = " AND "))
  sql <- paste(
    "SELECT r.*, p.pid, d.title AS dossier
     FROM export_recipes r
     JOIN redcap_projects p ON p.id = r.redcap_project_id
     JOIN dossiers d ON d.id = r.dossier_id",
    where,
    "ORDER BY r.updated_at DESC, r.name"
  )
  if (length(params) == 0) {
    return(data.table::as.data.table(DBI::dbGetQuery(conn, sql)))
  }
  data.table::as.data.table(DBI::dbGetQuery(conn, sql, params = params))
}

get_export_recipe <- function(conn, recipe_id) {
  recipe_id <- as.integer(recipe_id)
  if (is.na(recipe_id)) stop("Recette invalide.", call. = FALSE)
  recipe <- list_export_recipes(conn)
  recipe <- recipe[recipe[["id"]] == recipe_id]
  if (nrow(recipe) != 1) stop("Recette introuvable.", call. = FALSE)
  recipe[, `:=`(
    arms = list(export_recipe_from_json(arms_json)),
    dags = list(export_recipe_from_json(dags_json)),
    events = list(export_recipe_from_json(events_json)),
    forms = list(export_recipe_from_json(forms_json)),
    fields = list(export_recipe_from_json(fields_json))
  )]
  recipe
}

delete_export_recipe <- function(conn, recipe_id) {
  recipe <- get_export_recipe(conn, recipe_id)
  DBI::dbExecute(conn, "DELETE FROM export_recipes WHERE id = ?", params = list(as.integer(recipe$id[[1]])))
  invisible(recipe)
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

normalize_task_value <- function(value, allowed, default, label) {
  value <- trimws(as.character(value %||% default))
  if (!nzchar(value)) value <- default
  if (!value %in% names(allowed)) {
    stop(label, " invalide.", call. = FALSE)
  }
  value
}

normalize_task_group <- function(value) {
  value <- trimws(as.character(value %||% ""))
  if (value %in% names(TASK_GROUPS)) return(value)
  normalized <- tolower(iconv(value, from = "", to = "ASCII//TRANSLIT"))
  normalized <- gsub("[^a-z0-9]+", "_", normalized)
  normalized <- gsub("(^_+|_+$)", "", normalized)
  matches <- names(TASK_GROUPS)[tolower(iconv(TASK_GROUPS, from = "", to = "ASCII//TRANSLIT")) == normalized]
  if (length(matches) > 0) return(matches[[1]])
  "administration"
}

task_code_prefix <- function(pid, dossier_id) {
  prefix <- trimws(as.character(pid %||% ""))
  prefix <- gsub("[^A-Za-z0-9]+", "-", prefix)
  prefix <- gsub("(^-+|-+$)", "", prefix)
  if (!nzchar(prefix)) prefix <- paste0("D", as.integer(dossier_id))
  prefix
}

next_task_code <- function(conn, dossier_id, redcap_project_id = NULL) {
  dossier_id <- as.integer(dossier_id)
  redcap_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  pid <- NA_character_

  if (!is.na(redcap_project_id)) {
    project <- DBI::dbGetQuery(
      conn,
      "SELECT id, pid FROM redcap_projects WHERE id = ? AND dossier_id = ?",
      params = list(redcap_project_id, dossier_id)
    )
    if (nrow(project) != 1) stop("PID REDCap invalide pour ce projet.", call. = FALSE)
    pid <- project$pid[[1]]
  }

  prefix <- task_code_prefix(pid, dossier_id)
  if (is.na(redcap_project_id)) {
    existing <- DBI::dbGetQuery(
      conn,
      "SELECT task_code FROM roadmap_tasks WHERE dossier_id = ? AND redcap_project_id IS NULL",
      params = list(dossier_id)
    )
  } else {
    existing <- DBI::dbGetQuery(
      conn,
      "SELECT task_code FROM roadmap_tasks WHERE redcap_project_id = ?",
      params = list(redcap_project_id)
    )
  }
  pattern <- paste0("^", prefix, "-([0-9]+)$")
  matched <- grepl(pattern, existing$task_code %||% character())
  suffixes <- suppressWarnings(as.integer(sub(pattern, "\\1", existing$task_code[matched])))
  next_index <- max(c(0L, nrow(existing), suffixes), na.rm = TRUE) + 1L
  paste0(prefix, "-", sprintf("%03d", next_index))
}

task_owner_choices <- function(conn, redcap_project_id = NULL) {
  target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  if (is.na(target_project_id)) return(character())
  users <- latest_user_snapshots(conn)
  users <- users[users[["redcap_project_id"]] == target_project_id]

  if (nrow(users) == 0) return(character())
  users[, first_display := as.character(firstname %||% "")]
  users[, last_display := as.character(lastname %||% "")]
  users[is.na(first_display), first_display := ""]
  users[is.na(last_display), last_display := ""]
  users[, display_name := trimws(paste(first_display, last_display))]
  users[!nzchar(display_name), display_name := username]
  users[is.na(display_name) | !nzchar(display_name), display_name := "Utilisateur REDCap"]
  choices <- unique(users[order(display_name)]$display_name)
  stats::setNames(choices, choices)
}

insert_roadmap_task <- function(conn, dossier_id, task_group, title, owner = "Kevin",
                                external_dependency = "", due_date = NA_character_,
                                importance = "normale", status = "a_faire",
                                redcap_project_id = NULL, task_code = NULL,
                                source_template = "default") {
  dossier_id <- as.integer(dossier_id)
  redcap_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  title <- trimws(as.character(title %||% ""))
  if (!nzchar(title)) stop("Titre de tâche requis.", call. = FALSE)
  owner <- trimws(as.character(owner %||% "Kevin"))
  if (!nzchar(owner)) owner <- "Kevin"
  task_group <- normalize_task_group(task_group)
  importance <- normalize_task_value(importance, TASK_IMPORTANCE, "normale", "Importance")
  status <- normalize_task_value(status, TASK_STATUSES, "a_faire", "Statut")
  if (!is.na(redcap_project_id)) {
    project_count <- DBI::dbGetQuery(
      conn,
      "SELECT COUNT(*) AS n FROM redcap_projects WHERE id = ? AND dossier_id = ?",
      params = list(redcap_project_id, dossier_id)
    )$n[[1]]
    if (project_count != 1) stop("PID REDCap invalide pour ce projet.", call. = FALSE)
  }
  task_code <- trimws(as.character(task_code %||% ""))
  if (!nzchar(task_code)) task_code <- next_task_code(conn, dossier_id, redcap_project_id)
  ts <- now_iso()
  DBI::dbExecute(
    conn,
    "INSERT INTO roadmap_tasks(
      dossier_id, redcap_project_id, task_code, task_group, title, owner, external_dependency,
      due_date, importance, status, source_template, created_at, updated_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(
      dossier_id,
      if (is.na(redcap_project_id)) NA_integer_ else redcap_project_id,
      task_code, task_group, title, owner, external_dependency,
      as_iso_date(due_date), importance, status, source_template, ts, ts
    )
  )
  DBI::dbGetQuery(conn, "SELECT last_insert_rowid() AS id")$id[[1]]
}

update_roadmap_task_status <- function(conn, task_id, status) {
  task_id <- suppressWarnings(as.integer(task_id %||% NA_integer_))
  if (is.na(task_id)) stop("Tâche invalide.", call. = FALSE)
  status <- normalize_task_value(status, TASK_STATUSES, "a_faire", "Statut")

  updated <- DBI::dbExecute(
    conn,
    "UPDATE roadmap_tasks SET status = ?, updated_at = ? WHERE id = ?",
    params = list(status, now_iso(), task_id)
  )
  if (updated != 1) stop("Tâche introuvable.", call. = FALSE)
  invisible(TRUE)
}

get_roadmap_task <- function(conn, task_id) {
  task_id <- suppressWarnings(as.integer(task_id %||% NA_integer_))
  if (is.na(task_id)) stop("Tâche invalide.", call. = FALSE)
  task <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT t.id, t.dossier_id, t.redcap_project_id, d.title AS dossier,
            p.pid, t.task_code, t.task_group, t.title, t.owner,
            t.external_dependency, t.due_date, t.importance, t.status,
            t.source_template, t.created_at, t.updated_at
     FROM roadmap_tasks t
     JOIN dossiers d ON d.id = t.dossier_id
     LEFT JOIN redcap_projects p ON p.id = t.redcap_project_id
     WHERE t.id = ?",
    params = list(task_id)
  ))
  if (nrow(task) != 1) stop("Tâche introuvable.", call. = FALSE)
  task
}

update_roadmap_task <- function(conn, task_id, task_group, title, owner,
                                due_date = NA_character_, importance = "normale",
                                status = "a_faire") {
  task_id <- suppressWarnings(as.integer(task_id %||% NA_integer_))
  if (is.na(task_id)) stop("Tâche invalide.", call. = FALSE)
  title <- trimws(as.character(title %||% ""))
  if (!nzchar(title)) stop("Titre de tâche requis.", call. = FALSE)
  owner <- trimws(as.character(owner %||% ""))
  if (!nzchar(owner)) stop("Responsable requis.", call. = FALSE)
  task_group <- normalize_task_group(task_group)
  importance <- normalize_task_value(importance, TASK_IMPORTANCE, "normale", "Importance")
  status <- normalize_task_value(status, TASK_STATUSES, "a_faire", "Statut")

  updated <- DBI::dbExecute(
    conn,
    "UPDATE roadmap_tasks
     SET task_group = ?, title = ?, owner = ?, due_date = ?,
         importance = ?, status = ?, updated_at = ?
     WHERE id = ?",
    params = list(task_group, title, owner, as_iso_date(due_date), importance, status, now_iso(), task_id)
  )
  if (updated != 1) stop("Tâche introuvable.", call. = FALSE)
  invisible(TRUE)
}

list_roadmap_tasks <- function(conn, dossier_id = NULL, include_completed = TRUE) {
  clauses <- character()
  params <- list()
  if (!is.null(dossier_id) && !is.na(as.integer(dossier_id))) {
    clauses <- c(clauses, "t.dossier_id = ?")
    params <- c(params, list(as.integer(dossier_id)))
  }
  if (!isTRUE(include_completed)) {
    clauses <- c(clauses, "t.status IN ('a_faire', 'en_cours', 'en_attente', 'bloque')")
  }
  where <- if (length(clauses) == 0) "" else paste("WHERE", paste(clauses, collapse = " AND "))
  sql <- paste(
    "SELECT t.id, t.dossier_id, t.redcap_project_id, d.title AS dossier,
            p.pid, t.task_code, t.task_group, t.title,
            t.owner, t.external_dependency, t.due_date, t.importance,
            t.status, t.source_template, t.created_at, t.updated_at
     FROM roadmap_tasks t
     JOIN dossiers d ON d.id = t.dossier_id
     LEFT JOIN redcap_projects p ON p.id = t.redcap_project_id",
    where,
    "ORDER BY
       CASE WHEN t.status IN ('termine', 'non_applicable') THEN 1 ELSE 0 END,
       CASE t.importance WHEN 'critique' THEN 1 WHEN 'haute' THEN 2 WHEN 'normale' THEN 3 ELSE 4 END,
       CASE WHEN t.due_date IS NULL THEN 1 ELSE 0 END,
       t.due_date,
       d.title,
       t.id"
  )
  if (length(params) == 0) {
    return(data.table::as.data.table(DBI::dbGetQuery(conn, sql)))
  }
  data.table::as.data.table(DBI::dbGetQuery(conn, sql, params = params))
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
