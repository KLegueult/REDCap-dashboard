dossier_detail_project_id <- function(ctx) {
  selected_context_project_id(ctx)
}

dossier_detail_indicator_cards <- function(conn, ctx, reference_date = Sys.Date()) {
  if (!isTRUE(ctx$valid)) return(metric_empty())
  dossier_indicator_cards(conn, ctx$dossier_id, dossier_detail_project_id(ctx), reference_date)
}

dossier_detail_operational_summary <- function(conn, ctx, reference_date = Sys.Date()) {
  if (!isTRUE(ctx$valid)) return(metric_empty())
  dossier_operational_summary(conn, ctx$dossier_id, reference_date)
}

dossier_detail_readiness_summary <- function(conn, ctx, reference_date = Sys.Date()) {
  if (!isTRUE(ctx$valid)) return(metric_empty())
  dossier_readiness_summary(conn, ctx$dossier_id, reference_date)
}

dossier_detail_operational_signals <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(signal_empty())
  filter_selected_context_rows(ctx, operational_signals(conn))
}

dossier_detail_roadmap_tasks <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT t.task_code, p.pid, t.task_group, t.title, t.owner,
            t.external_dependency, t.due_date, t.importance, t.status, t.created_at
     FROM roadmap_tasks t
     LEFT JOIN redcap_projects p ON p.id = t.redcap_project_id
     WHERE t.dossier_id = ?
     ORDER BY t.due_date, t.id",
    params = list(ctx$dossier_id)
  ))
}

dossier_detail_sync_diagnostics <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  project_id <- dossier_detail_project_id(ctx)
  if (is.na(project_id)) {
    dossier_sync_diagnostics(conn, dossier_id = ctx$dossier_id)
  } else {
    dossier_sync_diagnostics(conn, redcap_project_id = project_id)
  }
}

dossier_detail_projects <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  project_id <- dossier_detail_project_id(ctx)
  sql <- "SELECT id, pid, phase, is_inclusion_source, redcap_url, token_key_name
          FROM redcap_projects WHERE dossier_id = ?"
  params <- list(ctx$dossier_id)
  if (!is.na(project_id)) {
    sql <- paste(sql, "AND id = ?")
    params <- c(params, list(project_id))
  }
  sql <- paste(sql, "ORDER BY pid")
  data.table::as.data.table(DBI::dbGetQuery(conn, sql, params = params))
}

dossier_detail_structure_indicators <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  structure_indicators(conn, ctx$dossier_id, dossier_detail_project_id(ctx))
}

dossier_detail_dictionary_cards <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(metric_empty())
  dossier_dictionary_cards(conn, ctx$dossier_id, dossier_detail_project_id(ctx))
}

dossier_detail_inclusion_snapshots <- function(conn, ctx, limit = 10L) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  project_id <- dossier_detail_project_id(ctx)
  sql <- "SELECT snapshot_date, included_count, included_7_days, included_30_days,
            daily_rate_30_days, last_inclusion_date, records_evaluated, source
     FROM inclusion_snapshots WHERE dossier_id = ?"
  params <- list(ctx$dossier_id)
  if (!is.na(project_id)) {
    sql <- paste(sql, "AND redcap_project_id = ?")
    params <- c(params, list(project_id))
  }
  sql <- paste(sql, "ORDER BY snapshot_date DESC, id DESC LIMIT ?")
  params <- c(params, list(as.integer(limit)))
  data.table::as.data.table(DBI::dbGetQuery(conn, sql, params = params))
}

dossier_detail_inclusion_history <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  inclusion_history(conn, ctx$dossier_id, dossier_detail_project_id(ctx))
}

dossier_detail_recording_cards <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(metric_empty())
  dossier_recording_cards(conn, ctx$dossier_id, dossier_detail_project_id(ctx))
}

dossier_detail_form_status <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  form_status_summary(conn, ctx$dossier_id, dossier_detail_project_id(ctx))
}

dossier_detail_recording_timeline <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  recording_timeline(conn, ctx$dossier_id, dossier_detail_project_id(ctx))
}

dossier_detail_form_lock_trend <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  form_lock_trend(conn, ctx$dossier_id, dossier_detail_project_id(ctx))
}

dossier_detail_forms_completion <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  forms_completion(conn, ctx$dossier_id, dossier_detail_project_id(ctx))
}

dossier_detail_user_directory <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  dossier_user_directory(conn, ctx$dossier_id, dossier_detail_project_id(ctx))
}

dossier_detail_user_activity_timeline <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  user_activity_timeline(conn, ctx$dossier_id, dossier_detail_project_id(ctx))
}

dossier_detail_user_inclusion_timeline <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  user_inclusion_timeline(conn, ctx$dossier_id, dossier_detail_project_id(ctx))
}

dossier_detail_access_security_summary <- function(conn, ctx, reference_date = Sys.Date()) {
  if (!isTRUE(ctx$valid)) return(metric_empty())
  access_security_summary(conn, ctx$dossier_id, redcap_project_id = dossier_detail_project_id(ctx), reference_date)
}

dossier_detail_audit_governance_summary <- function(conn, ctx, reference_date = Sys.Date()) {
  if (!isTRUE(ctx$valid)) return(metric_empty())
  audit_governance_summary(conn, ctx$dossier_id, redcap_project_id = dossier_detail_project_id(ctx), reference_date)
}

dossier_detail_users_by_role <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(data.table::data.table())
  users_by_role(conn, ctx$dossier_id, dossier_detail_project_id(ctx))
}
