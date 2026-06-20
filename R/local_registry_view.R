local_registry_view_project_id <- function(ctx) {
  selected_context_project_id(ctx)
}

local_registry_view_empty <- function() {
  data.table::data.table()
}

local_registry_view_rows <- function(ctx, rows) {
  filter_selected_context_rows(ctx, rows)
}

local_registry_dictionary <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(local_registry_view_empty())
  out <- dossier_data_dictionary(conn, ctx$dossier_id, local_registry_view_project_id(ctx))
  local_registry_view_rows(ctx, out)
}

local_registry_event_dictionary <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(local_registry_view_empty())
  out <- dossier_event_dictionary(conn, ctx$dossier_id, local_registry_view_project_id(ctx))
  local_registry_view_rows(ctx, out)
}

local_registry_arm_dictionary <- function(conn, ctx) {
  if (!isTRUE(ctx$valid)) return(local_registry_view_empty())
  out <- dossier_arm_dictionary(conn, ctx$dossier_id, local_registry_view_project_id(ctx))
  local_registry_view_rows(ctx, out)
}

local_registry_project_info_snapshots <- function(conn, ctx) {
  local_registry_view_rows(ctx, latest_project_info_snapshots(conn))
}

local_registry_quality_snapshots <- function(conn, ctx) {
  local_registry_view_rows(ctx, latest_quality_snapshots(conn))
}

local_registry_form_snapshots <- function(conn, ctx) {
  local_registry_view_rows(ctx, latest_form_snapshots(conn))
}

local_registry_user_snapshots <- function(conn, ctx) {
  local_registry_view_rows(ctx, latest_user_snapshots(conn))
}

local_registry_record_metric_snapshots <- function(conn, ctx) {
  local_registry_view_rows(ctx, latest_record_metric_snapshots(conn))
}

local_registry_log_activity_snapshots <- function(conn, ctx) {
  local_registry_view_rows(ctx, latest_log_activity_snapshots(conn))
}
