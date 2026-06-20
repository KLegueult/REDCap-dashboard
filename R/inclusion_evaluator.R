inclusion_rule_filter_logic <- function(rule) {
  inclusion_condition <- trimws(as.character(rule$inclusion_condition %||% ""))
  exclude_expression <- trimws(as.character(rule$exclude_test_records_expression %||% ""))
  parts <- c(inclusion_condition, exclude_expression)
  parts <- parts[!is.na(parts) & nzchar(parts)]
  if (length(parts) == 0) return(NULL)
  paste(sprintf("(%s)", parts), collapse = " and ")
}

evaluate_pid_source_inclusions <- function(rule, records, snapshot_date = Sys.Date()) {
  records <- as_dt(records)
  date_field <- as.character(rule$date_field %||% "")
  if (!nzchar(date_field) || !date_field %in% names(records)) return(NULL)

  dates <- suppressWarnings(as.Date(records[[date_field]]))
  ref_date <- as.Date(snapshot_date)
  daily <- data.table::data.table(inclusion_date = dates[!is.na(dates)])
  if (nrow(daily) > 0) {
    daily <- daily[, .(included_count = .N), by = inclusion_date][order(inclusion_date)]
  }

  list(
    snapshot = list(
      dossier_id = as.integer(rule$dossier_id),
      included_count = sum(!is.na(dates)),
      included_7_days = sum(!is.na(dates) & dates >= ref_date - 6 & dates <= ref_date),
      included_30_days = sum(!is.na(dates) & dates >= ref_date - 29 & dates <= ref_date),
      daily_rate_30_days = round(sum(!is.na(dates) & dates >= ref_date - 29 & dates <= ref_date) / 30, 2),
      last_inclusion_date = if (all(is.na(dates))) NA_character_ else max(dates, na.rm = TRUE),
      records_evaluated = nrow(records)
    ),
    daily = daily
  )
}

store_pid_source_inclusion_evaluation <- function(conn, redcap_project_id, rule,
                                                  evaluation,
                                                  snapshot_date = Sys.Date()) {
  if (is.null(evaluation)) return(invisible(FALSE))

  daily <- evaluation$daily
  if (nrow(daily) > 0) {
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

  snapshot <- evaluation$snapshot
  add_inclusion_snapshot(
    conn,
    dossier_id = snapshot$dossier_id,
    redcap_project_id = redcap_project_id,
    snapshot_date = snapshot_date,
    included_count = snapshot$included_count,
    last_inclusion_date = snapshot$last_inclusion_date,
    records_evaluated = snapshot$records_evaluated,
    included_7_days = snapshot$included_7_days,
    included_30_days = snapshot$included_30_days,
    daily_rate_30_days = snapshot$daily_rate_30_days,
    source = "api"
  )
  invisible(TRUE)
}

sync_pid_source_inclusion_snapshots <- function(conn, redcap_project_id, client,
                                                records_result,
                                                snapshot_date = Sys.Date()) {
  stopifnot(inherits(client, "redcap_client"))
  rules <- DBI::dbGetQuery(
    conn,
    "SELECT id, dossier_id, date_field, inclusion_condition, exclude_test_records_expression
     FROM inclusion_rules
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
    rule <- rules[i, , drop = FALSE]
    filter_logic <- inclusion_rule_filter_logic(rule)
    source_records <- records_result$data

    if (!is.null(filter_logic)) {
      filtered <- redcap_client_export_records(
        client,
        fields = rule$date_field[[1]],
        filter_logic = filter_logic
      )
      record_api_capability(conn, redcap_project_id, "inclusions", filtered, snapshot_date)
      if (!isTRUE(filtered$ok)) next
      source_records <- filtered$data
    }

    evaluation <- evaluate_pid_source_inclusions(rule, source_records, snapshot_date)
    store_pid_source_inclusion_evaluation(conn, redcap_project_id, rule, evaluation, snapshot_date)
  }
  invisible(TRUE)
}
