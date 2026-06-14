seed_demo_data <- function(conn, reference_date = Sys.Date()) {
  if (DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM dossiers")$n[[1]] > 0) {
    return(invisible(FALSE))
  }

  dossier_id <- create_dossier(
    conn,
    title = "Cohorte pilote REDCap",
    project_type = "Étude de cohorte prospective observationnelle",
    personal_data = TRUE,
    multicenter = TRUE,
    requires_cpp = TRUE,
    pilotage_status = "en_cours",
    priority = "haute"
  )
  project_id <- attach_redcap_project(
    conn, dossier_id, pid = "1234", redcap_url = "https://redcap.example/api/",
    phase = "production", is_inclusion_source = TRUE
  )
  create_inclusion_rule(conn, dossier_id, project_id, "date_inclusion", "[statut_inclusion] = '1'")
  add_inclusion_snapshot(
    conn, dossier_id, project_id,
    snapshot_date = reference_date,
    included_count = 42,
    last_inclusion_date = as.Date(reference_date) - 45
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO data_quality_snapshots(
      redcap_project_id, snapshot_date, rule_count, active_errors,
      new_errors, resolved_errors, source, created_at
    ) VALUES (?, ?, 18, 7, 2, 5, 'demo', ?)",
    params = list(project_id, as.character(reference_date), now_iso())
  )
  invisible(TRUE)
}

