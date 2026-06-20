testthat::test_that("le registre local expose le dernier snapshot par clé métier", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet snapshots", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "900", is_inclusion_source = TRUE)

  DBI::dbExecute(
    conn,
    "INSERT INTO data_quality_snapshots(
      redcap_project_id, snapshot_date, rule_count, active_errors,
      new_errors, resolved_errors, source, created_at
    ) VALUES
      (?, '2026-06-13', 10, 1, 0, 0, 'test', ?),
      (?, '2026-06-14', 10, 2, 0, 0, 'test', ?),
      (?, '2026-06-14', 10, 7, 0, 0, 'test', ?)",
    params = list(project_id, now_iso(), project_id, now_iso(), project_id, now_iso())
  )

  latest_quality <- latest_quality_snapshots(conn)
  testthat::expect_equal(nrow(latest_quality), 1)
  testthat::expect_equal(latest_quality$active_errors[[1]], 7)
  testthat::expect_equal(latest_quality$dossier_id[[1]], dossier_id)
  testthat::expect_equal(latest_quality$pid[[1]], "900")
})

testthat::test_that("le registre local conserve toutes les lignes journalières de la dernière date", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet daily", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "901", is_inclusion_source = TRUE)

  DBI::dbExecute(
    conn,
    "INSERT INTO inclusion_daily_snapshots(
      redcap_project_id, snapshot_date, inclusion_date, included_count, created_at
    ) VALUES
      (?, '2026-06-13', '2026-06-01', 1, ?),
      (?, '2026-06-14', '2026-06-01', 2, ?),
      (?, '2026-06-14', '2026-06-02', 3, ?)",
    params = list(project_id, now_iso(), project_id, now_iso(), project_id, now_iso())
  )

  latest_daily <- latest_inclusion_daily_snapshots(conn)
  testthat::expect_equal(nrow(latest_daily), 2)
  testthat::expect_true(all(latest_daily$snapshot_date == "2026-06-14"))
  testthat::expect_equal(sum(latest_daily$included_count), 5)
  testthat::expect_equal(unique(latest_daily$dossier_id), dossier_id)
})

testthat::test_that("le résumé de snapshots distingue dernière date et historique complet", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet résumé snapshots", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "902", is_inclusion_source = TRUE)

  DBI::dbExecute(
    conn,
    "INSERT INTO metadata_field_snapshots(
      redcap_project_id, snapshot_date, field_name, form_name, field_type,
      required_field, identifier, is_file, is_calc, created_at
    ) VALUES
      (?, '2026-06-13', 'record_id', 'baseline', 'text', 1, 1, 0, 0, ?),
      (?, '2026-06-14', 'record_id', 'baseline', 'text', 1, 1, 0, 0, ?),
      (?, '2026-06-14', 'visit_status', 'followup', 'radio', 0, 0, 0, 0, ?)",
    params = list(project_id, now_iso(), project_id, now_iso(), project_id, now_iso())
  )

  summary <- local_registry_snapshot_summary(conn, "metadata_field_snapshots", project_id)
  testthat::expect_equal(summary$snapshot_date, "2026-06-14")
  testthat::expect_equal(summary$rows, 2L)
  testthat::expect_equal(summary$total_rows, 3L)
})
