testthat::test_that("l'import admin refuse les colonnes manquantes", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  path <- tempfile(fileext = ".csv")
  data.table::fwrite(data.table::data.table(pid = "300", rule_name = "R1"), path)
  testthat::expect_error(import_admin_csv(conn, path, "data_quality"), "Colonnes manquantes")
})

testthat::test_that("l'import qualité agrège les règles et déduit les erreurs résolues", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet qualité", PROJECT_TYPES[[3]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "300", is_inclusion_source = TRUE)

  path1 <- tempfile(fileext = ".csv")
  data.table::fwrite(data.table::data.table(rule_name = c("R1", "R2"), active_errors = c(4, 6)), path1)
  import_admin_csv(conn, path1, "data_quality", redcap_project_id = project_id, snapshot_date = "2026-06-01")

  path2 <- tempfile(fileext = ".csv")
  data.table::fwrite(data.table::data.table(rule_name = c("R1", "R2"), active_errors = c(2, 3)), path2)
  import_admin_csv(conn, path2, "data_quality", redcap_project_id = project_id, snapshot_date = "2026-06-13")

  latest <- latest_quality_snapshots(conn)
  testthat::expect_equal(latest$rule_count[[1]], 2)
  testthat::expect_equal(latest$active_errors[[1]], 5)
  testthat::expect_equal(latest$resolved_errors[[1]], 5)
})

testthat::test_that("un échec de synchronisation ne supprime pas le dernier cache", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet sync", PROJECT_TYPES[[3]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "400", is_inclusion_source = TRUE)
  add_inclusion_snapshot(conn, dossier_id, project_id, "2026-06-01", 20, "2026-05-30")

  record_sync_run(conn, project_id, "api", "failed", "API indisponible")
  snapshots <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM inclusion_snapshots WHERE redcap_project_id = ?", params = list(project_id))

  testthat::expect_equal(snapshots$n[[1]], 1)
})

