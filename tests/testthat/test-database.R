testthat::test_that("la base initialise les tables attendues", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  tables <- DBI::dbListTables(conn)
  testthat::expect_true(all(c(
    "dossiers", "redcap_projects", "inclusion_rules", "inclusion_snapshots",
    "user_access_snapshots", "data_quality_snapshots", "roadmap_tasks",
    "regulatory_documents", "sync_runs", "admin_import_batches", "app_settings",
    "project_info_snapshots", "metadata_field_snapshots", "arm_snapshots",
    "event_snapshots", "form_snapshots",
    "inclusion_daily_snapshots", "form_activity_daily_snapshots",
    "user_activity_daily_snapshots",
    "dag_snapshots", "role_snapshots", "user_snapshots", "user_role_snapshots",
    "record_metric_snapshots", "log_activity_snapshots", "api_capability_snapshots"
  ) %in% tables))
})

testthat::test_that("la migration SQLite est idempotente sur une base existante", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  testthat::expect_silent(initialize_database(conn))
  testthat::expect_true("api_capability_snapshots" %in% DBI::dbListTables(conn))
})

testthat::test_that("le schéma ne contient pas de données patient individuelles évidentes", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  columns <- unlist(lapply(DBI::dbListTables(conn), function(tbl) DBI::dbListFields(conn, tbl)))
  forbidden <- c("record_id", "patient_id", "nom_patient", "prenom_patient", "date_naissance")
  testthat::expect_false(any(tolower(columns) %in% forbidden))
})

testthat::test_that("les secrets ne sont pas acceptés dans les paramètres SQLite", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  testthat::expect_error(save_setting(conn, "redcap_token", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"), "Secret")
  testthat::expect_silent(save_setting(conn, "redcap_token_key_name", "cohorte-pilote"))
})
