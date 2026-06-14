testthat::test_that("un dossier peut référencer plusieurs PID avec un PID source", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet test", PROJECT_TYPES[[1]], generate_roadmap = FALSE)
  pid_test <- attach_redcap_project(conn, dossier_id, "100", phase = "test")
  pid_prod <- attach_redcap_project(conn, dossier_id, "101", phase = "production", is_inclusion_source = TRUE)

  projects <- DBI::dbGetQuery(conn, "SELECT id, is_inclusion_source, token_key_name FROM redcap_projects ORDER BY id")
  testthat::expect_equal(nrow(projects), 2)
  testthat::expect_equal(projects$is_inclusion_source, c(0, 1))
  testthat::expect_equal(projects$token_key_name, c("redcap-pid-100", "redcap-pid-101"))

  set_pid_source(conn, dossier_id, pid_test)
  projects <- DBI::dbGetQuery(conn, "SELECT id, is_inclusion_source FROM redcap_projects ORDER BY id")
  testthat::expect_equal(projects$is_inclusion_source, c(1, 0))
  testthat::expect_true(pid_prod > 0)
})

testthat::test_that("le nom de clé token est généré depuis le PID", {
  testthat::expect_equal(make_redcap_token_key_name(" 123 "), "redcap-pid-123")
  testthat::expect_equal(make_redcap_token_key_name("PID 45 / test"), "redcap-pid-PID-45-test")
  testthat::expect_equal(make_redcap_token_key_name(""), "redcap-pid-sans-pid")
})

testthat::test_that("la roadmap est générée depuis le type et les attributs", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(
    conn, "Projet réglementaire", PROJECT_TYPES[[5]],
    personal_data = TRUE, multicenter = TRUE, requires_cpp = TRUE,
    requires_ansm = TRUE
  )
  tasks <- DBI::dbGetQuery(conn, "SELECT title FROM roadmap_tasks WHERE dossier_id = ?", params = list(dossier_id))

  testthat::expect_true(nrow(tasks) >= 9)
  testthat::expect_true(any(grepl("CPP", tasks$title)))
  testthat::expect_true(any(grepl("ANSM", tasks$title)))
  testthat::expect_true(any(grepl("conventions", tasks$title)))
})

testthat::test_that("la suppression d'un dossier nettoie les données locales liées", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet à supprimer", PROJECT_TYPES[[1]])
  keep_id <- create_dossier(conn, "Projet conservé", PROJECT_TYPES[[2]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "700", is_inclusion_source = TRUE)
  create_inclusion_rule(conn, dossier_id, project_id, "date_inclusion")
  add_inclusion_snapshot(conn, dossier_id, project_id, "2026-06-14", 12, "2026-06-10")
  upsert_regulatory_document(conn, dossier_id, "Note d'information", status = "attendu")
  record_sync_run(conn, project_id, "api", "success", "Synchronisation de test.")

  DBI::dbExecute(
    conn,
    "INSERT INTO user_snapshots(
      redcap_project_id, snapshot_date, username, role_label,
      permission_type, data_export, has_sensitive_rights, created_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(project_id, "2026-06-14", "kevin", "Admin", "role", 1, 1, now_iso())
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO form_snapshots(
      redcap_project_id, snapshot_date, form_name, field_count,
      required_count, identifier_count, file_field_count, calc_field_count,
      is_repeating, created_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(project_id, "2026-06-14", "baseline", 10, 2, 0, 0, 0, 0, now_iso())
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO log_activity_snapshots(
      redcap_project_id, snapshot_date, days, total_events,
      active_users, records_touched, exports, record_deletes,
      record_edits, user_changes, permission_changes, created_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(project_id, "2026-06-14", 30, 20, 2, 5, 1, 0, 4, 1, 1, now_iso())
  )

  summary <- dossier_delete_summary(conn, dossier_id)
  testthat::expect_equal(summary$pid_count, 1)
  testthat::expect_equal(summary$inclusion_rule_count, 1)
  testthat::expect_gte(summary$api_snapshot_count, 3)

  deleted <- delete_dossier(conn, dossier_id)
  testthat::expect_equal(deleted$title, "Projet à supprimer")

  testthat::expect_equal(
    DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM dossiers WHERE id = ?", params = list(dossier_id))$n[[1]],
    0
  )
  testthat::expect_equal(
    DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM dossiers WHERE id = ?", params = list(keep_id))$n[[1]],
    1
  )
  testthat::expect_equal(DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM redcap_projects WHERE dossier_id = ?", params = list(dossier_id))$n[[1]], 0)
  testthat::expect_equal(DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM roadmap_tasks WHERE dossier_id = ?", params = list(dossier_id))$n[[1]], 0)
  testthat::expect_equal(DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM inclusion_rules WHERE dossier_id = ?", params = list(dossier_id))$n[[1]], 0)
  testthat::expect_equal(DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM inclusion_snapshots WHERE dossier_id = ?", params = list(dossier_id))$n[[1]], 0)
  testthat::expect_equal(DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM user_snapshots WHERE redcap_project_id = ?", params = list(project_id))$n[[1]], 0)
  testthat::expect_equal(DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM form_snapshots WHERE redcap_project_id = ?", params = list(project_id))$n[[1]], 0)
  testthat::expect_equal(DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM log_activity_snapshots WHERE redcap_project_id = ?", params = list(project_id))$n[[1]], 0)

  sync_run <- DBI::dbGetQuery(conn, "SELECT redcap_project_id FROM sync_runs")
  testthat::expect_equal(nrow(sync_run), 1)
  testthat::expect_true(is.na(sync_run$redcap_project_id[[1]]))
})

testthat::test_that("la suppression d'un dossier introuvable échoue clairement", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  testthat::expect_error(delete_dossier(conn, 999), "Dossier introuvable")
})
