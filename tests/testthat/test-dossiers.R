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

testthat::test_that("la phase REDCap commune se propage aux PID d'un dossier", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet phase", PROJECT_TYPES[[1]], generate_roadmap = FALSE)
  attach_redcap_project(conn, dossier_id, "100", phase = "test")
  attach_redcap_project(conn, dossier_id, "101", phase = "production")

  update_dossier_redcap_phase(conn, dossier_id, "pilote")
  projects <- DBI::dbGetQuery(conn, "SELECT phase FROM redcap_projects WHERE dossier_id = ? ORDER BY pid", params = list(dossier_id))

  testthat::expect_equal(projects$phase, c("pilote", "pilote"))
  testthat::expect_equal(dossier_redcap_phase(conn, dossier_id), "pilote")
})

testthat::test_that("une règle d'inclusion est sauvegardée par PID et peut être désactivée", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet règle PID", PROJECT_TYPES[[1]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "222", is_inclusion_source = TRUE)

  rule_id <- save_project_inclusion_rule(conn, dossier_id, project_id, "date_inclusion", "[statut] = '1'")
  save_project_inclusion_rule(conn, dossier_id, project_id, "date_visite", "[statut] = '2'")
  rows <- list_dossier_redcap_projects(conn, dossier_id)

  testthat::expect_equal(rows$inclusion_rule_id[[1]], rule_id)
  testthat::expect_equal(rows$date_field[[1]], "date_visite")
  testthat::expect_equal(rows$inclusion_condition[[1]], "[statut] = '2'")

  save_project_inclusion_rule(conn, dossier_id, project_id, "", "")
  active <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM inclusion_rules WHERE redcap_project_id = ? AND active = 1", params = list(project_id))
  testthat::expect_equal(active$n[[1]], 0)
})

testthat::test_that("un PID peut être supprimé sans toucher les autres PID du dossier", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet suppression PID", PROJECT_TYPES[[1]], generate_roadmap = FALSE)
  delete_id <- attach_redcap_project(conn, dossier_id, "300", is_inclusion_source = TRUE)
  keep_id <- attach_redcap_project(conn, dossier_id, "301")
  save_project_inclusion_rule(conn, dossier_id, delete_id, "date_inclusion")

  deleted <- delete_redcap_project(conn, dossier_id, delete_id)

  testthat::expect_equal(deleted$pid[[1]], "300")
  testthat::expect_equal(DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM redcap_projects WHERE id = ?", params = list(delete_id))$n[[1]], 0)
  testthat::expect_equal(DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM redcap_projects WHERE id = ?", params = list(keep_id))$n[[1]], 1)
  testthat::expect_equal(DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM inclusion_rules WHERE redcap_project_id = ?", params = list(delete_id))$n[[1]], 0)
})

testthat::test_that("le nom de clé token est généré depuis le PID", {
  testthat::expect_equal(make_redcap_token_key_name(" 123 "), "redcap-pid-123")
  testthat::expect_equal(make_redcap_token_key_name("PID 45 / test"), "redcap-pid-PID-45-test")
  testthat::expect_equal(make_redcap_token_key_name(""), "redcap-pid-sans-pid")
})

testthat::test_that("les informations d'un dossier peuvent être modifiées", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet initial", PROJECT_TYPES[[1]], generate_roadmap = FALSE)
  updated <- update_dossier(
    conn,
    dossier_id,
    title = "Projet modifié",
    project_type = PROJECT_TYPES[[3]],
    personal_data = FALSE,
    multicenter = TRUE,
    requires_cpp = TRUE,
    requires_ansm = FALSE,
    pilotage_status = "en_cours",
    priority = "haute"
  )

  testthat::expect_equal(updated$title[[1]], "Projet modifié")
  testthat::expect_equal(updated$project_type[[1]], PROJECT_TYPES[[3]])
  testthat::expect_equal(updated$personal_data[[1]], 0)
  testthat::expect_equal(updated$multicenter[[1]], 1)
  testthat::expect_equal(updated$requires_cpp[[1]], 1)
  testthat::expect_equal(updated$requires_ansm[[1]], 0)
  testthat::expect_equal(updated$pilotage_status[[1]], "en_cours")
  testthat::expect_equal(updated$priority[[1]], "haute")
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

testthat::test_that("les tâches de projet portent type, importance, date et statut", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet tâches", PROJECT_TYPES[[1]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "351", phase = "production")
  task_id <- insert_roadmap_task(
    conn,
    dossier_id,
    "conception",
    "Finaliser le dictionnaire",
    due_date = "2026-06-20",
    importance = "haute",
    redcap_project_id = project_id,
    source_template = "manual"
  )
  second_task_id <- insert_roadmap_task(
    conn,
    dossier_id,
    "conception",
    "Relire la logique de branchement",
    due_date = "2026-06-21",
    importance = "normale",
    redcap_project_id = project_id,
    source_template = "manual"
  )

  tasks <- list_roadmap_tasks(conn, dossier_id = dossier_id)
  testthat::expect_equal(nrow(tasks), 2)
  testthat::expect_equal(tasks$task_code, c("351-001", "351-002"))
  testthat::expect_equal(tasks$pid, c("351", "351"))
  testthat::expect_equal(tasks$task_group[[1]], "conception")
  testthat::expect_equal(tasks$importance[[1]], "haute")
  testthat::expect_equal(tasks$due_date[[1]], "2026-06-20")
  testthat::expect_equal(tasks$status[[1]], "a_faire")
  testthat::expect_true(second_task_id > task_id)

  update_roadmap_task_status(conn, task_id, "termine")
  updated <- list_roadmap_tasks(conn, dossier_id = dossier_id)
  testthat::expect_equal(updated[updated[["id"]] == task_id]$status[[1]], "termine")

  update_roadmap_task(
    conn,
    task_id,
    task_group = "administration",
    title = "Valider la documentation projet",
    owner = "Alice Martin",
    due_date = "2026-06-22",
    importance = "critique",
    status = "en_cours"
  )
  task <- get_roadmap_task(conn, task_id)
  testthat::expect_equal(task$task_code[[1]], "351-001")
  testthat::expect_equal(task$task_group[[1]], "administration")
  testthat::expect_equal(task$title[[1]], "Valider la documentation projet")
  testthat::expect_equal(task$owner[[1]], "Alice Martin")
  testthat::expect_equal(task$due_date[[1]], "2026-06-22")
  testthat::expect_equal(task$importance[[1]], "critique")
  testthat::expect_equal(task$status[[1]], "en_cours")
})

testthat::test_that("les responsables de tâche viennent des utilisateurs REDCap synchronisés", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet assignation", PROJECT_TYPES[[1]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "352", phase = "production")
  other_project_id <- attach_redcap_project(conn, dossier_id, "353", phase = "production")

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
      project_id, "2026-06-16", "alice", "Alice", "Martin",
      "", "", "investigator", "Investigateur", "role",
      "", "", 0, 0,
      0, 0, 0, 0, 0,
      0, 0, 0, now_iso()
    )
  )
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
      other_project_id, "2026-06-16", "bruno", "Bruno", "Durand",
      "", "", "investigator", "Investigateur", "role",
      "", "", 0, 0,
      0, 0, 0, 0, 0,
      0, 0, 0, now_iso()
    )
  )

  choices <- task_owner_choices(conn, redcap_project_id = project_id)
  testthat::expect_equal(unname(choices), "Alice Martin")
  testthat::expect_false("Bruno Durand" %in% unname(choices))

  task_id <- insert_roadmap_task(
    conn,
    dossier_id,
    "administration",
    "Planifier la réunion",
    owner = "Alice Martin",
    redcap_project_id = project_id,
    source_template = "manual"
  )
  task <- list_roadmap_tasks(conn, dossier_id = dossier_id)
  testthat::expect_equal(task$id[[1]], task_id)
  testthat::expect_equal(task$owner[[1]], "Alice Martin")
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
