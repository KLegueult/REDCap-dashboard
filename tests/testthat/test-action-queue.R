testthat::test_that("la file d'action remonte roadmap, inactivité et qualité", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet action", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "500", is_inclusion_source = TRUE)
  insert_roadmap_task(conn, dossier_id, "Réglementaire", "Valider DPO", due_date = "2026-06-01")
  add_inclusion_snapshot(conn, dossier_id, project_id, "2026-06-13", 10, "2026-05-01")
  DBI::dbExecute(
    conn,
    "INSERT INTO data_quality_snapshots(
      redcap_project_id, snapshot_date, rule_count, active_errors,
      new_errors, resolved_errors, source, created_at
    ) VALUES (?, '2026-06-13', 12, 3, 1, 0, 'test', ?)",
    params = list(project_id, now_iso())
  )

  actions <- list_action_queue(conn, reference_date = "2026-06-13")
  testthat::expect_true(all(c("Roadmap", "Inclusions", "Qualité") %in% actions$categorie))
})

testthat::test_that("la première page expose projets, indicateurs et actions lisibles", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet portefeuille", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "600", phase = "production", is_inclusion_source = TRUE)
  insert_roadmap_task(conn, dossier_id, "Réglementaire", "Valider DPO", due_date = "2026-06-01")
  add_inclusion_snapshot(conn, dossier_id, project_id, "2026-06-13", 25, "2026-06-10")
  DBI::dbExecute(
    conn,
    "INSERT INTO record_metric_snapshots(
      redcap_project_id, snapshot_date, total_records, total_rows,
      dag_count, event_count, repeating_instrument_count, created_at
    ) VALUES (?, '2026-06-13', 25, 25, 1, 1, 0, ?)",
    params = list(project_id, now_iso())
  )

  cards <- dashboard_key_indicators(conn, reference_date = "2026-06-13")
  projects <- dashboard_project_matrix(conn, reference_date = "2026-06-13")
  actions <- dashboard_priority_actions(conn, reference_date = "2026-06-13")
  indicators <- dashboard_main_indicators(conn, reference_date = "2026-06-13")

  testthat::expect_true(all(c("Projets REDCap", "Records", "Inclusions 30 j", "Alertes critiques") %in% cards$label))
  testthat::expect_equal(cards[cards$label == "Projets REDCap", ]$value[[1]], "1")
  testthat::expect_true(all(c("Dossier", "PID", "Records", "Inclusions 30 j", "Alertes critiques") %in% names(projects)))
  testthat::expect_equal(projects$PID[[1]], "600")
  testthat::expect_true(all(c("Priorité", "Dossier", "Sujet", "À vérifier", "Échéance") %in% names(actions)))
  testthat::expect_true(any(actions$Sujet == "Roadmap"))
  testthat::expect_true(all(c("Indicateur", "Valeur", "Contexte", "Niveau") %in% names(indicators)))
})

testthat::test_that("la première page expose le suivi simple des tâches", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet tâches dashboard", PROJECT_TYPES[[1]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "601", phase = "production")
  insert_roadmap_task(
    conn,
    dossier_id,
    "administration",
    "Planifier le comité",
    due_date = "2026-06-21",
    importance = "critique",
    redcap_project_id = project_id,
    owner = "Alice Martin",
    source_template = "manual"
  )
  insert_roadmap_task(
    conn,
    dossier_id,
    "administration",
    "Archiver la tâche terminée",
    due_date = "2026-06-19",
    importance = "basse",
    redcap_project_id = project_id,
    status = "termine",
    source_template = "manual"
  )
  insert_roadmap_task(
    conn,
    dossier_id,
    "administration",
    "Annuler la tâche obsolète",
    due_date = "2026-06-19",
    importance = "basse",
    redcap_project_id = project_id,
    status = "non_applicable",
    source_template = "manual"
  )

  tasks <- dashboard_project_tasks(conn)

  testthat::expect_true(all(c("ID", "Dossier", "PID", "Type", "Tâche", "Assigné à", "Importance", "Créée le", "Échéance", "Statut") %in% names(tasks)))
  testthat::expect_equal(nrow(tasks), 1)
  testthat::expect_true(grepl("601-001", tasks$ID[[1]], fixed = TRUE))
  testthat::expect_equal(tasks$Dossier[[1]], "Projet tâches dashboard")
  testthat::expect_equal(tasks$PID[[1]], "601")
  testthat::expect_equal(tasks$Type[[1]], "Administration")
  testthat::expect_equal(tasks$`Assigné à`[[1]], "Alice Martin")
  testthat::expect_true(grepl("Critique", tasks$Importance[[1]], fixed = TRUE))
  testthat::expect_equal(tasks$Échéance[[1]], "2026-06-21")
  testthat::expect_true(nzchar(tasks$`Créée le`[[1]]))
  testthat::expect_true(grepl("À faire", tasks$Statut[[1]], fixed = TRUE))
  testthat::expect_false(any(grepl("terminée|obsolète", tasks$Tâche)))
})
