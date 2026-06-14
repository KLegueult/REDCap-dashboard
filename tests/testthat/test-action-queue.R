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

