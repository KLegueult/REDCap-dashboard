testthat::test_that("un dossier est inactif après 30 jours sans inclusion", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet inactif", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "200", is_inclusion_source = TRUE)
  add_inclusion_snapshot(
    conn, dossier_id, project_id,
    snapshot_date = "2026-06-13",
    included_count = 12,
    last_inclusion_date = "2026-05-01"
  )

  alerts <- inactivity_alerts(conn, reference_date = "2026-06-13", threshold_days = 30)
  testthat::expect_equal(nrow(alerts), 1)
  testthat::expect_equal(alerts$days_since_last_inclusion[[1]], 43)
})

