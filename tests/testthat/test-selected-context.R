testthat::test_that("le contexte de sélection distingue tous les PID et un Projet REDCap", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Dossier multi-PID", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_27 <- attach_redcap_project(conn, dossier_id, "27", is_inclusion_source = TRUE)
  project_351 <- attach_redcap_project(conn, dossier_id, "351", is_inclusion_source = FALSE)

  ctx_all <- resolve_selected_context(conn, dossier_id)
  testthat::expect_true(ctx_all$valid)
  testthat::expect_equal(ctx_all$scope, "dossier")
  testthat::expect_true(is.na(ctx_all$redcap_project_id))
  testthat::expect_setequal(ctx_all$project_ids, c(project_27, project_351))
  testthat::expect_equal(ctx_all$pid_source_project_id, project_27)
  testthat::expect_equal(ctx_all$pid_source, "27")
  testthat::expect_equal(ctx_all$label, "Tous les PID")

  ctx_351 <- resolve_selected_context(conn, dossier_id, project_351)
  testthat::expect_true(ctx_351$valid)
  testthat::expect_equal(ctx_351$scope, "redcap_project")
  testthat::expect_equal(ctx_351$redcap_project_id, project_351)
  testthat::expect_equal(ctx_351$pid, "351")
  testthat::expect_equal(ctx_351$project_ids, project_351)
  testthat::expect_equal(ctx_351$label, "PID 351")
})

testthat::test_that("un Projet REDCap hors Dossier projet échoue fermé", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Dossier cible", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_351 <- attach_redcap_project(conn, dossier_id, "351", is_inclusion_source = TRUE)
  other_dossier_id <- create_dossier(conn, "Autre dossier", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  other_project_id <- attach_redcap_project(conn, other_dossier_id, "27", is_inclusion_source = TRUE)

  ctx <- resolve_selected_context(conn, dossier_id, other_project_id)
  testthat::expect_false(ctx$valid)
  testthat::expect_true(is.na(selected_context_project_id(ctx)))
  testthat::expect_error(
    selected_context_project_id(ctx, require = TRUE),
    "hors dossier"
  )

  rows <- data.table::data.table(
    dossier_id = c(dossier_id, other_dossier_id),
    redcap_project_id = c(project_351, other_project_id),
    pid = c("351", "27"),
    value = c("ok", "hors scope")
  )
  testthat::expect_equal(nrow(filter_selected_context_rows(ctx, rows)), 0)
})

testthat::test_that("un export records exige un Projet REDCap unique", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Dossier export", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "351", is_inclusion_source = TRUE)

  ctx_all <- resolve_selected_context(conn, dossier_id)
  testthat::expect_true(is.na(selected_context_project_id(ctx_all)))
  testthat::expect_error(
    selected_context_project_id(ctx_all, require = TRUE),
    "Projet REDCap requis"
  )

  ctx_project <- resolve_selected_context(conn, dossier_id, project_id)
  testthat::expect_equal(selected_context_project_id(ctx_project, require = TRUE), project_id)
})

testthat::test_that("le filtrage du contexte de sélection borne les lignes sans fallback implicite", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Dossier multi-PID", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_27 <- attach_redcap_project(conn, dossier_id, "27", is_inclusion_source = TRUE)
  project_351 <- attach_redcap_project(conn, dossier_id, "351", is_inclusion_source = FALSE)
  other_dossier_id <- create_dossier(conn, "Autre dossier", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  other_project_id <- attach_redcap_project(conn, other_dossier_id, "999", is_inclusion_source = TRUE)

  ctx_all <- resolve_selected_context(conn, dossier_id)
  ctx_351 <- resolve_selected_context(conn, dossier_id, project_351)

  rows <- data.table::data.table(
    dossier_id = c(dossier_id, dossier_id, other_dossier_id),
    redcap_project_id = c(project_27, project_351, other_project_id),
    pid = c("27", "351", "999"),
    value = c("pid27", "pid351", "other")
  )
  testthat::expect_setequal(filter_selected_context_rows(ctx_all, rows)$value, c("pid27", "pid351"))
  testthat::expect_equal(filter_selected_context_rows(ctx_351, rows)$value, "pid351")

  dossier_signal_rows <- data.table::data.table(
    dossier_id = c(dossier_id, dossier_id, dossier_id),
    pid = c("27", "351", NA_character_),
    value = c("pid27", "pid351", "dossier")
  )
  testthat::expect_setequal(filter_selected_context_rows(ctx_351, dossier_signal_rows)$value, c("pid351", "dossier"))

  upper_pid_rows <- data.table::data.table(
    PID = c("27", "351", "999"),
    value = c("pid27", "pid351", "other")
  )
  testthat::expect_equal(filter_selected_context_rows(ctx_351, upper_pid_rows)$value, "pid351")

  dossier_only_rows <- data.table::data.table(
    dossier_id = c(dossier_id, dossier_id, other_dossier_id),
    value = c("a", "b", "other")
  )
  testthat::expect_setequal(filter_selected_context_rows(ctx_all, dossier_only_rows)$value, c("a", "b"))
  testthat::expect_equal(nrow(filter_selected_context_rows(ctx_351, dossier_only_rows)), 0)

  unscoped_rows <- data.table::data.table(value = c("a", "b"))
  testthat::expect_equal(nrow(filter_selected_context_rows(ctx_all, unscoped_rows)), 0)
})
