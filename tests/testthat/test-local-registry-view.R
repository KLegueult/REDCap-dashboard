testthat::test_that("la vue Registre local borne les snapshots au Contexte de sélection", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Dossier multi-PID", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_27 <- attach_redcap_project(conn, dossier_id, "27", is_inclusion_source = TRUE)
  project_351 <- attach_redcap_project(conn, dossier_id, "351", is_inclusion_source = FALSE)

  DBI::dbExecute(
    conn,
    "INSERT INTO metadata_field_snapshots(
      redcap_project_id, snapshot_date, field_name, form_name, field_type,
      field_label, choices, required_field, identifier, is_file, is_calc, created_at
    ) VALUES
      (?, '2026-06-14', 'urology_score', 'urocap_only', 'radio', 'Score UROCap', '0, Non | 1, Oui', 0, 0, 0, 0, ?),
      (?, '2026-06-14', 'exposome_level', 'exposome_only', 'radio', 'Exposition', '0, Non | 1, Oui', 0, 0, 0, 0, ?)",
    params = list(project_27, now_iso(), project_351, now_iso())
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO form_snapshots(
      redcap_project_id, snapshot_date, form_name, field_count,
      required_count, identifier_count, file_field_count, calc_field_count,
      is_repeating, pct_complete, records_with_data, created_at
    ) VALUES
      (?, '2026-06-14', 'urocap_only', 1, 0, 0, 0, 0, 0, 80, 2, ?),
      (?, '2026-06-14', 'exposome_only', 1, 0, 0, 0, 0, 0, 60, 120, ?)",
    params = list(project_27, now_iso(), project_351, now_iso())
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO log_activity_snapshots(
      redcap_project_id, snapshot_date, days, total_events, active_users,
      records_touched, exports, record_deletes, permission_changes, created_at
    ) VALUES
      (?, '2026-06-14', 30, 10, 1, 2, 0, 0, 0, ?),
      (?, '2026-06-14', 30, 20, 2, 3, 1, 0, 0, ?)",
    params = list(project_27, now_iso(), project_351, now_iso())
  )

  ctx_351 <- resolve_selected_context(conn, dossier_id, project_351)
  dictionary_351 <- local_registry_dictionary(conn, ctx_351)
  forms_351 <- local_registry_form_snapshots(conn, ctx_351)
  logs_351 <- local_registry_log_activity_snapshots(conn, ctx_351)

  testthat::expect_equal(unique(dictionary_351$PID), "351")
  testthat::expect_setequal(dictionary_351$Formulaire, "exposome_only")
  testthat::expect_equal(unique(forms_351$pid), "351")
  testthat::expect_equal(unique(forms_351$form_name), "exposome_only")
  testthat::expect_equal(unique(logs_351$pid), "351")
  testthat::expect_equal(logs_351$total_events[[1]], 20)

  ctx_all <- resolve_selected_context(conn, dossier_id)
  testthat::expect_setequal(local_registry_form_snapshots(conn, ctx_all)$pid, c("27", "351"))
})
