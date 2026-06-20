testthat::test_that("la projection fiche Dossier projet borne les sorties au Contexte de sélection", {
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
      (?, '2026-06-14', 'record_id', 'demographics', 'text', 'ID 27', '', 1, 1, 0, 0, ?),
      (?, '2026-06-14', 'urology_score', 'urocap_only', 'radio', 'Score UROCap', '0, Non | 1, Oui', 0, 0, 0, 0, ?),
      (?, '2026-06-14', 'record_id', 'demographics', 'text', 'ID 351', '', 1, 1, 0, 0, ?),
      (?, '2026-06-14', 'exposome_level', 'exposome_only', 'radio', 'Exposition', '0, Non | 1, Oui', 0, 0, 0, 0, ?)",
    params = list(
      project_27, now_iso(),
      project_27, now_iso(),
      project_351, now_iso(),
      project_351, now_iso()
    )
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO form_snapshots(
      redcap_project_id, snapshot_date, form_name, field_count,
      required_count, identifier_count, file_field_count, calc_field_count,
      is_repeating, pct_complete, records_with_data, created_at
    ) VALUES
      (?, '2026-06-14', 'demographics', 1, 1, 1, 0, 0, 0, 100, 3, ?),
      (?, '2026-06-14', 'urocap_only', 1, 0, 0, 0, 0, 0, 80, 2, ?),
      (?, '2026-06-14', 'demographics', 1, 1, 1, 0, 0, 0, 100, 538, ?),
      (?, '2026-06-14', 'exposome_only', 1, 0, 0, 0, 0, 0, 60, 120, ?)",
    params = list(
      project_27, now_iso(),
      project_27, now_iso(),
      project_351, now_iso(),
      project_351, now_iso()
    )
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO inclusion_snapshots(
      dossier_id, redcap_project_id, snapshot_date, included_count,
      included_7_days, included_30_days, daily_rate_30_days,
      last_inclusion_date, records_evaluated, source, created_at
    ) VALUES
      (?, ?, '2026-06-14', 27, 1, 3, 0.1, '2026-06-12', 30, 'api', ?),
      (?, ?, '2026-06-14', 351, 7, 30, 1.0, '2026-06-14', 400, 'api', ?)",
    params = list(
      dossier_id, project_27, now_iso(),
      dossier_id, project_351, now_iso()
    )
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO inclusion_daily_snapshots(
      redcap_project_id, snapshot_date, inclusion_date, included_count, created_at
    ) VALUES
      (?, '2026-06-14', '2026-06-12', 27, ?),
      (?, '2026-06-14', '2026-06-14', 351, ?)",
    params = list(project_27, now_iso(), project_351, now_iso())
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO form_activity_daily_snapshots(
      redcap_project_id, snapshot_date, activity_date, form_name,
      completion_events, lock_events, unlock_events, created_at
    ) VALUES
      (?, '2026-06-14', '2026-06-12', 'urocap_only', 27, 2, 0, ?),
      (?, '2026-06-14', '2026-06-14', 'exposome_only', 35, 4, 1, ?)",
    params = list(project_27, now_iso(), project_351, now_iso())
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO user_snapshots(
      redcap_project_id, snapshot_date, username, firstname, lastname, email,
      expiration, unique_role_name, role_label, permission_type, dag_unique_name,
      dag_label, data_export, direct_form_count, has_sensitive_rights, design,
      user_rights, api_export, api_import, record_delete, logging,
      data_quality_execute, created_at
    ) VALUES
      (?, '2026-06-14', 'uro_user', 'Uro', 'User', 'uro@example.test', NULL,
       'uro_role', 'UROCap', 'role', NULL, NULL, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, ?),
      (?, '2026-06-14', 'exposome_user', 'Expo', 'User', 'expo@example.test', NULL,
       'expo_role', 'Exposome', 'role', NULL, NULL, 2, 0, 1, 0, 0, 1, 0, 0, 0, 0, ?)",
    params = list(project_27, now_iso(), project_351, now_iso())
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO user_activity_daily_snapshots(
      redcap_project_id, snapshot_date, activity_date, username, login_count,
      activity_count, inclusion_count, completion_events, lock_events,
      unlock_events, created_at
    ) VALUES
      (?, '2026-06-14', '2026-06-14', 'uro_user', 1, 4, 1, 0, 0, 0, ?),
      (?, '2026-06-14', '2026-06-14', 'exposome_user', 2, 8, 7, 1, 0, 0, ?)",
    params = list(project_27, now_iso(), project_351, now_iso())
  )

  ctx_351 <- resolve_selected_context(conn, dossier_id, project_351)

  projects <- dossier_detail_projects(conn, ctx_351)
  testthat::expect_equal(projects$pid, "351")

  structure <- dossier_detail_structure_indicators(conn, ctx_351)
  testthat::expect_equal(unique(structure$PID), "351")

  cards <- dossier_detail_dictionary_cards(conn, ctx_351)
  testthat::expect_equal(cards$value[cards$label == "Champs"], "2")
  testthat::expect_equal(cards$value[cards$label == "Formulaires"], "2")

  inclusions <- dossier_detail_inclusion_snapshots(conn, ctx_351)
  testthat::expect_equal(inclusions$included_count, 351)

  forms <- dossier_detail_forms_completion(conn, ctx_351)
  testthat::expect_equal(unique(forms$pid), "351")
  testthat::expect_setequal(forms$form_name, c("demographics", "exposome_only"))
  testthat::expect_false("urocap_only" %in% forms$form_name)

  cards <- dossier_detail_recording_cards(conn, ctx_351)
  testthat::expect_equal(cards$value[cards$label == "Inclusions datées"], "351")
  testthat::expect_equal(cards$value[cards$label == "Complétions log"], "35")
  testthat::expect_equal(cards$value[cards$label == "Verrouillages"], "4")

  timeline <- dossier_detail_recording_timeline(conn, ctx_351)
  testthat::expect_equal(sum(timeline$inclusions), 351)
  testthat::expect_equal(sum(timeline$completions), 35)

  users <- dossier_detail_user_directory(conn, ctx_351)
  testthat::expect_equal(unique(users$PID), "351")
  testthat::expect_equal(users$Utilisateur, "exposome_user")

  activity <- dossier_detail_user_activity_timeline(conn, ctx_351)
  testthat::expect_equal(activity$username, "exposome_user")
  testthat::expect_equal(activity$activite, 8)

  roles <- dossier_detail_users_by_role(conn, ctx_351)
  testthat::expect_equal(roles$role_display, "Exposome")
  testthat::expect_equal(roles$utilisateurs, 1)

  access <- dossier_detail_access_security_summary(conn, ctx_351, reference_date = "2026-06-15")
  testthat::expect_equal(access$valeur[access$indicateur == "Utilisateurs"], "1")
  testthat::expect_equal(access$valeur[access$indicateur == "Droits sensibles"], "1")
})
