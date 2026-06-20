testthat::test_that("les tableaux et exports restent bornés au PID sélectionné", {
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
      (?, '2026-06-14', 'urology_score', 'urocap_only', 'radio', 'Score', '0, Non | 1, Oui', 0, 0, 0, 0, ?),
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

  forms_351 <- forms_completion(conn, dossier_id, project_351)
  testthat::expect_equal(unique(forms_351$pid), "351")
  testthat::expect_setequal(forms_351$form_name, c("demographics", "exposome_only"))

  dictionary_351 <- dossier_data_dictionary_export(conn, dossier_id, project_351)
  testthat::expect_equal(unique(dictionary_351$pid), "351")
  testthat::expect_setequal(dictionary_351$formulaire, c("demographics", "exposome_only"))

  displayed_dictionary_351 <- dossier_data_dictionary(conn, dossier_id, project_351)
  testthat::expect_equal(unique(displayed_dictionary_351$PID), "351")
  testthat::expect_setequal(displayed_dictionary_351$Formulaire, c("demographics", "exposome_only"))

  ctx_351 <- resolve_selected_context(conn, dossier_id, project_351)
  displayed_dictionary_all <- dossier_data_dictionary(conn, dossier_id)
  displayed_dictionary_scoped <- filter_selected_context_rows(ctx_351, displayed_dictionary_all)
  testthat::expect_equal(unique(displayed_dictionary_scoped$PID), "351")
  testthat::expect_false("urocap_only" %in% displayed_dictionary_scoped$Formulaire)

  mapping_351 <- dossier_choice_mapping_export(conn, dossier_id, project_351)
  testthat::expect_equal(unique(mapping_351$pid), "351")
  testthat::expect_equal(unique(mapping_351$variable), "exposome_level")

  subset_351 <- record_export_dictionary_subset(conn, project_351)
  testthat::expect_equal(unique(subset_351$dictionary$pid), "351")
  testthat::expect_equal(unique(subset_351$mapping$pid), "351")

  zip_file <- tempfile(fileext = ".zip")
  write_dictionary_export_zip(conn, dossier_id, zip_file, redcap_project_id = project_351)
  extract_dir <- tempfile("dictionary_project_scope_")
  dir.create(extract_dir, recursive = TRUE)
  on.exit(unlink(extract_dir, recursive = TRUE, force = TRUE), add = TRUE)
  utils::unzip(zip_file, exdir = extract_dir)
  exported_dictionary <- data.table::fread(file.path(extract_dir, "dictionnaire.csv"))
  manifest <- jsonlite::fromJSON(file.path(extract_dir, "manifest.json"), simplifyVector = FALSE)

  testthat::expect_equal(as.character(unique(exported_dictionary$pid)), "351")
  testthat::expect_equal(manifest$counts$redcap_projects, 1)
  testthat::expect_equal(manifest$redcap_projects[[1]]$pid, "351")
})
