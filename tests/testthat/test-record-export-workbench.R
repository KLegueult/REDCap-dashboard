testthat::test_that("l'atelier export borne les choix au Projet REDCap", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Dossier export", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_351 <- attach_redcap_project(conn, dossier_id, "351", is_inclusion_source = TRUE)
  project_27 <- attach_redcap_project(conn, dossier_id, "27", is_inclusion_source = FALSE)

  DBI::dbExecute(
    conn,
    "INSERT INTO arm_snapshots(redcap_project_id, snapshot_date, arm_num, arm_name, created_at)
     VALUES
       (?, '2026-06-14', 1, 'Bras 1', ?),
       (?, '2026-06-14', 9, 'Bras hors scope', ?)",
    params = list(project_351, now_iso(), project_27, now_iso())
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO dag_snapshots(redcap_project_id, snapshot_date, unique_group_name, data_access_group_name, data_access_group_id, created_at)
     VALUES
       (?, '2026-06-14', 'site_a', 'Site A', 10, ?),
       (?, '2026-06-14', 'site_legacy', 'Site hors scope', 99, ?)",
    params = list(project_351, now_iso(), project_27, now_iso())
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO event_snapshots(redcap_project_id, snapshot_date, event_name, unique_event_name, arm_num, arm_name, custom_event_label, created_at)
     VALUES
       (?, '2026-06-14', 'Baseline', 'baseline_arm_1', 1, 'Bras 1', '', ?),
       (?, '2026-06-14', 'Mois 1', 'month_1_arm_1', 1, 'Bras 1', '', ?),
       (?, '2026-06-14', 'Ancien', 'legacy_arm_9', 9, 'Bras hors scope', '', ?)",
    params = list(project_351, now_iso(), project_351, now_iso(), project_27, now_iso())
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO form_snapshots(redcap_project_id, snapshot_date, form_name, created_at)
     VALUES
       (?, '2026-06-14', 'demographics', ?),
       (?, '2026-06-14', 'followup', ?),
       (?, '2026-06-14', 'legacy_form', ?)",
    params = list(project_351, now_iso(), project_351, now_iso(), project_27, now_iso())
  )

  choices <- record_export_scope_choices(
    conn,
    project_351,
    selected_arms = c("1", "9"),
    selected_dags = c("site_a", "site_legacy"),
    selected_events = c("baseline_arm_1", "legacy_arm_9"),
    selected_forms = c("demographics", "followup", "legacy_form")
  )

  testthat::expect_true(choices$valid)
  testthat::expect_equal(unname(choices$arms), "1")
  testthat::expect_equal(unname(choices$dags), "site_a")
  testthat::expect_setequal(unname(choices$events), c("baseline_arm_1", "month_1_arm_1"))
  testthat::expect_setequal(unname(choices$forms), c("demographics", "followup"))
  testthat::expect_equal(choices$selected_arms, "1")
  testthat::expect_equal(choices$selected_dags, "site_a")
  testthat::expect_equal(choices$selected_events, "baseline_arm_1")
  testthat::expect_setequal(choices$selected_forms, c("demographics", "followup"))
})

testthat::test_that("l'atelier export conserve les variables de plusieurs formulaires", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Dossier export", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "351", is_inclusion_source = TRUE)

  DBI::dbExecute(
    conn,
    "INSERT INTO metadata_field_snapshots(
       redcap_project_id, snapshot_date, field_name, form_name, field_type,
       field_label, choices, required_field, identifier, is_file, is_calc, created_at
     ) VALUES
       (?, '2026-06-14', 'record_id', 'demographics', 'text', 'Identifiant', '', 1, 1, 0, 0, ?),
       (?, '2026-06-14', 'age', 'demographics', 'text', 'Age', '', 0, 0, 0, 0, ?),
       (?, '2026-06-14', 'visit_status', 'followup', 'radio', 'Statut visite', '1, Fait | 0, Non fait', 0, 0, 0, 0, ?),
       (?, '2026-06-14', 'help_text', 'followup', 'descriptive', 'Texte aide', '', 0, 0, 0, 0, ?)",
    params = list(
      project_id, now_iso(),
      project_id, now_iso(),
      project_id, now_iso(),
      project_id, now_iso()
    )
  )

  fields <- record_export_field_data(
    conn,
    project_id,
    forms = c("demographics", "followup"),
    selected_fields = c("record_id", "visit_status", "help_text")
  )

  testthat::expect_setequal(fields$dictionary$formulaire, c("demographics", "followup"))
  testthat::expect_setequal(fields$dictionary$variable, c("record_id", "age", "visit_status"))
  testthat::expect_false("help_text" %in% fields$dictionary$variable)
  testthat::expect_setequal(unname(fields$choices), c("record_id", "age", "visit_status"))
  testthat::expect_setequal(fields$selected_fields, c("record_id", "visit_status"))
  testthat::expect_equal(unique(fields$mapping$variable), "visit_status")
})

testthat::test_that("le picker signale les variables nominatives et masque les descriptives", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Dossier export", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "351", is_inclusion_source = TRUE)

  DBI::dbExecute(
    conn,
    "INSERT INTO metadata_field_snapshots(
       redcap_project_id, snapshot_date, field_name, form_name, field_type,
       field_label, choices, required_field, identifier, is_file, is_calc, created_at
     ) VALUES
       (?, '2026-06-14', 'record_id', 'demographics', 'text', 'Identifiant', '', 1, 0, 0, 0, ?),
       (?, '2026-06-14', 'nom_patient', 'demographics', 'text', 'Nom', '', 0, 1, 0, 0, ?),
       (?, '2026-06-14', 'notice', 'demographics', 'descriptive', 'Notice', '', 0, 0, 0, 0, ?)",
    params = list(
      project_id, now_iso(),
      project_id, now_iso(),
      project_id, now_iso()
    )
  )

  fields <- record_export_field_data(conn, project_id, forms = "demographics")

  testthat::expect_false("notice" %in% unname(fields$choices))
  nom_label <- names(fields$choices)[unname(fields$choices) == "nom_patient"]
  record_label <- names(fields$choices)[unname(fields$choices) == "record_id"]
  testthat::expect_true(grepl("nominatif", nom_label, fixed = TRUE))
  testthat::expect_false(grepl("nominatif", record_label, fixed = TRUE))
})

testthat::test_that("l'export records conserve les colonnes checkbox d'un formulaire", {
  dictionary <- list(
    dictionary = data.table::data.table(
      formulaire = c("followup", "followup", "followup"),
      variable = c("record_id", "visit_status", "symptoms"),
      type_redcap = c("text", "radio", "checkbox")
    ),
    mapping = data.table::data.table(
      formulaire = c("followup", "followup"),
      variable = c("symptoms", "symptoms"),
      colonne_export = c("symptoms___1", "symptoms___2"),
      type_redcap = c("checkbox", "checkbox"),
      code = c("1", "2")
    )
  )
  records <- data.table::data.table(
    record_id = c("1", "2"),
    redcap_event_name = c("baseline_arm_1", "baseline_arm_1"),
    visit_status = c("1", "0"),
    symptoms___1 = c("1", "0"),
    symptoms___2 = c("0", "1"),
    followup_complete = c("2", "2")
  )

  columns <- record_export_form_columns(records, dictionary, "followup")

  testthat::expect_true(all(c("symptoms___1", "symptoms___2") %in% columns))
  testthat::expect_true(all(c("record_id", "visit_status", "followup_complete") %in% columns))

  rows <- record_export_rows_for_form(records, "followup", columns)
  testthat::expect_equal(records[rows, symptoms___1], c("1", "0"))
})

testthat::test_that("la requête d'export records normalise les valeurs utilisateur", {
  request <- record_export_request(
    redcap_project_id = "351",
    arms = c("1", "1", ""),
    dags = c("site_a", "site_a", ""),
    events = c("baseline_arm_1", NA),
    forms = c("demographics", "followup", "demographics"),
    fields = c("record_id", "visit_status"),
    filter_logic = "  [visit_status] = '1'  "
  )

  testthat::expect_s3_class(request, "record_export_request")
  testthat::expect_equal(request$redcap_project_id, 351L)
  testthat::expect_equal(request$arms, "1")
  testthat::expect_equal(request$dags, "site_a")
  testthat::expect_equal(request$events, "baseline_arm_1")
  testthat::expect_equal(request$forms, c("demographics", "followup"))
  testthat::expect_equal(request$fields, c("record_id", "visit_status"))
  testthat::expect_equal(request$filter_logic, "[visit_status] = '1'")
  testthat::expect_error(record_export_request(NA), "Projet REDCap requis")
})

testthat::test_that("le téléchargement records garde un nom ZIP stable", {
  ctx <- structure(
    list(
      valid = TRUE,
      pid = "351",
      dossier_title = "Exposome"
    ),
    class = "selected_context"
  )
  slug <- function(x) {
    x <- tolower(trimws(as.character(x)))
    x <- gsub("[^a-z0-9]+", "-", x)
    gsub("(^-+|-+$)", "", x)
  }

  filename <- record_export_download_filename(
    ctx,
    recipe_name = "Cohorte analysable",
    export_slug = slug,
    date = as.Date("2026-06-15")
  )
  fallback <- record_export_download_filename(
    NULL,
    export_slug = slug,
    date = as.Date("2026-06-15")
  )

  testthat::expect_equal(filename, "redcap-pack-enregistrements-pid-351-cohorte-analysable-20260615.zip")
  testthat::expect_equal(fallback, "redcap-pack-enregistrements-selection-20260615.zip")
})

testthat::test_that("une erreur d'export records produit un ZIP lisible", {
  request <- record_export_request(
    redcap_project_id = 351,
    forms = "followup",
    fields = "record_id"
  )
  zip_file <- tempfile(fileext = ".zip")
  write_record_export_error_zip(zip_file, "Projet REDCap requis.", request = request)

  listing <- utils::unzip(zip_file, list = TRUE)
  testthat::expect_true(all(c("erreur_export.txt", "manifest.json") %in% listing$Name))
  testthat::expect_false(any(grepl("\\.html$", listing$Name)))

  extract_dir <- tempfile("records_export_error_")
  dir.create(extract_dir, recursive = TRUE)
  on.exit(unlink(extract_dir, recursive = TRUE, force = TRUE), add = TRUE)
  utils::unzip(zip_file, exdir = extract_dir)
  message <- readLines(file.path(extract_dir, "erreur_export.txt"), warn = FALSE)
  manifest <- jsonlite::fromJSON(file.path(extract_dir, "manifest.json"), simplifyVector = FALSE)

  testthat::expect_true(any(grepl("Projet REDCap requis", message, fixed = TRUE)))
  testthat::expect_equal(manifest$export_type, "records_error")
  testthat::expect_equal(manifest$parameters$forms[[1]], "followup")
  testthat::expect_false(manifest$privacy$raw_records_included)
})
