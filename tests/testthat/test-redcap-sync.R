json_response <- function(x) {
  list(
    status = 200L,
    text = jsonlite::toJSON(x, dataframe = "rows", auto_unbox = TRUE, na = "null")
  )
}

csv_response <- function(lines) {
  list(status = 200L, text = paste(lines, collapse = "\n"))
}

default_redcap_transport <- function(overrides = list()) {
  responses <- list(
    version = list(status = 200L, text = "15.0.1"),
    project = json_response(data.frame(
      project_title = "Cohorte API",
      in_production = 1,
      purpose = "2",
      creation_time = "2026-01-01 09:00",
      production_time = "2026-02-01 09:00",
      project_pi_firstname = "Alice",
      project_pi_lastname = "Martin",
      project_pi_email = "alice.martin@example.org",
      is_longitudinal = 1,
      surveys_enabled = 1,
      scheduling_enabled = 0,
      randomization_enabled = 0,
      has_repeating_instruments_or_events = 1,
      stringsAsFactors = FALSE
    )),
    metadata = json_response(data.frame(
      field_name = c("record_id", "date_inclusion", "age", "visit_status"),
      form_name = c("demographics", "demographics", "demographics", "followup"),
      field_type = c("text", "text", "text", "radio"),
      field_label = c("ID", "<b>Date<br>inclusion</b>", "Age", "Statut visite"),
      field_note = c("", "Format attendu AAAA-MM-JJ", "", ""),
      field_annotation = c("", "", "", ""),
      section_header = c("Identification", "", "", ""),
      required_field = c("y", "y", "", ""),
      identifier = c("", "", "", ""),
      branching_logic = c("", "", "", ""),
      select_choices_or_calculations = c("", "", "", "1, <strong>Fait</strong> | 0, Non fait"),
      text_validation_type_or_show_slider_number = c("", "date_ymd", "integer", ""),
      text_validation_min = c("", "2020-01-01", "", ""),
      text_validation_max = c("", "", "", ""),
      matrix_group_name = c("", "", "", ""),
      question_number = c("", "Q1", "Q2", "Q3"),
      stringsAsFactors = FALSE
    )),
    record = csv_response(c(
      "record_id,date_inclusion,redcap_data_access_group,redcap_event_name,redcap_repeat_instrument,demographics_complete,followup_complete,visit_status",
      "1,2026-06-01,site_a,baseline_arm_1,,2,0,",
      "2,2026-06-12,site_b,baseline_arm_1,,2,2,1",
      "2,,site_b,month_1_arm_1,followup,2,0,"
    )),
    user = json_response(data.frame(
      username = c("alice", "bob"),
      firstname = c("Alice", "Bob"),
      lastname = c("Martin", "Durand"),
      email = c("alice.martin@example.org", "bob.durand@example.org"),
      expiration = c("", "2026-01-01"),
      data_access_group = c("site_a", "site_b"),
      data_export_tool = c(2, 0),
      design = c(1, 0),
      user_rights = c(1, 0),
      api_export = c(1, 0),
      stringsAsFactors = FALSE
    )),
    userRole = json_response(data.frame(
      unique_role_name = c("role_coord", "role_reader"),
      role_label = c("Coordination", "Lecture"),
      data_export_tool = c(2, 0),
      user_rights = c(1, 0),
      design = c(1, 0),
      api_export = c(1, 0),
      stringsAsFactors = FALSE
    )),
    userRoleMapping = json_response(data.frame(
      username = c("alice", "bob"),
      unique_role_name = c("role_coord", "role_reader"),
      stringsAsFactors = FALSE
    )),
    dag = json_response(data.frame(
      unique_group_name = c("site_a", "site_b"),
      data_access_group_name = c("Site A", "Site B"),
      data_access_group_id = c(10, 20),
      stringsAsFactors = FALSE
    )),
    arm = json_response(data.frame(
      arm_num = 1,
      name = "Bras 1",
      stringsAsFactors = FALSE
    )),
    event = json_response(data.frame(
      event_name = c("Baseline", "Mois 1"),
      unique_event_name = c("baseline_arm_1", "month_1_arm_1"),
      arm_num = c(1, 1),
      stringsAsFactors = FALSE
    )),
    instrument = json_response(data.frame(
      instrument_name = c("demographics", "followup"),
      instrument_label = c("Démographie", "Suivi"),
      stringsAsFactors = FALSE
    )),
    repeatingFormsEvents = json_response(data.frame(
      event_name = "month_1_arm_1",
      form_name = "followup",
      custom_form_label = "",
      stringsAsFactors = FALSE
    )),
    log = json_response(data.frame(
      username = c("alice", "bob", "alice"),
      action = c("Export data", "Delete record", "Edit record"),
      record = c("", "1", "2"),
      timestamp = c("2026-06-13 10:00", "2026-06-13 11:00", "2026-06-13 12:00"),
      stringsAsFactors = FALSE
    ))
  )

  function(endpoint, params, timeout_sec) {
    content <- params$content
    if (content %in% names(overrides)) {
      override <- overrides[[content]]
      if (is.function(override)) return(override(endpoint, params, timeout_sec))
      return(override)
    }
    responses[[content]] %||% list(status = 200L, text = "[]")
  }
}

sync_fixture <- function() {
  conn <- test_conn()
  dossier_id <- create_dossier(conn, "Projet API", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(
    conn,
    dossier_id,
    "123",
    redcap_url = "https://redcap.local/api/",
    token_key_name = "token-test",
    is_inclusion_source = TRUE
  )
  create_inclusion_rule(conn, dossier_id, project_id, "date_inclusion")
  list(conn = conn, dossier_id = dossier_id, project_id = project_id)
}

test_token_provider <- function(key, service = "redcap-dashboard") {
  testthat::expect_equal(key, "token-test")
  "TOKEN"
}

testthat::test_that("une synchronisation partielle garde les endpoints autorisés", {
  fixture <- sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  out <- sync_redcap_project(
    conn,
    fixture$project_id,
    days = 30,
    transport = default_redcap_transport(overrides = list(user = list(status = 403L, text = "Forbidden"))),
    token_provider = test_token_provider,
    snapshot_date = "2026-06-14"
  )

  testthat::expect_true(out$ok)
  caps <- latest_api_capability_snapshots(conn)
  testthat::expect_equal(caps[endpoint_name == "users"]$status, "refuse")
  testthat::expect_gt(nrow(DBI::dbGetQuery(conn, "SELECT * FROM metadata_field_snapshots")), 0)
  testthat::expect_equal(nrow(DBI::dbGetQuery(conn, "SELECT * FROM user_snapshots")), 0)

  metrics <- DBI::dbGetQuery(conn, "SELECT * FROM record_metric_snapshots")
  testthat::expect_equal(metrics$total_records[[1]], 2)
  testthat::expect_equal(metrics$total_rows[[1]], 3)

  inclusions <- DBI::dbGetQuery(conn, "SELECT * FROM inclusion_snapshots")
  testthat::expect_equal(inclusions$included_count[[1]], 2)
  testthat::expect_equal(inclusions$included_7_days[[1]], 1)
  testthat::expect_equal(inclusions$included_30_days[[1]], 2)
  testthat::expect_equal(inclusions$daily_rate_30_days[[1]], 0.07)
  testthat::expect_equal(inclusions$last_inclusion_date[[1]], "2026-06-12")
})

testthat::test_that("les utilisateurs, rôles et DAG sont mappés correctement", {
  fixture <- sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  sync_redcap_project(
    conn,
    fixture$project_id,
    transport = default_redcap_transport(),
    token_provider = test_token_provider,
    snapshot_date = "2026-06-14"
  )

  users <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM user_snapshots ORDER BY username"))
  testthat::expect_equal(users$username, c("alice", "bob"))
  testthat::expect_equal(users[username == "alice"]$role_label, "Coordination")
  testthat::expect_equal(users[username == "alice"]$dag_label, "Site A")
  testthat::expect_equal(users[username == "alice"]$has_sensitive_rights, 1)
  testthat::expect_equal(users[username == "bob"]$permission_type, "role")

  roles <- DBI::dbGetQuery(conn, "SELECT * FROM role_snapshots")
  dags <- DBI::dbGetQuery(conn, "SELECT * FROM dag_snapshots")
  arms <- DBI::dbGetQuery(conn, "SELECT * FROM arm_snapshots")
  events <- DBI::dbGetQuery(conn, "SELECT * FROM event_snapshots")
  testthat::expect_equal(nrow(roles), 2)
  testthat::expect_equal(nrow(dags), 2)
  testthat::expect_equal(nrow(arms), 1)
  testthat::expect_equal(arms$arm_name[[1]], "Bras 1")
  testthat::expect_equal(nrow(events), 2)
  testthat::expect_equal(events$unique_event_name, c("baseline_arm_1", "month_1_arm_1"))
})

testthat::test_that("un rôle utilisateur absent de l'export des rôles ne bloque pas la synchronisation", {
  fixture <- sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  out <- sync_redcap_project(
    conn,
    fixture$project_id,
    transport = default_redcap_transport(overrides = list(
      userRole = json_response(data.frame(
        unique_role_name = "role_reader",
        role_label = "Lecture",
        data_export_tool = 0,
        user_rights = 0,
        design = 0,
        api_export = 0,
        stringsAsFactors = FALSE
      ))
    )),
    token_provider = test_token_provider,
    snapshot_date = "2026-06-14"
  )

  testthat::expect_true(out$ok)
  users <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT username, unique_role_name, role_label FROM user_snapshots ORDER BY username"))
  testthat::expect_equal(users[username == "alice"]$unique_role_name, "role_coord")
  testthat::expect_true(is.na(users[username == "alice"]$role_label))
  testthat::expect_equal(users[username == "bob"]$role_label, "Lecture")
})

testthat::test_that("les records sont agrégés sans table de données individuelles", {
  fixture <- sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  sync_redcap_project(
    conn,
    fixture$project_id,
    transport = default_redcap_transport(),
    token_provider = test_token_provider,
    snapshot_date = "2026-06-14"
  )

  testthat::expect_false("records" %in% DBI::dbListTables(conn))
  all_fields <- tolower(unlist(lapply(DBI::dbListTables(conn), function(tbl) DBI::dbListFields(conn, tbl))))
  testthat::expect_false(any(all_fields %in% c("record", "record_id", "patient_id")))

  metrics <- DBI::dbGetQuery(conn, "SELECT total_records, dag_count, event_count, repeating_instrument_count FROM record_metric_snapshots")
  testthat::expect_equal(metrics$total_records[[1]], 2)
  testthat::expect_equal(metrics$dag_count[[1]], 2)
  testthat::expect_equal(metrics$event_count[[1]], 2)
  testthat::expect_equal(metrics$repeating_instrument_count[[1]], 1)

  forms <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM form_snapshots"))
  testthat::expect_equal(forms[form_name == "demographics"]$pct_complete, 100)
  testthat::expect_equal(forms[form_name == "followup"]$is_repeating, 1)
})

testthat::test_that("les indicateurs lisibles sont produits pour l'interface", {
  fixture <- sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  empty_dossier_id <- create_dossier(conn, "Projet vide", PROJECT_TYPES[[1]], generate_roadmap = FALSE)

  sync_redcap_project(
    conn,
    fixture$project_id,
    transport = default_redcap_transport(),
    token_provider = test_token_provider,
    snapshot_date = "2026-06-14"
  )

  overview <- project_overview(conn)
  testthat::expect_equal(overview$records[[1]], 2)
  testthat::expect_equal(overview$utilisateurs[[1]], 2)
  testthat::expect_equal(overview$roles[[1]], 2)
  testthat::expect_equal(overview$inclusions_30j[[1]], 2)

  cards <- dossier_indicator_cards(conn, fixture$dossier_id, reference_date = "2026-06-14")
  testthat::expect_true("Records" %in% cards$label)
  testthat::expect_true("Utilisateurs" %in% cards$label)
  testthat::expect_equal(cards$value[cards$label == "Records"], "2")
  testthat::expect_equal(cards$value[cards$label == "Inclusions 30 j"], "2")

  roles <- users_by_role(conn, fixture$dossier_id)
  testthat::expect_equal(sum(roles$utilisateurs), 2)

  forms <- forms_completion(conn, fixture$dossier_id)
  testthat::expect_true(all(c("form_name", "completion_display") %in% names(forms)))

  dictionary <- dossier_data_dictionary(conn, fixture$dossier_id)
  testthat::expect_equal(nrow(dictionary), 4)
  testthat::expect_true(all(c("Variable", "Nature", "Type analyse", "Libellé", "Modalités", "Contraintes", "REDCap", "Classe") %in% names(dictionary)))
  testthat::expect_true(any(grepl("Date", dictionary$Nature, fixed = TRUE)))
  testthat::expect_true(any(grepl("dict-type-date", dictionary$Classe, fixed = TRUE)))
  testthat::expect_true(any(grepl("Date<br>inclusion", dictionary$Libellé, fixed = TRUE)))
  testthat::expect_false(any(grepl("<strong>", dictionary$Modalités, fixed = TRUE)))
  testthat::expect_true(any(grepl("<code>1</code><span>Fait</span>", dictionary$Modalités, fixed = TRUE)))
  testthat::expect_true(any(grepl("min 2020-01-01", dictionary$Contraintes, fixed = TRUE)))

  export_dictionary <- dossier_data_dictionary_export(conn, fixture$dossier_id)
  testthat::expect_true(all(c("variable", "label", "nature", "type_analyse", "obligatoire", "nombre_modalites") %in% names(export_dictionary)))
  testthat::expect_true(any(export_dictionary$label == "Date inclusion"))
  testthat::expect_false(any(grepl("<b>|<strong>", export_dictionary$label)))

  choice_mapping <- dossier_choice_mapping_export(conn, fixture$dossier_id)
  testthat::expect_equal(choice_mapping[variable == "visit_status"]$code, c("0", "1"))
  testthat::expect_equal(choice_mapping[variable == "visit_status"]$libelle, c("Non fait", "Fait"))
  testthat::expect_false(any(choice_mapping$variable == "bmi_calc"))

  zip_file <- tempfile(fileext = ".zip")
  write_dictionary_export_zip(conn, fixture$dossier_id, zip_file)
  zip_listing <- utils::unzip(zip_file, list = TRUE)
  testthat::expect_true(all(c("dictionnaire.csv", "mapping_choix.csv") %in% zip_listing$Name))

  events <- dossier_event_dictionary(conn, fixture$dossier_id)
  testthat::expect_equal(events$`Nom unique`, c("baseline_arm_1", "month_1_arm_1"))

  arms <- dossier_arm_dictionary(conn, fixture$dossier_id)
  testthat::expect_equal(arms$Bras[[1]], "Bras 1")

  diagnostics <- dossier_sync_diagnostics(conn, dossier_id = fixture$dossier_id)
  testthat::expect_equal(diagnostics$pid[[1]], "123")
  testthat::expect_equal(diagnostics$project_info_rows[[1]], 1)
  testthat::expect_gt(diagnostics$metadata_rows[[1]], 0)
  testthat::expect_gt(diagnostics$form_rows[[1]], 0)
  testthat::expect_equal(diagnostics$user_rows[[1]], 2)
  testthat::expect_equal(diagnostics$record_metric_rows[[1]], 1)
  testthat::expect_equal(diagnostics$log_rows[[1]], 1)
  testthat::expect_gt(diagnostics$api_ok[[1]], 0)
  testthat::expect_equal(diagnostics$sync_state[[1]], "Données présentes")

  empty_cards <- dossier_indicator_cards(conn, empty_dossier_id, reference_date = "2026-06-14")
  testthat::expect_equal(empty_cards$value[empty_cards$label == "Records"], "0")
  testthat::expect_equal(nrow(users_by_role(conn, empty_dossier_id)), 0)
  testthat::expect_equal(nrow(forms_completion(conn, empty_dossier_id)), 0)
  testthat::expect_equal(nrow(dossier_sync_diagnostics(conn, dossier_id = empty_dossier_id)), 0)
})

testthat::test_that("les logs sont agrégés sans persister les identifiants de records", {
  fixture <- sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  sync_redcap_project(
    conn,
    fixture$project_id,
    transport = default_redcap_transport(),
    token_provider = test_token_provider,
    snapshot_date = "2026-06-14"
  )

  logs <- DBI::dbGetQuery(conn, "SELECT * FROM log_activity_snapshots")
  testthat::expect_equal(logs$total_events[[1]], 3)
  testthat::expect_equal(logs$exports[[1]], 1)
  testthat::expect_equal(logs$record_deletes[[1]], 1)
  testthat::expect_equal(logs$records_touched[[1]], 2)
  testthat::expect_false(any(tolower(DBI::dbListFields(conn, "log_activity_snapshots")) %in% c("record", "record_id")))
})

testthat::test_that("les agrégats enregistrements et utilisateurs restent anonymisés", {
  fixture <- sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  sync_redcap_project(
    conn,
    fixture$project_id,
    transport = default_redcap_transport(overrides = list(
      record = csv_response(c(
        "record_id,date_inclusion,redcap_data_access_group,redcap_event_name,redcap_repeat_instrument,demographics_complete,followup_complete,visit_status",
        "1,2026-06-01,site_a,baseline_arm_1,,2,1,",
        "2,2026-06-12,site_b,baseline_arm_1,,1,2,1",
        "3,2026-06-12,site_b,baseline_arm_1,,0,0,"
      )),
      log = json_response(data.frame(
        username = c("alice", "alice", "alice", "bob", "bob", "bob"),
        action = c(
          "Login",
          "Create record",
          "Update demographics_complete = 2",
          "Lock record for demographics",
          "Unlock record for demographics",
          "Create record"
        ),
        record = c("", "1", "1", "1", "1", "999"),
        timestamp = c(
          "2026-06-01 08:00",
          "2026-06-01 08:30",
          "2026-06-02 09:00",
          "2026-06-03 10:00",
          "2026-06-04 10:00",
          "2026-06-05 10:00"
        ),
        stringsAsFactors = FALSE
      ))
    )),
    token_provider = test_token_provider,
    snapshot_date = "2026-06-14"
  )

  forms <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM form_snapshots WHERE form_name = 'demographics'"))
  testthat::expect_equal(forms$status_incomplete_count[[1]], 1)
  testthat::expect_equal(forms$status_unverified_count[[1]], 1)
  testthat::expect_equal(forms$status_complete_count[[1]], 1)

  inclusion_daily <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT inclusion_date, included_count FROM inclusion_daily_snapshots ORDER BY inclusion_date"))
  testthat::expect_equal(inclusion_daily$inclusion_date, c("2026-06-01", "2026-06-12"))
  testthat::expect_equal(inclusion_daily$included_count, c(1, 2))

  form_activity <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM form_activity_daily_snapshots"))
  testthat::expect_equal(sum(form_activity$completion_events), 1)
  testthat::expect_equal(sum(form_activity$lock_events), 1)
  testthat::expect_equal(sum(form_activity$unlock_events), 1)

  user_activity <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM user_activity_daily_snapshots"))
  testthat::expect_equal(sum(user_activity[username == "alice"]$login_count), 1)
  testthat::expect_equal(sum(user_activity[username == "alice"]$inclusion_count), 1)
  testthat::expect_equal(sum(user_activity[username == "alice"]$completion_events), 1)
  testthat::expect_equal(sum(user_activity[username == "bob"]$lock_events), 1)
  testthat::expect_equal(sum(user_activity[username == "bob"]$inclusion_count), 1)

  other_dossier_id <- create_dossier(conn, "Autre cohorte", PROJECT_TYPES[[1]], generate_roadmap = FALSE)
  other_project_id <- attach_redcap_project(conn, other_dossier_id, "999", is_inclusion_source = FALSE)
  DBI::dbExecute(
    conn,
    "INSERT INTO user_snapshots(
      redcap_project_id, snapshot_date, username, firstname, lastname,
      email, expiration, unique_role_name, role_label, permission_type,
      dag_unique_name, dag_label, data_export, direct_form_count,
      has_sensitive_rights, design, user_rights, api_export, api_import,
      record_delete, logging, data_quality_execute, created_at
    ) VALUES (?, '2026-06-14', 'alice2', 'Alice', 'Martin',
      'alice.martin@example.org', '', 'role_reader', 'Lecture', 'role',
      '', '', 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, ?)",
    params = list(other_project_id, now_iso())
  )

  status <- form_status_summary(conn, fixture$dossier_id)
  testthat::expect_true("À compléter" %in% names(status))
  timeline <- recording_timeline(conn, fixture$dossier_id)
  testthat::expect_equal(sum(timeline$inclusions), 3)
  testthat::expect_equal(sum(timeline$completions), 1)
  directory <- dossier_user_directory(conn, fixture$dossier_id)
  testthat::expect_true(any(grepl("Autre cohorte", directory$`Autres projets`)))

  forbidden <- c("record", "record_id", "patient_id", "nom_patient", "prenom_patient", "date_naissance")
  all_fields <- tolower(unlist(lapply(DBI::dbListTables(conn), function(tbl) DBI::dbListFields(conn, tbl))))
  testthat::expect_false(any(all_fields %in% forbidden))
})

testthat::test_that("l'export filtré des enregistrements produit un ZIP sans persister les données", {
  fixture <- sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  sync_redcap_project(
    conn,
    fixture$project_id,
    transport = default_redcap_transport(),
    token_provider = test_token_provider,
    snapshot_date = "2026-06-14"
  )

  captured <- list()
  export_transport <- function(endpoint, params, timeout_sec) {
    if (identical(params$content, "record")) {
      captured[[length(captured) + 1L]] <<- params
    }
    default_redcap_transport()(endpoint, params, timeout_sec)
  }

  zip_file <- tempfile(fileext = ".zip")
  write_records_export_zip(
    conn,
    fixture$project_id,
    zip_file,
    arms = "1",
    events = "month_1_arm_1",
    forms = "followup",
    filter_logic = "[visit_status] = '1'",
    token_provider = test_token_provider,
    transport = export_transport
  )

  testthat::expect_true(file.exists(zip_file))
  zip_listing <- utils::unzip(zip_file, list = TRUE)
  testthat::expect_true(all(c("enregistrements.csv", "dictionnaire.csv", "mapping_choix.csv") %in% zip_listing$Name))
  testthat::expect_equal(captured[[1]]$forms, "followup")
  testthat::expect_equal(captured[[1]]$events, "month_1_arm_1")
  testthat::expect_equal(captured[[1]]$filterLogic, "[visit_status] = '1'")

  extract_dir <- tempfile("records_export_")
  dir.create(extract_dir, recursive = TRUE)
  on.exit(unlink(extract_dir, recursive = TRUE, force = TRUE), add = TRUE)
  utils::unzip(zip_file, exdir = extract_dir)
  records <- data.table::fread(file.path(extract_dir, "enregistrements.csv"))
  dictionary <- data.table::fread(file.path(extract_dir, "dictionnaire.csv"))
  mapping <- data.table::fread(file.path(extract_dir, "mapping_choix.csv"))
  testthat::expect_true("record_id" %in% names(records))
  testthat::expect_equal(unique(dictionary$formulaire), "followup")
  testthat::expect_equal(unique(mapping$variable), "visit_status")
  testthat::expect_false("records" %in% DBI::dbListTables(conn))

  captured <- list()
  zip_file_arms <- tempfile(fileext = ".zip")
  write_records_export_zip(
    conn,
    fixture$project_id,
    zip_file_arms,
    arms = "1",
    token_provider = test_token_provider,
    transport = export_transport
  )
  testthat::expect_equal(captured[[1]]$events, "baseline_arm_1,month_1_arm_1")
})

testthat::test_that("sync_all_redcap_projects ne supprime pas les anciens snapshots après échec", {
  fixture <- sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  sync_redcap_project(
    conn,
    fixture$project_id,
    transport = default_redcap_transport(),
    token_provider = test_token_provider,
    snapshot_date = "2026-06-14"
  )
  before <- DBI::dbGetQuery(conn, "SELECT * FROM record_metric_snapshots")

  sync_all_redcap_projects(
    conn,
    only_active = TRUE,
    transport = function(endpoint, params, timeout_sec) list(status = 403L, text = "Forbidden"),
    token_provider = test_token_provider,
    snapshot_date = "2026-06-15"
  )
  after <- DBI::dbGetQuery(conn, "SELECT * FROM record_metric_snapshots")

  testthat::expect_equal(nrow(after), nrow(before))
  testthat::expect_equal(after$total_records, before$total_records)
  last_run <- DBI::dbGetQuery(conn, "SELECT status FROM sync_runs ORDER BY id DESC LIMIT 1")
  testthat::expect_equal(last_run$status[[1]], "failed")
})

testthat::test_that("la file d'action exploite les alertes issues de l'API", {
  fixture <- sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  sync_redcap_project(
    conn,
    fixture$project_id,
    transport = default_redcap_transport(),
    token_provider = test_token_provider,
    snapshot_date = "2026-06-14"
  )

  actions <- list_action_queue(conn, reference_date = "2026-06-14")
  testthat::expect_true("Droits" %in% actions$categorie)
  testthat::expect_true("Logs" %in% actions$categorie)
  testthat::expect_true("Formulaires" %in% actions$categorie)
  testthat::expect_true(any(grepl("droits sensibles", actions$signal)))
  testthat::expect_true(any(grepl("suppression", actions$signal)))
})
