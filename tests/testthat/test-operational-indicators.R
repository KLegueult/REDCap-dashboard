operational_json_response <- function(x) {
  list(
    status = 200L,
    text = jsonlite::toJSON(x, dataframe = "rows", auto_unbox = TRUE, na = "null")
  )
}

operational_csv_response <- function(lines) {
  list(status = 200L, text = paste(lines, collapse = "\n"))
}

operational_redcap_transport <- function(overrides = list()) {
  responses <- list(
    version = list(status = 200L, text = "15.0.1"),
    project = operational_json_response(data.frame(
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
    metadata = operational_json_response(data.frame(
      field_name = c("record_id", "date_inclusion", "age", "visit_status"),
      form_name = c("demographics", "demographics", "demographics", "followup"),
      field_type = c("text", "text", "text", "radio"),
      field_label = c("ID", "Date inclusion", "Age", "Statut visite"),
      required_field = c("y", "y", "", ""),
      identifier = c("", "", "", ""),
      branching_logic = c("", "", "", ""),
      select_choices_or_calculations = c("", "", "", "1, Fait | 0, Non fait"),
      text_validation_type_or_show_slider_number = c("", "date_ymd", "integer", ""),
      stringsAsFactors = FALSE
    )),
    record = operational_csv_response(c(
      "record_id,date_inclusion,redcap_data_access_group,redcap_event_name,redcap_repeat_instrument,demographics_complete,followup_complete,visit_status",
      "1,2026-06-01,site_a,baseline_arm_1,,2,0,",
      "2,2026-06-12,site_b,baseline_arm_1,,2,2,1",
      "2,,site_b,month_1_arm_1,followup,2,0,"
    )),
    user = operational_json_response(data.frame(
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
    userRole = operational_json_response(data.frame(
      unique_role_name = c("role_coord", "role_reader"),
      role_label = c("Coordination", "Lecture"),
      data_export_tool = c(2, 0),
      user_rights = c(1, 0),
      design = c(1, 0),
      api_export = c(1, 0),
      stringsAsFactors = FALSE
    )),
    userRoleMapping = operational_json_response(data.frame(
      username = c("alice", "bob"),
      unique_role_name = c("role_coord", "role_reader"),
      stringsAsFactors = FALSE
    )),
    dag = operational_json_response(data.frame(
      unique_group_name = c("site_a", "site_b"),
      data_access_group_name = c("Site A", "Site B"),
      data_access_group_id = c(10, 20),
      stringsAsFactors = FALSE
    )),
    arm = operational_json_response(data.frame(
      arm_num = 1,
      name = "Bras 1",
      stringsAsFactors = FALSE
    )),
    event = operational_json_response(data.frame(
      event_name = c("Baseline", "Mois 1"),
      unique_event_name = c("baseline_arm_1", "month_1_arm_1"),
      arm_num = c(1, 1),
      stringsAsFactors = FALSE
    )),
    instrument = operational_json_response(data.frame(
      instrument_name = c("demographics", "followup"),
      instrument_label = c("Démographie", "Suivi"),
      stringsAsFactors = FALSE
    )),
    repeatingFormsEvents = operational_json_response(data.frame(
      event_name = "month_1_arm_1",
      form_name = "followup",
      custom_form_label = "",
      stringsAsFactors = FALSE
    )),
    log = operational_json_response(data.frame(
      username = c("alice", "bob", "alice"),
      action = c("Export data", "Delete record", "Edit record"),
      record = c("", "1", "2"),
      timestamp = c("2026-06-13 10:00", "2026-06-13 11:00", "2026-06-13 12:00"),
      stringsAsFactors = FALSE
    ))
  )

  function(endpoint, params, timeout_sec) {
    content <- params$content
    if (content %in% names(overrides)) return(overrides[[content]])
    responses[[content]] %||% list(status = 200L, text = "[]")
  }
}

operational_sync_fixture <- function() {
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

operational_token_provider <- function(key, service = "redcap-dashboard") {
  "TOKEN"
}

testthat::test_that("les signaux opérationnels priorisent droits, audit et conformité", {
  fixture <- operational_sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  sync_redcap_project(
    conn,
    fixture$project_id,
    transport = operational_redcap_transport(),
    token_provider = operational_token_provider,
    snapshot_date = "2026-06-14"
  )

  signals <- operational_signals(conn, reference_date = "2026-06-14")
  testthat::expect_true(all(c("Droits", "Audit", "Conformité") %in% signals$categorie))
  testthat::expect_true(any(signals$severite == "haute"))
  testthat::expect_true(any(grepl("Droits sensibles", signals$signal)))
  testthat::expect_true(any(grepl("Événement d'audit", signals$signal)))

  cards <- operational_signal_cards(conn, reference_date = "2026-06-14")
  testthat::expect_true(all(c("Pilotage", "Synchronisation", "Inclusions", "Qualité", "Droits", "Audit", "Structure") %in% cards$label))

  scores <- dossier_health_scores(conn, reference_date = "2026-06-14")
  testthat::expect_equal(scores$dossier_id[[1]], fixture$dossier_id)
  testthat::expect_lt(scores$score_sante[[1]], 100)
  testthat::expect_gt(scores$score_urgence[[1]], 0)
})

testthat::test_that("les signaux de pilotage canoniques alimentent les projections", {
  fixture <- operational_sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  sync_redcap_project(
    conn,
    fixture$project_id,
    transport = operational_redcap_transport(),
    token_provider = operational_token_provider,
    snapshot_date = "2026-06-14"
  )

  canonical <- pilotage_signals(conn, reference_date = "2026-06-14")
  operational <- operational_signals(conn, reference_date = "2026-06-14")
  testthat::expect_equal(
    operational,
    canonical[, .(categorie, dossier_id, dossier, pid, signal, detail, severite)]
  )

  actions <- list_action_queue(conn, reference_date = "2026-06-14")
  canonical_actions <- canonical[actionable == TRUE, .(
    categorie = action_categorie,
    dossier_id,
    dossier,
    signal = action_signal,
    echeance,
    severite
  )][order(pilotage_severity_rank(severite), categorie, dossier)]
  testthat::expect_equal(actions, canonical_actions)

  scores <- dossier_health_scores(conn, reference_date = "2026-06-14")
  scoring <- pilotage_signal_score_summary(canonical, "dossier_id")
  expected <- scoring[dossier_id == fixture$dossier_id]$health_penalty[[1]]
  testthat::expect_equal(scores[dossier_id == fixture$dossier_id]$score_sante[[1]], max(0L, 100L - expected))
  testthat::expect_equal(PILOTAGE_SEVERITY_TABLE[severite == "haute"]$urgency_points[[1]], 3L)
})

testthat::test_that("les signaux opérationnels supportent une base sans inclusion synchronisée", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet sans inclusion", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  attach_redcap_project(conn, dossier_id, "777", is_inclusion_source = TRUE)

  signals <- operational_signals(conn, reference_date = "2026-06-14")
  testthat::expect_gt(nrow(signals), 0)
  testthat::expect_true(any(signals$signal == "PID non synchronisé"))
})

testthat::test_that("les synthèses accès, audit et readiness sont calculées par dossier", {
  fixture <- operational_sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  sync_redcap_project(
    conn,
    fixture$project_id,
    transport = operational_redcap_transport(),
    token_provider = operational_token_provider,
    snapshot_date = "2026-06-14"
  )

  access <- access_security_summary(conn, fixture$dossier_id, reference_date = "2026-06-14")
  testthat::expect_equal(access[indicateur == "Droits sensibles"]$valeur, "1")
  testthat::expect_equal(access[indicateur == "Export complet"]$valeur, "1")
  testthat::expect_equal(access[indicateur == "Gestion des droits"]$valeur, "1")

  audit <- audit_governance_summary(conn, fixture$dossier_id, reference_date = "2026-06-14")
  testthat::expect_equal(audit[indicateur == "Suppressions 30 j"]$valeur, "1")
  testthat::expect_equal(audit[indicateur == "Données personnelles non cadrées"]$valeur, "1")

  readiness <- dossier_readiness_summary(conn, fixture$dossier_id, reference_date = "2026-06-14")
  testthat::expect_true(all(c("Cadrage", "Synchronisation", "Structure", "Qualité", "Accès", "Analyse") %in% readiness$axe))
  testthat::expect_equal(readiness[axe == "Accès"]$valeur, "1")
})

testthat::test_that("la dérive de structure est détectée entre deux snapshots", {
  fixture <- operational_sync_fixture()
  conn <- fixture$conn
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  sync_redcap_project(
    conn,
    fixture$project_id,
    transport = operational_redcap_transport(),
    token_provider = operational_token_provider,
    snapshot_date = "2026-06-13"
  )

  changed_metadata <- data.frame(
    field_name = c("record_id", "date_inclusion", "age", "visit_status", "patient_phone"),
    form_name = c("demographics", "demographics", "demographics", "followup", "demographics"),
    field_type = c("text", "text", "text", "radio", "text"),
    field_label = c("ID", "Date inclusion", "Age", "Statut visite", "Téléphone patient"),
    required_field = c("y", "y", "", "", ""),
    identifier = c("", "", "", "", "y"),
    branching_logic = c("", "", "", "", ""),
    select_choices_or_calculations = c("", "", "", "1, Fait | 0, Non fait", ""),
    text_validation_type_or_show_slider_number = c("", "date_ymd", "integer", "", "phone"),
    stringsAsFactors = FALSE
  )

  sync_redcap_project(
    conn,
    fixture$project_id,
    transport = operational_redcap_transport(overrides = list(metadata = operational_json_response(changed_metadata))),
    token_provider = operational_token_provider,
    snapshot_date = "2026-06-14"
  )

  drift <- structure_drift_profile(conn)
  testthat::expect_equal(drift$champs_delta[[1]], 1)
  testthat::expect_equal(drift$identifiants_delta[[1]], 1)

  signals <- structure_change_signals(conn)
  testthat::expect_equal(nrow(signals), 1)
  testthat::expect_equal(signals$severite[[1]], "haute")

  structure <- structure_indicators(conn, fixture$dossier_id)
  testthat::expect_equal(structure$Identifiants[[1]], 1)
  testthat::expect_equal(structure$`Dérive récente`[[1]], 2)
})
