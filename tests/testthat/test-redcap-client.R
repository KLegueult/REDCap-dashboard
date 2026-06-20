testthat::test_that("redcap_post lit une réponse JSON valide", {
  transport <- function(endpoint, params, timeout_sec) {
    list(status = 200L, text = '[{"project_title":"Projet test"}]')
  }

  out <- redcap_post("https://redcap.local/api/", "TOKEN", "project", transport = transport)

  testthat::expect_true(out$ok)
  testthat::expect_equal(out$data$project_title[[1]], "Projet test")
})

testthat::test_that("le client REDCap porte endpoint, token et transport", {
  captured <- list()
  transport <- function(endpoint, params, timeout_sec) {
    captured[[length(captured) + 1L]] <<- list(endpoint = endpoint, params = params, timeout_sec = timeout_sec)
    if (identical(params$content, "version")) return(list(status = 200L, text = "15.0.1"))
    list(status = 200L, text = '[{"project_title":"Projet client"}]')
  }
  client <- redcap_client("https://redcap.local/api/", "TOKEN", transport)

  version <- redcap_client_export_version(client)
  project <- redcap_client_export_project(client)

  testthat::expect_true(version$ok)
  testthat::expect_true(project$ok)
  testthat::expect_equal(captured[[1]]$endpoint, "https://redcap.local/api/")
  testthat::expect_equal(captured[[1]]$params$token, "TOKEN")
  testthat::expect_equal(captured[[2]]$params$content, "project")
  testthat::expect_equal(project$data$project_title[[1]], "Projet client")
})

testthat::test_that("redcap_post détecte HTML, refus HTTP, JSON invalide et timeout", {
  html <- redcap_post(
    "https://redcap.local/api/", "TOKEN", "project",
    transport = function(endpoint, params, timeout_sec) {
      list(status = 200L, text = "<html>Login</html>")
    }
  )
  testthat::expect_false(html$ok)
  testthat::expect_match(html$error, "HTML")

  forbidden <- redcap_post(
    "https://redcap.local/api/", "TOKEN", "user",
    transport = function(endpoint, params, timeout_sec) {
      list(status = 403L, text = "Forbidden")
    }
  )
  testthat::expect_false(forbidden$ok)
  testthat::expect_equal(forbidden$status, 403L)
  testthat::expect_equal(endpoint_status(forbidden), "refuse")

  invalid <- redcap_post(
    "https://redcap.local/api/", "TOKEN", "metadata",
    response_format = "json",
    transport = function(endpoint, params, timeout_sec) {
      list(status = 200L, text = "not json")
    }
  )
  testthat::expect_false(invalid$ok)
  testthat::expect_match(invalid$error, "invalide")

  timeout <- redcap_post(
    "https://redcap.local/api/", "TOKEN", "record",
    transport = function(endpoint, params, timeout_sec) {
      stop("Timeout was reached", call. = FALSE)
    }
  )
  testthat::expect_false(timeout$ok)
  testthat::expect_match(timeout$error, "Timeout")
})

testthat::test_that("redcap_export_records transmet les filtres REDCap", {
  captured <- NULL
  transport <- function(endpoint, params, timeout_sec) {
    captured <<- params
    list(status = 200L, text = "record_id,age\n1,42")
  }

  out <- redcap_export_records(
    "https://redcap.local/api/",
    "TOKEN",
    records = c("1", "2"),
    fields = c("record_id", "age", ""),
    forms = c("demographics", "followup", "demographics"),
    events = c("baseline_arm_1", "month_1_arm_1"),
    dags = c("site_a", "site_b"),
    filter_logic = "[age] >= 18",
    transport = transport
  )

  testthat::expect_true(out$ok)
  testthat::expect_equal(captured$content, "record")
  testthat::expect_equal(captured[["records[0]"]], "1")
  testthat::expect_equal(captured[["records[1]"]], "2")
  testthat::expect_equal(captured[["fields[0]"]], "record_id")
  testthat::expect_equal(captured[["fields[1]"]], "age")
  testthat::expect_equal(captured[["forms[0]"]], "demographics")
  testthat::expect_equal(captured[["forms[1]"]], "followup")
  testthat::expect_equal(captured[["events[0]"]], "baseline_arm_1")
  testthat::expect_equal(captured[["events[1]"]], "month_1_arm_1")
  testthat::expect_equal(captured[["groups[0]"]], "site_a")
  testthat::expect_equal(captured[["groups[1]"]], "site_b")
  testthat::expect_equal(captured$filterLogic, "[age] >= 18")
  testthat::expect_equal(captured$format, "csv")
  testthat::expect_equal(out$data$age[[1]], 42)
})

testthat::test_that("la synchronisation metadata utilise le client REDCap unifié", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Projet client metadata", PROJECT_TYPES[[5]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "902", is_inclusion_source = TRUE)
  captured <- NULL
  transport <- function(endpoint, params, timeout_sec) {
    captured <<- params
    list(status = 200L, text = '[{"project_title":"Projet metadata"}]')
  }
  token_provider <- function(key, service = "redcap-dashboard") {
    testthat::expect_equal(key, "token-test")
    "TOKEN"
  }

  out <- sync_redcap_project_metadata(
    conn,
    project_id,
    "https://redcap.local/api/",
    "token-test",
    token_provider = token_provider,
    transport = transport
  )

  testthat::expect_equal(captured$content, "project")
  testthat::expect_equal(captured$token, "TOKEN")
  testthat::expect_equal(out$project_title[[1]], "Projet metadata")
  run <- DBI::dbGetQuery(conn, "SELECT status FROM sync_runs ORDER BY id DESC LIMIT 1")
  testthat::expect_equal(run$status[[1]], "success")
})
