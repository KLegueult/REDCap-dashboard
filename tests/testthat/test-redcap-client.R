testthat::test_that("redcap_post lit une réponse JSON valide", {
  transport <- function(endpoint, params, timeout_sec) {
    list(status = 200L, text = '[{"project_title":"Projet test"}]')
  }

  out <- redcap_post("https://redcap.local/api/", "TOKEN", "project", transport = transport)

  testthat::expect_true(out$ok)
  testthat::expect_equal(out$data$project_title[[1]], "Projet test")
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
    fields = c("record_id", "age", ""),
    forms = c("demographics", "demographics"),
    events = "baseline_arm_1",
    filter_logic = "[age] >= 18",
    transport = transport
  )

  testthat::expect_true(out$ok)
  testthat::expect_equal(captured$content, "record")
  testthat::expect_equal(captured$fields, "record_id,age")
  testthat::expect_equal(captured$forms, "demographics")
  testthat::expect_equal(captured$events, "baseline_arm_1")
  testthat::expect_equal(captured$filterLogic, "[age] >= 18")
  testthat::expect_equal(captured$format, "csv")
  testthat::expect_equal(out$data$age[[1]], 42)
})
