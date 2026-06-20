testthat::test_that("la base initialise les tables attendues", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  tables <- DBI::dbListTables(conn)
  testthat::expect_true(all(local_registry_expected_tables() %in% tables))
})

testthat::test_that("la migration SQLite est idempotente sur une base existante", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  testthat::expect_silent(initialize_database(conn))
  testthat::expect_true("api_capability_snapshots" %in% DBI::dbListTables(conn))
})

testthat::test_that("le contrat de persistance du registre local est respecté", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  report <- local_registry_contract_report(conn)
  testthat::expect_true(report$ok)
  testthat::expect_silent(local_registry_assert_persistence_contract(conn))
})

testthat::test_that("le contrat refuse une table de records patients", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  DBI::dbExecute(conn, "CREATE TABLE records(record_id TEXT)")
  report <- local_registry_contract_report(conn)

  testthat::expect_false(report$ok)
  testthat::expect_equal(report$forbidden_tables, "records")
  testthat::expect_true(any(report$forbidden_columns$column == "record_id"))
  testthat::expect_error(local_registry_assert_persistence_contract(conn), "Contrat de persistance")
})

testthat::test_that("le contrat refuse les colonnes de secret persistées", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  DBI::dbExecute(conn, "CREATE TABLE unsafe_tokens(api_token TEXT)")
  report <- local_registry_contract_report(conn)

  testthat::expect_false(report$ok)
  testthat::expect_true(any(report$forbidden_columns$column == "api_token"))
  testthat::expect_true(any(report$secret_columns$column == "api_token"))
  testthat::expect_error(local_registry_assert_persistence_contract(conn), "Contrat de persistance")
})

testthat::test_that("le contrat refuse les settings qui contiennent un secret", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  DBI::dbExecute(
    conn,
    "INSERT INTO app_settings(setting_key, setting_value, updated_at) VALUES('redcap_token', 'reference courte', ?)",
    params = list(now_iso())
  )

  report <- local_registry_contract_report(conn)
  testthat::expect_false(report$ok)
  testthat::expect_equal(report$unsafe_settings$setting_key, "redcap_token")
  testthat::expect_error(local_registry_assert_persistence_contract(conn), "Contrat de persistance")
})

testthat::test_that("les secrets ne sont pas acceptés dans les paramètres SQLite", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  testthat::expect_error(save_setting(conn, "redcap_token", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"), "Secret")
  testthat::expect_silent(save_setting(conn, "redcap_token_key_name", "cohorte-pilote"))
})
