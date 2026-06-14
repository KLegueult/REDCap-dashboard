test_conn <- function() {
  path <- tempfile(fileext = ".sqlite")
  conn <- dashboard_connect(path)
  initialize_database(conn)
  conn
}

with_test_conn <- function(code) {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  force(code)
}

