record_sync_run <- function(conn, redcap_project_id, source = "api", status,
                            message = "", started_at = now_iso(),
                            finished_at = now_iso()) {
  DBI::dbExecute(
    conn,
    "INSERT INTO sync_runs(redcap_project_id, started_at, finished_at, source, status, message)
     VALUES(?, ?, ?, ?, ?, ?)",
    params = list(redcap_project_id, started_at, finished_at, source, status, message)
  )
  invisible(TRUE)
}

redcap_api_request <- function(endpoint, token, content, body = list(), format = "json") {
  stopifnot(nzchar(endpoint), nzchar(token), nzchar(content))
  request_body <- c(list(token = token, content = content, format = format), body)
  httr2::request(endpoint) |>
    httr2::req_method("POST") |>
    httr2::req_body_form(!!!request_body) |>
    httr2::req_perform() |>
    httr2::resp_body_json(simplifyVector = TRUE)
}

sync_redcap_project_metadata <- function(conn, redcap_project_id, endpoint, token_key_name,
                                         service = "redcap-dashboard") {
  started <- now_iso()
  tryCatch({
    token <- get_redcap_token(token_key_name, service = service)
    response <- redcap_api_request(endpoint, token, content = "project")
    DBI::dbExecute(
      conn,
      "UPDATE redcap_projects SET last_sync_at = ?, updated_at = ? WHERE id = ?",
      params = list(now_iso(), now_iso(), redcap_project_id)
    )
    record_sync_run(conn, redcap_project_id, "api", "success", "Métadonnées projet synchronisées.", started)
    response
  }, error = function(err) {
    record_sync_run(conn, redcap_project_id, "api", "failed", conditionMessage(err), started)
    NULL
  })
}

