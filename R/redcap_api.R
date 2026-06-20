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

sync_redcap_project_metadata <- function(conn, redcap_project_id, endpoint, token_key_name,
                                         service = "redcap-dashboard",
                                         token_provider = get_redcap_token,
                                         transport = NULL) {
  started <- now_iso()
  tryCatch({
    token <- token_provider(token_key_name, service = service)
    result <- redcap_client_export_project(redcap_client(endpoint, token, transport))
    if (!isTRUE(result$ok)) stop(result$error %||% "Réponse API REDCap invalide.", call. = FALSE)
    DBI::dbExecute(
      conn,
      "UPDATE redcap_projects SET last_sync_at = ?, updated_at = ? WHERE id = ?",
      params = list(now_iso(), now_iso(), redcap_project_id)
    )
    record_sync_run(conn, redcap_project_id, "api", "success", "Métadonnées projet synchronisées.", started)
    result$data
  }, error = function(err) {
    record_sync_run(conn, redcap_project_id, "api", "failed", conditionMessage(err), started)
    NULL
  })
}
