redcap_http_transport <- function(endpoint, params, timeout_sec = 60) {
  req <- httr2::request(endpoint) |>
    httr2::req_method("POST") |>
    httr2::req_timeout(timeout_sec) |>
    httr2::req_body_form(!!!params)

  resp <- httr2::req_perform(req)
  list(
    status = httr2::resp_status(resp),
    text = httr2::resp_body_string(resp)
  )
}

redcap_client <- function(endpoint, token, transport = NULL) {
  stopifnot(nzchar(endpoint), nzchar(token))
  structure(
    list(
      endpoint = endpoint,
      token = token,
      transport = transport %||% redcap_http_transport
    ),
    class = "redcap_client"
  )
}

redcap_client_parse_response <- function(text, response_format) {
  response_format <- response_format %||% "text"
  text <- text %||% ""

  if (identical(response_format, "json")) {
    if (!nzchar(trimws(text))) return(data.frame())
    return(jsonlite::fromJSON(text, simplifyDataFrame = TRUE))
  }

  if (identical(response_format, "csv")) {
    if (!nzchar(trimws(text))) return(data.table::data.table())
    return(data.table::fread(text = text, encoding = "UTF-8", na.strings = c("", "NA")))
  }

  text
}

redcap_client_post <- function(client, content, body = list(),
                               response_format = "json", timeout_sec = 60) {
  stopifnot(inherits(client, "redcap_client"), nzchar(content))
  params <- c(list(token = client$token, content = content), body)
  if (!"format" %in% names(params) && response_format %in% c("json", "csv")) {
    params$format <- response_format
  }

  raw <- tryCatch(
    client$transport(client$endpoint, params, timeout_sec),
    error = function(err) list(status = NA_integer_, text = NA_character_, error = conditionMessage(err))
  )

  if (!is.null(raw$error)) {
    return(list(ok = FALSE, content = content, status = raw$status, text = raw$text, data = NULL, error = raw$error))
  }

  status <- as.integer(raw$status %||% 200L)
  text <- raw$text %||% ""

  if (!is.na(status) && status != 200L) {
    return(list(
      ok = FALSE,
      content = content,
      status = status,
      text = text,
      data = NULL,
      error = sprintf("HTTP %d: %s", status, substr(text, 1, 240))
    ))
  }

  if (grepl("^\\s*<(!DOCTYPE|html)", text, ignore.case = TRUE)) {
    return(list(
      ok = FALSE,
      content = content,
      status = status,
      text = text,
      data = NULL,
      error = "L'API a retourné du HTML. Vérifiez l'URL API et le token."
    ))
  }

  if (grepl("^\\s*(ERROR|Error|error)\\s*:", text)) {
    return(list(ok = FALSE, content = content, status = status, text = text, data = NULL, error = substr(text, 1, 240)))
  }

  parsed <- tryCatch(
    redcap_client_parse_response(text, response_format),
    error = function(err) err
  )

  if (inherits(parsed, "error")) {
    return(list(
      ok = FALSE,
      content = content,
      status = status,
      text = text,
      data = NULL,
      error = sprintf("Réponse %s invalide: %s", response_format, conditionMessage(parsed))
    ))
  }

  list(ok = TRUE, content = content, status = status, text = text, data = parsed, error = NULL)
}

redcap_parse_response <- function(text, response_format) {
  redcap_client_parse_response(text, response_format)
}

redcap_post <- function(endpoint, token, content, body = list(),
                        response_format = "json", timeout_sec = 60,
                        transport = NULL) {
  client <- redcap_client(endpoint, token, transport)
  redcap_client_post(client, content, body, response_format, timeout_sec)
}

redcap_endpoint_result <- function(endpoint, token, content, body = list(),
                                   response_format = "json", timeout_sec = 60,
                                   transport = NULL) {
  client <- redcap_client(endpoint, token, transport)
  redcap_client_post(client, content, body, response_format, timeout_sec)
}

redcap_client_export_version <- function(client) {
  redcap_client_post(client, "version", response_format = "text")
}

redcap_client_export_project <- function(client) {
  redcap_client_post(
    client,
    "project",
    body = list(format = "json", returnFormat = "json"),
    response_format = "json"
  )
}

redcap_client_export_metadata <- function(client) {
  redcap_client_post(
    client,
    "metadata",
    body = list(format = "json", returnFormat = "json"),
    response_format = "json"
  )
}

redcap_indexed_api_values <- function(name, values) {
  values <- unique(trimws(as.character(values %||% character())))
  values <- values[!is.na(values) & nzchar(values)]
  if (length(values) == 0) return(list())
  out <- as.list(values)
  names(out) <- paste0(name, "[", seq_along(values) - 1L, "]")
  out
}

redcap_export_records <- function(endpoint, token, records = NULL, fields = NULL, forms = NULL,
                                  events = NULL, dags = NULL,
                                  filter_logic = NULL,
                                  transport = NULL) {
  redcap_client_export_records(
    redcap_client(endpoint, token, transport),
    records = records,
    fields = fields,
    forms = forms,
    events = events,
    dags = dags,
    filter_logic = filter_logic
  )
}

redcap_client_export_records <- function(client, records = NULL, fields = NULL, forms = NULL,
                                         events = NULL, dags = NULL,
                                         filter_logic = NULL) {
  body <- list(
    format = "csv",
    type = "flat",
    rawOrLabel = "raw",
    rawOrLabelHeaders = "raw",
    exportCheckboxLabel = "false",
    exportSurveyFields = "true",
    exportDataAccessGroups = "true",
    returnFormat = "json"
  )
  filter_logic <- trimws(as.character(filter_logic %||% ""))

  body <- c(
    body,
    redcap_indexed_api_values("records", records),
    redcap_indexed_api_values("fields", fields),
    redcap_indexed_api_values("forms", forms),
    redcap_indexed_api_values("events", events),
    redcap_indexed_api_values("groups", dags)
  )
  if (nzchar(filter_logic)) body$filterLogic <- filter_logic

  redcap_client_post(client, "record", body = body, response_format = "csv", timeout_sec = 300)
}

redcap_client_export_users <- function(client) {
  redcap_client_post(client, "user", body = list(format = "json"), response_format = "json")
}

redcap_client_export_roles <- function(client) {
  redcap_client_post(client, "userRole", body = list(format = "json"), response_format = "json")
}

redcap_client_export_user_role_mapping <- function(client) {
  redcap_client_post(client, "userRoleMapping", body = list(format = "json"), response_format = "json")
}

redcap_client_export_dags <- function(client) {
  redcap_client_post(client, "dag", body = list(format = "json"), response_format = "json")
}

redcap_client_export_arms <- function(client) {
  redcap_client_post(client, "arm", body = list(format = "json"), response_format = "json")
}

redcap_client_export_events <- function(client) {
  redcap_client_post(client, "event", body = list(format = "json"), response_format = "json")
}

redcap_client_export_instruments <- function(client) {
  redcap_client_post(client, "instrument", body = list(format = "json"), response_format = "json")
}

redcap_client_export_repeating <- function(client) {
  redcap_client_post(client, "repeatingFormsEvents", body = list(format = "json"), response_format = "json")
}

redcap_client_export_logs <- function(client, days = 30, reference_time = Sys.time()) {
  begin_time <- format(reference_time - days * 24 * 3600, "%Y-%m-%d %H:%M")
  redcap_client_post(
    client,
    "log",
    body = list(
      format = "json",
      returnFormat = "json",
      logtype = "",
      user = "",
      record = "",
      dag = "",
      beginTime = begin_time,
      endTime = ""
    ),
    response_format = "json",
    timeout_sec = 120
  )
}

redcap_export_version <- function(endpoint, token, transport = NULL) {
  redcap_client_export_version(redcap_client(endpoint, token, transport))
}

redcap_export_project <- function(endpoint, token, transport = NULL) {
  redcap_client_export_project(redcap_client(endpoint, token, transport))
}

redcap_export_metadata <- function(endpoint, token, transport = NULL) {
  redcap_client_export_metadata(redcap_client(endpoint, token, transport))
}

redcap_export_users <- function(endpoint, token, transport = NULL) {
  redcap_client_export_users(redcap_client(endpoint, token, transport))
}

redcap_export_roles <- function(endpoint, token, transport = NULL) {
  redcap_client_export_roles(redcap_client(endpoint, token, transport))
}

redcap_export_user_role_mapping <- function(endpoint, token, transport = NULL) {
  redcap_client_export_user_role_mapping(redcap_client(endpoint, token, transport))
}

redcap_export_dags <- function(endpoint, token, transport = NULL) {
  redcap_client_export_dags(redcap_client(endpoint, token, transport))
}

redcap_export_arms <- function(endpoint, token, transport = NULL) {
  redcap_client_export_arms(redcap_client(endpoint, token, transport))
}

redcap_export_events <- function(endpoint, token, transport = NULL) {
  redcap_client_export_events(redcap_client(endpoint, token, transport))
}

redcap_export_instruments <- function(endpoint, token, transport = NULL) {
  redcap_client_export_instruments(redcap_client(endpoint, token, transport))
}

redcap_export_repeating <- function(endpoint, token, transport = NULL) {
  redcap_client_export_repeating(redcap_client(endpoint, token, transport))
}

redcap_export_logs <- function(endpoint, token, days = 30, reference_time = Sys.time(),
                               transport = NULL) {
  redcap_client_export_logs(redcap_client(endpoint, token, transport), days, reference_time)
}
