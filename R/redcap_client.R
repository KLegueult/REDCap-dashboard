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

redcap_parse_response <- function(text, response_format) {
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

redcap_post <- function(endpoint, token, content, body = list(),
                        response_format = "json", timeout_sec = 60,
                        transport = NULL) {
  stopifnot(nzchar(endpoint), nzchar(token), nzchar(content))
  transport <- transport %||% redcap_http_transport

  params <- c(list(token = token, content = content), body)
  if (!"format" %in% names(params) && response_format %in% c("json", "csv")) {
    params$format <- response_format
  }

  raw <- tryCatch(
    transport(endpoint, params, timeout_sec),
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
    redcap_parse_response(text, response_format),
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

redcap_endpoint_result <- function(endpoint, token, content, body = list(),
                                   response_format = "json", timeout_sec = 60,
                                   transport = NULL) {
  redcap_post(endpoint, token, content, body, response_format, timeout_sec, transport)
}

redcap_export_version <- function(endpoint, token, transport = NULL) {
  redcap_endpoint_result(endpoint, token, "version", response_format = "text", transport = transport)
}

redcap_export_project <- function(endpoint, token, transport = NULL) {
  redcap_endpoint_result(
    endpoint, token, "project",
    body = list(format = "json", returnFormat = "json"),
    response_format = "json",
    transport = transport
  )
}

redcap_export_metadata <- function(endpoint, token, transport = NULL) {
  redcap_endpoint_result(
    endpoint, token, "metadata",
    body = list(format = "json", returnFormat = "json"),
    response_format = "json",
    transport = transport
  )
}

redcap_collapse_api_values <- function(x) {
  if (is.null(x) || length(x) == 0) return(NULL)
  values <- unique(trimws(as.character(x)))
  values <- values[!is.na(values) & nzchar(values)]
  if (length(values) == 0) NULL else paste(values, collapse = ",")
}

redcap_export_records <- function(endpoint, token, fields = NULL, forms = NULL,
                                  events = NULL, filter_logic = NULL,
                                  transport = NULL) {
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
  fields <- redcap_collapse_api_values(fields)
  forms <- redcap_collapse_api_values(forms)
  events <- redcap_collapse_api_values(events)
  filter_logic <- trimws(as.character(filter_logic %||% ""))

  if (!is.null(fields)) body$fields <- fields
  if (!is.null(forms)) body$forms <- forms
  if (!is.null(events)) body$events <- events
  if (nzchar(filter_logic)) body$filterLogic <- filter_logic

  redcap_endpoint_result(endpoint, token, "record", body = body, response_format = "csv", timeout_sec = 300, transport = transport)
}

redcap_export_users <- function(endpoint, token, transport = NULL) {
  redcap_endpoint_result(endpoint, token, "user", body = list(format = "json"), response_format = "json", transport = transport)
}

redcap_export_roles <- function(endpoint, token, transport = NULL) {
  redcap_endpoint_result(endpoint, token, "userRole", body = list(format = "json"), response_format = "json", transport = transport)
}

redcap_export_user_role_mapping <- function(endpoint, token, transport = NULL) {
  redcap_endpoint_result(endpoint, token, "userRoleMapping", body = list(format = "json"), response_format = "json", transport = transport)
}

redcap_export_dags <- function(endpoint, token, transport = NULL) {
  redcap_endpoint_result(endpoint, token, "dag", body = list(format = "json"), response_format = "json", transport = transport)
}

redcap_export_arms <- function(endpoint, token, transport = NULL) {
  redcap_endpoint_result(endpoint, token, "arm", body = list(format = "json"), response_format = "json", transport = transport)
}

redcap_export_events <- function(endpoint, token, transport = NULL) {
  redcap_endpoint_result(endpoint, token, "event", body = list(format = "json"), response_format = "json", transport = transport)
}

redcap_export_instruments <- function(endpoint, token, transport = NULL) {
  redcap_endpoint_result(endpoint, token, "instrument", body = list(format = "json"), response_format = "json", transport = transport)
}

redcap_export_repeating <- function(endpoint, token, transport = NULL) {
  redcap_endpoint_result(endpoint, token, "repeatingFormsEvents", body = list(format = "json"), response_format = "json", transport = transport)
}

redcap_export_logs <- function(endpoint, token, days = 30, reference_time = Sys.time(),
                               transport = NULL) {
  begin_time <- format(reference_time - days * 24 * 3600, "%Y-%m-%d %H:%M")
  redcap_endpoint_result(
    endpoint, token, "log",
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
    timeout_sec = 120,
    transport = transport
  )
}
