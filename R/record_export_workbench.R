record_filter_empty_dictionary <- function() {
  list(
    dictionary = data.table::data.table(),
    mapping = data.table::data.table()
  )
}

record_filter_field_choices <- function(dictionary) {
  if (is.null(dictionary) || nrow(dictionary) == 0 || !"variable" %in% names(dictionary)) {
    return(character())
  }
  labels <- as.character(dictionary$label %||% dictionary$variable)
  labels[is.na(labels) | !nzchar(trimws(labels))] <- dictionary$variable[is.na(labels) | !nzchar(trimws(labels))]
  labels <- paste0(dictionary$variable, " - ", dictionary_truncate(labels, 72))
  if ("identifiant" %in% names(dictionary)) {
    nominative <- vapply(dictionary$identifiant, dictionary_truthy, logical(1))
    labels[nominative] <- paste0(labels[nominative], " (nominatif, exclu par défaut)")
  }
  stats::setNames(dictionary$variable, labels)
}

record_export_field_choices <- function(dictionary) {
  if (is.null(dictionary) || nrow(dictionary) == 0 || !"variable" %in% names(dictionary)) {
    return(character())
  }
  dictionary <- dictionary[!duplicated(dictionary$variable)]
  record_filter_field_choices(dictionary)
}

record_export_choice_selection <- function(choices, selected = NULL) {
  values <- as.character(unname(choices))
  intersect(record_export_filter_values(selected), values)
}

record_export_empty_scope_choices <- function() {
  list(
    valid = FALSE,
    arms = character(),
    dags = character(),
    events = character(),
    forms = character(),
    selected_arms = character(),
    selected_dags = character(),
    selected_events = character(),
    selected_forms = character()
  )
}

record_export_scope_choices <- function(conn, redcap_project_id,
                                        selected_arms = NULL,
                                        selected_dags = NULL,
                                        selected_events = NULL,
                                        selected_forms = NULL) {
  project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  if (is.na(project_id)) return(record_export_empty_scope_choices())

  arms <- latest_arm_snapshots(conn)
  arms <- arms[as.integer(arms[["redcap_project_id"]]) == project_id]
  if (nrow(arms) > 0) {
    arms[, label := arm_name]
    arms[is.na(label) | !nzchar(label), label := paste0("Bras ", arm_num)]
    arm_choices <- stats::setNames(as.character(arms$arm_num), arms$label)
  } else {
    arm_choices <- character()
  }

  dags <- latest_dag_snapshots(conn)
  dags <- dags[as.integer(dags[["redcap_project_id"]]) == project_id]
  if (nrow(dags) > 0) {
    dags <- dags[!is.na(unique_group_name) & nzchar(trimws(unique_group_name))]
    dags[, label := data_access_group_name]
    dags[is.na(label) | !nzchar(label), label := unique_group_name]
    dag_choices <- stats::setNames(dags$unique_group_name, dags$label)
  } else {
    dag_choices <- character()
  }

  events <- latest_event_snapshots(conn)
  events <- events[as.integer(events[["redcap_project_id"]]) == project_id]
  if (nrow(events) > 0) {
    events[, event_key := as.character(unique_event_name)]
    events[is.na(event_key) | !nzchar(event_key), event_key := as.character(event_name)]
    events[, label := paste0(event_name, " (", event_key, ")")]
    event_choices <- stats::setNames(events$event_key, events$label)
  } else {
    event_choices <- character()
  }

  forms <- latest_form_snapshots(conn)
  forms <- forms[as.integer(forms[["redcap_project_id"]]) == project_id]
  if (nrow(forms) > 0) {
    forms <- forms[order(form_name)]
    form_choices <- stats::setNames(forms$form_name, forms$form_name)
  } else {
    form_choices <- character()
  }

  list(
    valid = TRUE,
    arms = arm_choices,
    dags = dag_choices,
    events = event_choices,
    forms = form_choices,
    selected_arms = record_export_choice_selection(arm_choices, selected_arms),
    selected_dags = record_export_choice_selection(dag_choices, selected_dags),
    selected_events = record_export_choice_selection(event_choices, selected_events),
    selected_forms = record_export_choice_selection(form_choices, selected_forms)
  )
}

record_export_filterable_dictionary <- function(dictionary) {
  dictionary <- data.table::as.data.table(dictionary %||% data.table::data.table())
  if (nrow(dictionary) == 0) return(dictionary)
  if (!"type_redcap" %in% names(dictionary)) dictionary[, type_redcap := ""]
  dictionary <- dictionary[is.na(type_redcap) | !tolower(type_redcap) %in% "descriptive"]
  dictionary <- dictionary[!is.na(variable) & nzchar(trimws(variable))]
  dictionary[order(formulaire, variable)]
}

record_export_field_data <- function(conn, redcap_project_id,
                                     forms = NULL,
                                     selected_fields = NULL) {
  project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  if (is.na(project_id)) {
    out <- record_filter_empty_dictionary()
    out$choices <- character()
    out$selected_fields <- character()
    return(out)
  }

  out <- record_export_dictionary_subset(conn, project_id, forms = forms)
  dictionary <- record_export_filterable_dictionary(out$dictionary)
  mapping <- data.table::as.data.table(out$mapping %||% data.table::data.table())
  choices <- record_export_field_choices(dictionary)
  list(
    dictionary = dictionary,
    mapping = mapping,
    choices = choices,
    selected_fields = record_export_choice_selection(choices, selected_fields)
  )
}

record_export_request <- function(redcap_project_id,
                                  arms = NULL,
                                  dags = NULL,
                                  events = NULL,
                                  forms = NULL,
                                  fields = NULL,
                                  filter_logic = NULL) {
  project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
  if (is.na(project_id)) stop("Projet REDCap requis.", call. = FALSE)

  filter_logic <- trimws(as.character(filter_logic %||% ""))
  if (!nzchar(filter_logic)) filter_logic <- NULL

  structure(
    list(
      redcap_project_id = project_id,
      arms = record_export_filter_values(arms),
      dags = record_export_filter_values(dags),
      events = record_export_filter_values(events),
      forms = record_export_filter_values(forms),
      fields = record_export_filter_values(fields),
      filter_logic = filter_logic
    ),
    class = "record_export_request"
  )
}

record_export_download_filename <- function(ctx = NULL, recipe_name = "",
                                            export_slug = record_export_file_slug,
                                            date = Sys.Date()) {
  if (!is.function(export_slug)) export_slug <- record_export_file_slug

  scope <- "selection"
  if (inherits(ctx, "selected_context") && isTRUE(ctx$valid)) {
    pid <- trimws(as.character(ctx$pid %||% ""))
    dossier_title <- trimws(as.character(ctx$dossier_title %||% ""))
    if (!is.na(pid) && nzchar(pid)) {
      scope <- paste0("pid-", pid)
    } else if (!is.na(dossier_title) && nzchar(dossier_title)) {
      scope <- dossier_title
    }
  }

  recipe <- trimws(as.character(recipe_name %||% ""))
  recipe_part <- if (nzchar(recipe)) paste0("-", export_slug(recipe)) else ""
  paste0(
    "redcap-pack-enregistrements-",
    export_slug(scope),
    recipe_part,
    "-",
    format(as.Date(date), "%Y%m%d"),
    ".zip"
  )
}

write_record_export_error_zip <- function(file, message, request = NULL) {
  error_message <- trimws(as.character(message %||% "Erreur inconnue."))
  if (!nzchar(error_message)) error_message <- "Erreur inconnue."

  error_lines <- c(
    "Export des enregistrements non réalisé.",
    "",
    "Cause:",
    error_message,
    "",
    "Aucun enregistrement patient n'a été écrit dans ce pack."
  )

  request_parameters <- list()
  if (inherits(request, "record_export_request")) {
    request_parameters <- list(
      redcap_project_id = as.integer(request$redcap_project_id),
      arms = export_pack_array(request$arms),
      dags = export_pack_array(request$dags),
      events = export_pack_array(request$events),
      forms = export_pack_array(request$forms),
      fields = export_pack_array(request$fields),
      filter_logic = request$filter_logic %||% NA_character_
    )
  }

  RedcapPack::write_error_pack(
    file,
    list(
      schema_version = RedcapPack::redcap_pack_schema_version(),
      export_type = "records_error",
      generated_at = now_iso(),
      error = list(message = error_message),
      parameters = request_parameters,
      privacy = list(
        redcap_tokens_included = FALSE,
        raw_records_included = FALSE,
        raw_records_persisted_locally = FALSE
      )
    ),
    error_lines
  )
}

write_record_export_request_zip <- function(conn, request, file, ...) {
  if (!inherits(request, "record_export_request")) stop("Requête d'export invalide.", call. = FALSE)
  write_records_export_zip(
    conn,
    request$redcap_project_id,
    file,
    arms = request$arms,
    dags = request$dags,
    events = request$events,
    forms = request$forms,
    fields = request$fields,
    filter_logic = request$filter_logic,
    ...
  )
}
