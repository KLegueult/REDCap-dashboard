selected_context_id <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_integer_)
  value <- x[[1]]
  if (is.na(value)) return(NA_integer_)
  value <- trimws(as.character(value))
  if (!nzchar(value)) return(NA_integer_)
  suppressWarnings(as.integer(value))
}

resolve_selected_context <- function(conn, dossier_id, redcap_project_id = NULL) {
  target_dossier_id <- selected_context_id(dossier_id)
  if (is.na(target_dossier_id)) stop("Dossier projet invalide.", call. = FALSE)

  dossier <- DBI::dbGetQuery(
    conn,
    "SELECT id, title FROM dossiers WHERE id = ?",
    params = list(target_dossier_id)
  )
  if (nrow(dossier) != 1) stop("Dossier projet introuvable.", call. = FALSE)

  projects <- data.table::as.data.table(DBI::dbGetQuery(
    conn,
    "SELECT id, dossier_id, pid, is_inclusion_source
     FROM redcap_projects
     WHERE dossier_id = ?
     ORDER BY pid",
    params = list(target_dossier_id)
  ))

  pid_source <- projects[is_inclusion_source == 1]
  pid_source_project_id <- if (nrow(pid_source) > 0) as.integer(pid_source$id[[1]]) else NA_integer_
  pid_source_value <- if (nrow(pid_source) > 0) as.character(pid_source$pid[[1]]) else NA_character_

  context <- list(
    dossier_id = as.integer(dossier$id[[1]]),
    dossier_title = as.character(dossier$title[[1]]),
    redcap_project_id = NA_integer_,
    pid = NA_character_,
    project_ids = as.integer(projects$id),
    pids = as.character(projects$pid),
    pid_source_project_id = pid_source_project_id,
    pid_source = pid_source_value,
    scope = "dossier",
    label = "Tous les PID",
    valid = TRUE,
    error = NA_character_
  )

  target_project_id <- selected_context_id(redcap_project_id)
  if (is.na(target_project_id)) {
    return(structure(context, class = "selected_context"))
  }

  project <- projects[projects[["id"]] == target_project_id]
  if (nrow(project) != 1) {
    context$redcap_project_id <- as.integer(target_project_id)
    context$project_ids <- integer()
    context$pids <- character()
    context$scope <- "invalid"
    context$label <- "Projet REDCap hors dossier"
    context$valid <- FALSE
    context$error <- "Projet REDCap hors dossier."
    return(structure(context, class = "selected_context"))
  }

  context$redcap_project_id <- as.integer(project$id[[1]])
  context$pid <- as.character(project$pid[[1]])
  context$project_ids <- as.integer(project$id[[1]])
  context$pids <- as.character(project$pid[[1]])
  context$scope <- "redcap_project"
  context$label <- paste0("PID ", context$pid)
  structure(context, class = "selected_context")
}

selected_context_project_id <- function(ctx, require = FALSE) {
  if (!inherits(ctx, "selected_context")) stop("Contexte de sélection invalide.", call. = FALSE)
  if (!isTRUE(ctx$valid)) {
    if (isTRUE(require)) stop(ctx$error %||% "Contexte de sélection invalide.", call. = FALSE)
    return(NA_integer_)
  }
  project_id <- selected_context_id(ctx$redcap_project_id)
  if (!is.na(project_id)) return(project_id)
  if (isTRUE(require)) stop("Projet REDCap requis.", call. = FALSE)
  NA_integer_
}

selected_context_pid_column <- function(rows) {
  for (column in c("pid", "PID")) {
    if (column %in% names(rows)) return(column)
  }
  NULL
}

filter_selected_context_rows <- function(ctx, rows) {
  if (!inherits(ctx, "selected_context")) stop("Contexte de sélection invalide.", call. = FALSE)
  out <- data.table::as.data.table(rows)
  if (nrow(out) == 0) return(out)
  if (!isTRUE(ctx$valid)) return(out[0])

  if ("redcap_project_id" %in% names(out)) {
    if (length(ctx$project_ids) == 0) return(out[0])
    return(out[as.integer(out[["redcap_project_id"]]) %in% ctx$project_ids, ])
  }

  if ("dossier_id" %in% names(out)) {
    out <- out[as.integer(out[["dossier_id"]]) == ctx$dossier_id, ]
    if (identical(ctx$scope, "redcap_project")) {
      pid_column <- selected_context_pid_column(out)
      if (is.null(pid_column)) return(out[0])
      pid_values <- as.character(out[[pid_column]])
      out <- out[is.na(out[[pid_column]]) | !nzchar(trimws(pid_values)) | pid_values %in% ctx$pids, ]
    }
    return(out)
  }

  pid_column <- selected_context_pid_column(out)
  if (!is.null(pid_column)) {
    if (length(ctx$pids) == 0) return(out[0])
    return(out[as.character(out[[pid_column]]) %in% ctx$pids, ])
  }

  out[0]
}
