# R/21_redcap_api.R
# ============================================================================
# Fonctions API REDCap (mono-projet)
# ============================================================================

#' POST générique vers l'API REDCap
#'
#' @param content Type de contenu REDCap (record, metadata, version, etc.)
#' @param body Liste des paramètres additionnels
#' @param timeout_sec Timeout en secondes
#' @param quiet Supprimer les messages
#' @return Liste avec ok, text, error
#' @keywords internal
redcap_post <- function(content,
                        body = list(),
                        timeout_sec = 60,
                        quiet = FALSE) {

  if (!.rc_is_installed("httr")) {
    .rc_abort("Package 'httr' requis pour l'API REDCap.")
  }

  conn <- .redcap_conn()

  body$token   <- conn$token
  body$content <- content

  resp <- tryCatch(
    httr::POST(
      conn$api_url,
      body    = body,
      encode  = "form",
      httr::timeout(timeout_sec)
    ),
    error = function(e) {
      return(list(ok = FALSE, text = NULL, error = conditionMessage(e)))
    }
  )

  if (is.list(resp) && !is.null(resp$error)) {
    return(resp)
  }

  status <- httr::status_code(resp)
  text   <- httr::content(resp, as = "text", encoding = "UTF-8")

  if (status != 200) {
    return(list(
      ok    = FALSE,
      text  = text,
      error = sprintf("HTTP %d: %s", status, substr(text, 1, 200))
    ))
  }

  if (grepl("^\\s*<(!DOCTYPE|html)", text, ignore.case = TRUE)) {
    return(list(
      ok    = FALSE,
      text  = text,
      error = "L'API a retourné du HTML au lieu de données. Vérifiez l'URL et le token."
    ))
  }

  list(ok = TRUE, text = text, error = NULL)
}

#' Récupérer la version REDCap
#' @export
redcap_version <- function() {
  res <- redcap_post(content = "version", quiet = TRUE)
  if (!isTRUE(res$ok)) {
    .rc_abort("Impossible de récupérer la version: %s", res$error)
  }
  trimws(res$text)
}

#' Récupérer les infos du projet
#' @export
redcap_project_info <- function() {
  res <- redcap_post(
    content = "project",
    body    = list(format = "json"),
    quiet   = TRUE
  )
  if (!isTRUE(res$ok)) {
    .rc_abort("Impossible de récupérer les infos projet: %s", res$error)
  }
  .rc_require("jsonlite", "parsing JSON")
  jsonlite::fromJSON(res$text)
}

#' Récupérer les logs d'activité REDCap
#'
#' @param logtype Type de log : "", "export", "manage", "user", "record", "record_add",
#'   "record_edit", "record_delete", "lock_record", "page_view"
#' @param user Username à filtrer (vide = tous)
#' @param record Record ID à filtrer (vide = tous)
#' @param dag DAG à filtrer (vide = tous)
#' @param begin_time Date/heure de début (format "YYYY-MM-DD HH:MM" ou Date/POSIXct)
#' @param end_time Date/heure de fin
#' @param return_format "json" (default) ou "csv"
#' @return data.frame des logs ou NULL si erreur
#' @export
redcap_export_logs <- function(logtype = "",
                               user = "",
                               record = "",
                               dag = "",
                               begin_time = NULL,
                               end_time = NULL,
                               return_format = "json") {

  format_datetime <- function(dt) {
    if (is.null(dt)) return("")
    if (inherits(dt, "POSIXct") || inherits(dt, "POSIXlt")) {
      return(format(dt, "%Y-%m-%d %H:%M"))
    }
    if (inherits(dt, "Date")) {
      return(format(dt, "%Y-%m-%d 00:00"))
    }
    as.character(dt)
  }

  begin_str <- format_datetime(begin_time)
  end_str   <- format_datetime(end_time)

  .rc_info("Export logs REDCap...")
  if (nzchar(begin_str)) .rc_debug("  Début: %s", begin_str)
  if (nzchar(end_str))   .rc_debug("  Fin: %s", end_str)
  if (nzchar(logtype))   .rc_debug("  Type: %s", logtype)
  if (nzchar(user))      .rc_debug("  User: %s", user)

  body <- list(
    format       = return_format,
    returnFormat = "json",
    logtype      = logtype,
    user         = user,
    record       = record,
    dag          = dag,
    beginTime    = begin_str,
    endTime      = end_str
  )

  res <- redcap_post(
    content     = "log",
    body        = body,
    timeout_sec = 120,
    quiet       = TRUE
  )

  if (!isTRUE(res$ok)) {
    .rc_warn("Export logs échoué: %s", res$error)
    return(NULL)
  }

  if (return_format == "json") {
    .rc_require("jsonlite", "parsing JSON")
    logs <- jsonlite::fromJSON(res$text, simplifyDataFrame = TRUE)
  } else {
    if (.rc_is_installed("readr")) {
      logs <- readr::read_csv(
        file = I(res$text),
        show_col_types = FALSE,
        progress = FALSE
      )
      logs <- as.data.frame(logs, stringsAsFactors = FALSE)
    } else {
      con <- textConnection(res$text)
      on.exit(close(con), add = TRUE)
      logs <- utils::read.csv(con, stringsAsFactors = FALSE)
    }
  }

  if (is.data.frame(logs) && nrow(logs) > 0) {
    .rc_info("Logs exportés: %d entrées", nrow(logs))

    if ("timestamp" %in% names(logs)) {
      x <- trimws(logs$timestamp)
      ts <- ifelse(
        grepl("^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}$", x),
        as.character(as.POSIXct(x, format = "%Y-%m-%d %H:%M:%S", tz = "Europe/Paris")),
        as.character(as.POSIXct(x, format = "%Y-%m-%d %H:%M",    tz = "Europe/Paris"))
      )
      ts <- as.POSIXct(ts, tz = "Europe/Paris")
      logs$timestamp <- as.POSIXct(format(ts, tz = "UTC", usetz = TRUE))
    }

    if ("record" %in% names(logs)) {
      logs$record <- trimws(as.character(logs$record))
    }
  } else {
    .rc_info("Aucun log trouvé")
  }

  logs
}

#' Résumé statistique des logs
#'
#' @param logs data.frame retourné par redcap_export_logs()
#' @return Liste avec statistiques
#' @export
summarize_logs <- function(logs) {
  if (!is.data.frame(logs) || nrow(logs) == 0) {
    message("Aucun log à analyser")
    return(invisible(NULL))
  }

  n_total <- nrow(logs)

  by_action <- if ("action" %in% names(logs)) table(logs$action) else NULL
  by_user   <- if ("username" %in% names(logs)) table(logs$username) else NULL
  by_record <- if ("record" %in% names(logs)) {
    head(sort(table(logs$record), decreasing = TRUE), 10)
  } else NULL

  time_range <- if ("timestamp" %in% names(logs) && !all(is.na(logs$timestamp))) {
    list(
      min = min(logs$timestamp, na.rm = TRUE),
      max = max(logs$timestamp, na.rm = TRUE),
      span_days = as.numeric(difftime(
        max(logs$timestamp, na.rm = TRUE),
        min(logs$timestamp, na.rm = TRUE),
        units = "days"
      ))
    )
  } else NULL

  activity_by_day <- if ("timestamp" %in% names(logs) && !all(is.na(logs$timestamp))) {
    logs$date <- as.Date(logs$timestamp)
    table(logs$date)
  } else NULL

  cat("\n")
  cat("═══════════════════════════════════════════════════════════════\n")
  cat("                     RÉSUMÉ DES LOGS                           \n")
  cat("═══════════════════════════════════════════════════════════════\n\n")

  cat(sprintf("📊 Total d'entrées : %d\n\n", n_total))

  if (!is.null(time_range)) {
    cat("📅 Période couverte :\n")
    cat(sprintf("   Du : %s\n", format(time_range$min, "%Y-%m-%d %H:%M")))
    cat(sprintf("   Au : %s\n", format(time_range$max, "%Y-%m-%d %H:%M")))
    cat(sprintf("   Durée : %.1f jours\n\n", time_range$span_days))
  }

  if (!is.null(by_action)) {
    cat("🔧 Actions les plus fréquentes :\n")
    top_actions <- head(sort(by_action, decreasing = TRUE), 10)
    for (i in seq_along(top_actions)) {
      cat(sprintf("   %2d. %-20s : %5d (%.1f%%)\n",
                  i, names(top_actions)[i], top_actions[i],
                  100 * top_actions[i] / n_total))
    }
    cat("\n")
  }

  if (!is.null(by_user)) {
    cat("👥 Utilisateurs les plus actifs :\n")
    top_users <- head(sort(by_user, decreasing = TRUE), 10)
    for (i in seq_along(top_users)) {
      cat(sprintf("   %2d. %-20s : %5d (%.1f%%)\n",
                  i, names(top_users)[i], top_users[i],
                  100 * top_users[i] / n_total))
    }
    cat("\n")
  }

  if (!is.null(by_record)) {
    cat("📝 Records les plus modifiés :\n")
    for (i in seq_along(by_record)) {
      cat(sprintf("   %2d. Record %-10s : %5d modifications\n",
                  i, names(by_record)[i], by_record[i]))
    }
    cat("\n")
  }

  if (!is.null(activity_by_day)) {
    cat("📈 Activité quotidienne :\n")
    recent_days <- tail(sort(activity_by_day), 7)
    for (i in seq_along(recent_days)) {
      cat(sprintf("   %s : %4d actions\n",
                  names(recent_days)[i], recent_days[i]))
    }
    cat("\n")
  }

  cat("═══════════════════════════════════════════════════════════════\n\n")

  invisible(list(
    n_total         = n_total,
    by_action       = by_action,
    by_user         = by_user,
    by_record       = by_record,
    time_range      = time_range,
    activity_by_day = activity_by_day
  ))
}

#' Statistiques d'activité récente (pour project_info)
#' @keywords internal
.get_activity_stats <- function(days = 30) {

  begin_time <- format(Sys.time() - days * 24 * 3600, "%Y-%m-%d %H:%M")

  body <- list(
    format       = "json",
    returnFormat = "json",
    logtype      = "",
    user         = "",
    record       = "",
    dag          = "",
    beginTime    = begin_time,
    endTime      = ""
  )

  res <- tryCatch(
    redcap_post(content = "log", body = body, timeout_sec = 60, quiet = TRUE),
    error = function(e) list(ok = FALSE, error = conditionMessage(e))
  )

  if (!isTRUE(res$ok)) {
    return(list(available = FALSE, error = res$error, days = days))
  }

  logs <- tryCatch(
    jsonlite::fromJSON(res$text, simplifyDataFrame = TRUE),
    error = function(e) NULL
  )

  if (is.null(logs) || !is.data.frame(logs) || nrow(logs) == 0) {
    return(list(available = TRUE, n_events = 0L, days = days))
  }

  n_events  <- nrow(logs)
  n_users   <- if ("username" %in% names(logs)) length(unique(logs$username)) else NA_integer_
  n_records <- if ("record" %in% names(logs)) length(unique(logs$record[logs$record != ""])) else NA_integer_

  top_actions <- if ("action" %in% names(logs)) {
    head(sort(table(logs$action), decreasing = TRUE), 5)
  } else NULL

  list(
    available         = TRUE,
    days              = days,
    n_events          = n_events,
    n_users           = n_users,
    n_records_touched = n_records,
    top_actions       = if (!is.null(top_actions)) {
      data.frame(
        action = names(top_actions),
        count  = as.integer(top_actions),
        stringsAsFactors = FALSE
      )
    } else NULL
  )
}

#' Récupérer les informations complètes du projet REDCap
#' @keywords internal
.fetch_redcap_info <- function() {
  if (!.rc_is_installed("httr")) .rc_abort("Package 'httr' requis pour l'API REDCap.")

  conn     <- .redcap_conn()
  token    <- conn$token
  api_url  <- conn$api_url
  base_url <- conn$base_url

  # -- version
  resp_v <- httr::POST(api_url, body = list(token = token, content = "version"), encode = "form")
  httr::stop_for_status(resp_v)
  redcap_version <- trimws(httr::content(resp_v, as = "text", encoding = "UTF-8"))

  # -- project infos
  resp_p <- httr::POST(
    api_url,
    body = list(token = token, content = "project", format = "json", returnFormat = "json"),
    encode = "form"
  )
  httr::stop_for_status(resp_p)
  infos <- httr::content(resp_p, as = "parsed", type = "application/json")

  pid <- infos$project_id
  if (is.null(pid) || !nzchar(pid)) .rc_abort("project_id introuvable dans la réponse API.")

  creation_time   <- .safe_posix_utc(infos$creation_time)
  production_time <- .safe_posix_utc(infos$production_time)

  creation_days <- if (!is.na(creation_time)) as.integer(Sys.Date() - as.Date(creation_time)) else NA_integer_
  prod_days     <- if (!is.na(production_time)) as.integer(Sys.Date() - as.Date(production_time)) else NA_integer_

  statut <- NA_character_
  if (!is.null(infos$in_production)) {
    statut <- c("Développement", "Production", "Analyse", "Terminé")[as.integer(infos$in_production) + 1]
  }

  objectif <- "Non spécifié"
  if (!is.null(infos$purpose)) {
    purpose <- as.integer(infos$purpose)
    if (purpose == 1) objectif <- "Support opérationnel"
    if (purpose == 2) objectif <- "Recherche"
    if (purpose == 0) objectif <- "Fun"
    if (purpose == 4) objectif <- "Autre"
    if (purpose == 2 && !is.null(infos$purpose_other) && as.integer(infos$purpose_other) == 6) {
      objectif <- "Registre / Cohorte"
    }
  }

  pi_first <- .title_case_simple(infos$project_pi_firstname %||% "")
  pi_last  <- .title_case_simple(infos$project_pi_lastname  %||% "")
  pi_name  <- trimws(paste(pi_first, pi_last))

  project_language <- infos$project_language %||% NA_character_
  if (identical(project_language, "Francais_11.3.1")) project_language <- "Français"

  as_bool <- function(x) {
    if (is.null(x)) return(NA)
    if (is.logical(x)) return(x)
    if (is.numeric(x)) return(x != 0)
    if (is.character(x)) return(tolower(x) %in% c("1", "true", "yes", "y"))
    NA
  }

  project_url <- paste0(sub("/?$", "/", base_url), "redcap_v", redcap_version, "/index.php?pid=", pid)

  # ---- Récupération ROLES ----
  roles_raw <- tryCatch({
    resp_r <- httr::POST(
      api_url,
      body = list(token = token, content = "userRole", format = "json"),
      encode = "form"
    )
    if (httr::status_code(resp_r) == 200) {
      r <- httr::content(resp_r, as = "parsed", type = "application/json")
      if (length(r) > 0) r else NULL
    } else NULL
  }, error = function(e) NULL)

  roles_list <- NULL
  roles_map <- list()
  if (!is.null(roles_raw) && length(roles_raw) > 0) {
    roles_list <- lapply(roles_raw, function(r) {
      list(
        unique_role_name = r$unique_role_name %||% NA_character_,
        role_label       = r$role_label %||% NA_character_,
        data_export_tool = as.integer(r$data_export_tool %||% 0),
        forms            = r$forms %||% list()
      )
    })
    names(roles_list) <- vapply(roles_list, function(x) x$unique_role_name, character(1))
    for (rn in names(roles_list)) {
      roles_map[[rn]] <- roles_list[[rn]]$role_label
    }
  }

  # ---- Récupération USER-ROLE MAPPING ----
  user_role_mapping <- list()
  mapping_raw <- tryCatch({
    resp_m <- httr::POST(
      api_url,
      body = list(token = token, content = "userRoleMapping", format = "json"),
      encode = "form"
    )
    if (httr::status_code(resp_m) == 200) {
      m <- httr::content(resp_m, as = "parsed", type = "application/json")
      if (length(m) > 0) m else NULL
    } else NULL
  }, error = function(e) NULL)

  if (!is.null(mapping_raw) && length(mapping_raw) > 0) {
    for (item in mapping_raw) {
      username  <- as.character(item$username %||% "")
      role_name <- item$unique_role_name %||% ""
      if (nzchar(username) && nzchar(role_name)) {
        user_role_mapping[[username]] <- role_name
      }
    }
  }

  # ---- Récupération DAGs ----
  dags_raw <- tryCatch({
    resp_d <- httr::POST(
      api_url,
      body = list(token = token, content = "dag", format = "json"),
      encode = "form"
    )
    if (httr::status_code(resp_d) == 200) {
      d <- httr::content(resp_d, as = "parsed", type = "application/json")
      if (length(d) > 0) d else NULL
    } else NULL
  }, error = function(e) NULL)

  dags_list <- NULL
  dags_map <- list()
  if (!is.null(dags_raw) && length(dags_raw) > 0) {
    dags_list <- lapply(dags_raw, function(d) {
      list(
        data_access_group_name = d$data_access_group_name %||% NA_character_,
        unique_group_name      = d$unique_group_name %||% NA_character_,
        data_access_group_id   = as.integer(d$data_access_group_id %||% 0)
      )
    })
    names(dags_list) <- vapply(dags_list, function(x) x$unique_group_name, character(1))
    for (dn in names(dags_list)) {
      dags_map[[dn]] <- dags_list[[dn]]$data_access_group_name
    }
  }

  # ---- Récupération USERS ----
  users_raw <- tryCatch({
    resp_u <- httr::POST(
      api_url,
      body = list(token = token, content = "user", format = "json"),
      encode = "form"
    )
    if (httr::status_code(resp_u) == 200) {
      httr::content(resp_u, as = "parsed", type = "application/json")
    } else NULL
  }, error = function(e) NULL)

  users_list <- NULL
  if (!is.null(users_raw) && length(users_raw) > 0) {

    .extract_field <- function(u, ...) {
      fields <- c(...)
      for (f in fields) {
        val <- u[[f]]
        if (!is.null(val) && length(val) > 0) {
          if (is.character(val) && length(val) == 1 && !nzchar(trimws(val))) {
            return(NA_character_)
          }
          return(val)
        }
      }
      return(NA_character_)
    }

    users_list <- lapply(users_raw, function(u) {
      firstname <- .title_case_simple(.extract_field(u, "firstname", "user_firstname"))
      lastname  <- .title_case_simple(.extract_field(u, "lastname", "user_lastname"))
      email     <- tolower(trimws(.extract_field(u, "email", "user_email")))
      username  <- as.character(.extract_field(u, "username", "user_name"))

      expiration_raw <- .extract_field(u, "expiration", "user_expiration", "expiration_date")
      expiration <- if (is.na(expiration_raw) || !nzchar(trimws(expiration_raw))) {
        NA_character_
      } else {
        expiration_raw
      }

      user_role_name <- user_role_mapping[[username]]
      if (is.null(user_role_name)) user_role_name <- NA_character_
      has_role <- !is.na(user_role_name) && nzchar(user_role_name)

      role_label <- NA_character_
      if (has_role && !is.null(roles_map[[user_role_name]])) {
        role_label <- roles_map[[user_role_name]]
      }

      dag_unique_name <- .extract_field(u, "data_access_group", "dag", "data_access_group_id")
      dag_info <- NULL
      if (!is.na(dag_unique_name) && nzchar(dag_unique_name)) {
        if (!is.null(dags_list[[dag_unique_name]])) {
          dag_info <- list(
            unique_name  = dag_unique_name,
            display_name = dags_list[[dag_unique_name]]$data_access_group_name,
            id           = dags_list[[dag_unique_name]]$data_access_group_id
          )
        } else {
          dag_info <- list(
            unique_name  = dag_unique_name,
            display_name = dag_unique_name,
            id           = NA_integer_
          )
        }
      }

      data_export <- .extract_field(u, "data_export", "export_tool")
      data_export <- suppressWarnings(as.integer(data_export))
      if (is.na(data_export)) data_export <- 0L

      forms <- u$forms
      if (is.null(forms)) forms <- list()
      n_forms <- if (is.list(forms)) length(forms) else 0L

      permission_type <- if (has_role) "role" else if (n_forms > 0) "direct" else "none"

      list(
        username          = username,
        firstname         = firstname,
        lastname          = lastname,
        fullname          = trimws(paste(firstname, lastname)),
        email             = email,
        expiration        = expiration,
        has_role          = has_role,
        user_role         = user_role_name,
        role_label        = role_label,
        permission_type   = permission_type,
        data_access_group = dag_info,
        data_export       = data_export,
        n_forms           = n_forms,
        forms             = forms
      )
    })

    user_keys <- vapply(users_list, function(u) {
      key <- u$fullname
      if (!nzchar(key) || key == " ") key <- u$username
      key
    }, character(1))

    if (any(duplicated(user_keys))) {
      for (i in which(duplicated(user_keys) | duplicated(user_keys, fromLast = TRUE))) {
        user_keys[i] <- sprintf("%s (%s)", user_keys[i], users_list[[i]]$username)
      }
    }
    names(users_list) <- user_keys
  }

  n_users <- if (!is.null(users_list)) length(users_list) else 0L
  n_roles <- if (!is.null(roles_list)) length(roles_list) else 0L
  n_dags  <- if (!is.null(dags_list))  length(dags_list)  else 0L

  .rc_debug("Récupération statistiques d'activité...")
  activity_stats <- .get_activity_stats(days = 30)

  list(
    instance = list(
      base_url       = base_url,
      api_url        = api_url,
      redcap_version = redcap_version
    ),
    project = list(
      project_id       = as.character(pid),
      project_title    = infos$project_title %||% NA_character_,
      project_url      = project_url,
      project_language = project_language,
      statut           = statut,
      objectif         = objectif
    ),
    pi = list(
      firstname = pi_first,
      lastname  = pi_last,
      name      = if (nzchar(pi_name)) pi_name else NA_character_,
      email     = infos$project_pi_email %||% NA_character_
    ),
    dates = list(
      creation_date       = if (!is.na(creation_time)) format(creation_time, "%Y-%m-%d") else NA_character_,
      creation_time_utc   = if (!is.na(creation_time)) format(creation_time, "%Y-%m-%d %H:%M:%S") else NA_character_,
      creation_ago        = .age_human(creation_days),
      production_date     = if (!is.na(production_time)) format(production_time, "%Y-%m-%d") else NA_character_,
      production_time_utc = if (!is.na(production_time)) format(production_time, "%Y-%m-%d %H:%M:%S") else NA_character_,
      production_ago      = .age_human(prod_days)
    ),
    flags = list(
      is_longitudinal                     = as_bool(infos$is_longitudinal),
      surveys_enabled                     = as_bool(infos$surveys_enabled),
      scheduling_enabled                  = as_bool(infos$scheduling_enabled),
      randomization_enabled               = as_bool(infos$randomization_enabled),
      has_repeating_instruments_or_events = as_bool(infos$has_repeating_instruments_or_events)
    ),
    users    = list(count = n_users, list = users_list),
    roles    = list(count = n_roles, list = roles_list),
    dags     = list(count = n_dags,  list = dags_list),
    activity = list(stats = activity_stats),
    status   = "ok",
    error    = NULL
  )
}

#' Export brut des records via API (fallback)
#' @keywords internal
.redcap_export_records <- function() {
  if (!.rc_is_installed("httr"))       .rc_abort("Package 'httr' requis pour l'API REDCap.")
  if (!.rc_is_installed("data.table")) .rc_abort("Package 'data.table' requis (fread).")

  conn <- .redcap_conn()

  resp <- httr::POST(
    conn$api_url,
    body = list(
      token                  = conn$token,
      content                = "record",
      format                 = "csv",
      type                   = "flat",
      rawOrLabel             = "raw",
      rawOrLabelHeaders      = "raw",
      exportCheckboxLabel    = "false",
      exportSurveyFields     = "true",
      exportDataAccessGroups = "true",
      returnFormat           = "json"
    ),
    encode = "form"
  )
  httr::stop_for_status(resp)

  content_text <- httr::content(resp, as = "text", encoding = "UTF-8")
  data.table::fread(text = content_text, encoding = "UTF-8")
}
