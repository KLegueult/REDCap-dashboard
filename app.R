required_packages <- c("shiny", "bslib", "DBI", "RSQLite", "data.table", "httr2", "jsonlite", "keyring")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  stop(
    "Paquets R manquants: ", paste(missing_packages, collapse = ", "),
    ". Installez-les avec install.packages() ou renv::install().",
    call. = FALSE
  )
}

source("R/constants.R")
source("R/utils.R")
source("R/db.R")
source("R/models.R")
source("R/imports.R")
source("R/queries.R")
source("R/secrets.R")
source("R/redcap_client.R")
source("R/redcap_api.R")
source("R/redcap_sync.R")
source("R/demo_data.R")

status_choices <- setNames(names(PILOTAGE_STATUSES), PILOTAGE_STATUSES)
phase_choices <- setNames(names(REDCAP_PHASES), REDCAP_PHASES)

panel <- function(title, ..., class = "") {
  shiny::div(
    class = paste("panel", class),
    shiny::div(class = "panel-heading", shiny::h3(title)),
    ...
  )
}

table_section <- function(title, output_id) {
  shiny::div(
    class = "table-section",
    shiny::div(class = "section-title", shiny::h3(title)),
    shiny::tableOutput(output_id)
  )
}

plot_section <- function(title, output_id, height = "260px") {
  shiny::div(
    class = "table-section chart-section",
    shiny::div(class = "section-title", shiny::h3(title)),
    shiny::plotOutput(output_id, height = height)
  )
}

metric_cards <- function(data) {
  if (is.null(data) || nrow(data) == 0) return(NULL)
  shiny::div(
    class = "metric-grid",
    lapply(seq_len(nrow(data)), function(i) {
      shiny::div(
        class = "metric-card",
        shiny::span(class = "metric-label", data$label[[i]]),
        shiny::strong(data$value[[i]]),
        shiny::span(class = "metric-detail", data$detail[[i]])
      )
    })
  )
}

app_ui <- function() {
  shiny::navbarPage(
    title = "Pilotage REDCap",
    id = "main_nav",
    theme = bslib::bs_theme(
      version = 5,
      bg = "#0B0F1A",
      fg = "#E6E8F0",
      primary = "#F2C94C",
      secondary = "#9D8FC7",
      base_font = bslib::font_collection("Inter", "system-ui", "sans-serif")
    ),
    header = shiny::tagList(shiny::includeCSS("www/styles.css")),
    shiny::tabPanel(
      "File d'action",
      shiny::fluidRow(
        shiny::column(12, shiny::uiOutput("summary_cards"))
      ),
      shiny::fluidRow(
        shiny::column(7, table_section("Vue d'ensemble des projets", "project_overview_table")),
        shiny::column(5, plot_section("Records par projet", "overview_records_plot"))
      ),
      shiny::fluidRow(
        shiny::column(12, table_section("File d'action", "action_queue"))
      )
    ),
    shiny::tabPanel(
      "Dossiers",
      shiny::fluidRow(
        shiny::column(
          4,
          panel(
            "Créer un dossier",
            shiny::textInput("dossier_title", "Titre"),
            shiny::selectInput("project_type", "Type de projet", PROJECT_TYPES),
            shiny::selectInput("pilotage_status", "État de pilotage", status_choices),
            shiny::selectInput("priority", "Priorité", c("Standard" = "standard", "Haute" = "haute", "Urgente" = "urgente")),
            shiny::checkboxInput("personal_data", "Données personnelles", TRUE),
            shiny::checkboxInput("multicenter", "Multicentrique", FALSE),
            shiny::checkboxInput("requires_cpp", "CPP requis", FALSE),
            shiny::checkboxInput("requires_ansm", "ANSM requise", FALSE),
            shiny::actionButton("create_dossier", "Créer", class = "btn-primary")
          )
        ),
        shiny::column(
          4,
          panel(
            "Rattacher un PID",
            shiny::selectInput("pid_dossier_id", "Dossier", choices = NULL),
            shiny::textInput("pid", "PID REDCap"),
            shiny::uiOutput("pid_endpoint_hint"),
            shiny::uiOutput("pid_token_hint"),
            shiny::selectInput("phase", "Phase REDCap", phase_choices),
            shiny::checkboxInput("is_source", "PID source des inclusions", TRUE),
            shiny::actionButton("attach_pid", "Rattacher", class = "btn-secondary")
          )
        ),
        shiny::column(
          4,
          panel(
            "Règle d'inclusion",
            shiny::selectInput("rule_project_id", "Projet REDCap", choices = NULL),
            shiny::textInput("date_field", "Champ date d'inclusion"),
            shiny::textInput("inclusion_condition", "Condition d'inclusion"),
            shiny::actionButton("save_inclusion_rule", "Enregistrer", class = "btn-secondary")
          )
        )
      ),
      shiny::fluidRow(
        shiny::column(
          12,
          panel(
            "Supprimer un dossier",
            class = "panel-danger",
            shiny::fluidRow(
              shiny::column(4, shiny::selectInput("delete_dossier_id", "Dossier", choices = NULL)),
              shiny::column(6, shiny::uiOutput("delete_dossier_summary")),
              shiny::column(2, shiny::div(class = "delete-actions", shiny::actionButton("request_delete_dossier", "Supprimer", class = "btn-danger")))
            )
          )
        )
      ),
      shiny::fluidRow(
        shiny::column(12, table_section("Dossiers suivis", "dossiers_table"))
      )
    ),
    shiny::tabPanel(
      "Fiche dossier",
      shiny::fluidRow(
        shiny::column(4, shiny::selectInput("selected_dossier", "Dossier", choices = NULL)),
        shiny::column(8, shiny::uiOutput("dossier_header"))
      ),
      shiny::fluidRow(
        shiny::column(12, shiny::uiOutput("dossier_indicator_cards"))
      ),
      shiny::fluidRow(
        shiny::column(12, table_section("Sources synchronisées", "dossier_sources_table"))
      ),
      shiny::tabsetPanel(
        id = "dossier_detail_tabs",
        type = "tabs",
        shiny::tabPanel(
          "Pilotage",
          shiny::fluidRow(
            shiny::column(6, table_section("Roadmap", "roadmap_table")),
            shiny::column(6, table_section("Projets REDCap", "projects_table"))
          ),
          shiny::fluidRow(
            shiny::column(6, table_section("Inclusions", "inclusion_table")),
            shiny::column(6, table_section("Qualité", "quality_table"))
          ),
          shiny::fluidRow(
            shiny::column(6, plot_section("Célérité des inclusions", "inclusion_velocity_plot")),
            shiny::column(6, plot_section("Historique des inclusions", "inclusion_history_plot"))
          )
        ),
        shiny::tabPanel(
          "Structure REDCap",
          shiny::fluidRow(
            shiny::column(6, table_section("Structure", "project_structure_table")),
            shiny::column(6, table_section("Records", "records_table"))
          ),
          shiny::fluidRow(
            shiny::column(12, table_section("Formulaires", "forms_table"))
          ),
          shiny::fluidRow(
            shiny::column(12, plot_section("Complétion des formulaires", "forms_completion_plot", height = "320px"))
          )
        ),
        shiny::tabPanel(
          "Accès et logs",
          shiny::fluidRow(
            shiny::column(6, table_section("Utilisateurs", "users_table")),
            shiny::column(6, table_section("Logs", "logs_table"))
          ),
          shiny::fluidRow(
            shiny::column(6, table_section("Synthèse des rôles", "roles_summary_table")),
            shiny::column(6, plot_section("Utilisateurs par rôle", "users_by_role_plot"))
          )
        )
      )
    ),
    shiny::tabPanel(
      "Synchronisation",
      shiny::fluidRow(
        shiny::column(
          4,
          panel(
            "API REDCap",
            shiny::selectInput("sync_project_id", "Projet REDCap", choices = NULL),
            shiny::numericInput("sync_days", "Fenêtre logs", value = 30, min = 1, max = 365, step = 1),
            shiny::actionButton("sync_project", "Synchroniser le projet sélectionné", class = "btn-primary"),
            shiny::actionButton("sync_all_projects", "Synchroniser tous les projets", class = "btn-secondary")
          )
        ),
        shiny::column(
          8,
          table_section("Sources synchronisées", "sync_sources_table")
        )
      ),
      shiny::fluidRow(
        shiny::column(6, table_section("Capacités API", "api_capabilities_table")),
        shiny::column(6, table_section("Journal", "sync_log"))
      ),
      shiny::tags$details(
        class = "advanced-section",
        shiny::tags$summary("Imports CSV manuels"),
        shiny::fluidRow(
          shiny::column(
            6,
            panel(
              "Utilisateurs CSV",
              shiny::selectInput("users_project_id", "Projet REDCap", choices = NULL),
              shiny::fileInput("users_csv", "CSV utilisateurs", accept = c(".csv")),
              shiny::actionButton("import_users", "Importer", class = "btn-secondary")
            )
          ),
          shiny::column(
            6,
            panel(
              "Qualité CSV",
              shiny::selectInput("quality_project_id", "Projet REDCap", choices = NULL),
              shiny::fileInput("quality_csv", "CSV règles qualité", accept = c(".csv")),
              shiny::actionButton("import_quality", "Importer", class = "btn-secondary"),
              shiny::actionButton("simulate_failed_sync", "Simuler un échec", class = "btn-ghost")
            )
          )
        )
      )
    ),
    shiny::tabPanel(
      "Paramètres",
      shiny::fluidRow(
        shiny::column(
          6,
          panel(
            "Endpoint global",
            shiny::textInput("api_endpoint", "Endpoint API"),
            shiny::uiOutput("api_endpoint_status"),
            shiny::actionButton("save_endpoint", "Enregistrer l'endpoint", class = "btn-primary")
          )
        ),
        shiny::column(
          6,
          panel(
            "Token d'un projet",
            shiny::selectInput("token_project_id", "Projet REDCap", choices = NULL),
            shiny::uiOutput("token_project_hint"),
            shiny::passwordInput("project_api_token", "Token API"),
            shiny::actionButton("save_project_token", "Enregistrer le token", class = "btn-primary")
          )
        )
      ),
      shiny::fluidRow(
        shiny::column(
          12,
          panel(
            "Base locale",
            shiny::verbatimTextOutput("db_path"),
            shiny::actionButton("seed_demo", "Créer un exemple fictif", class = "btn-secondary")
          )
        )
      )
    )
  )
}

app_server <- function(input, output, session) {
  conn <- dashboard_connect()
  initialize_database(conn)
  shiny::onSessionEnded(function() DBI::dbDisconnect(conn))
  refresh <- shiny::reactiveVal(0L)
  pending_delete_dossier_id <- shiny::reactiveVal(NULL)

  bump <- function() refresh(refresh() + 1L)
  empty_plot <- function(message) {
    graphics::par(bg = "#121827", mar = c(1, 1, 1, 1), fg = "#E6E8F0")
    graphics::plot.new()
    graphics::text(.5, .5, message, col = "#A7AEC2", cex = 1)
  }
  chart_par <- function(mar = c(5, 4, 3, 1)) {
    graphics::par(
      bg = "#121827",
      fg = "#E6E8F0",
      col.axis = "#CAD0DF",
      col.lab = "#CAD0DF",
      col.main = "#E6E8F0",
      mar = mar
    )
  }
  update_select_preserving <- function(input_id, choices) {
    current <- input[[input_id]] %||% ""
    values <- as.character(unname(choices))
    selected <- if (length(values) == 0) {
      character(0)
    } else if (nzchar(current) && current %in% values) {
      current
    } else {
      values[[1]]
    }
    shiny::updateSelectInput(session, input_id, choices = choices, selected = selected)
  }
  filter_dossier_rows <- function(data, dossier_id) {
    if (nrow(data) == 0 || !"dossier_id" %in% names(data)) return(data[0])
    data[data[["dossier_id"]] == as.integer(dossier_id)]
  }
  filter_project_rows <- function(data, redcap_project_id) {
    if (nrow(data) == 0 || !"redcap_project_id" %in% names(data)) return(data[0])
    data[data[["redcap_project_id"]] == as.integer(redcap_project_id)]
  }

  dossiers <- shiny::reactive({
    refresh()
    data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT * FROM dossiers ORDER BY updated_at DESC, id DESC"))
  })

  projects <- shiny::reactive({
    refresh()
    data.table::as.data.table(DBI::dbGetQuery(
      conn,
      "SELECT p.id, p.dossier_id, d.title AS dossier, p.pid, p.phase,
              p.is_inclusion_source, p.redcap_url, p.token_key_name
       FROM redcap_projects p
       JOIN dossiers d ON d.id = p.dossier_id
       ORDER BY d.title, p.pid"
    ))
  })

  shiny::observe({
    shiny::updateTextInput(session, "api_endpoint", value = get_setting(conn, "redcap_api_endpoint", ""))
  })

  shiny::observe({
    d <- dossiers()
    d_choices <- if (nrow(d) == 0) character() else stats::setNames(d$id, d$title)
    update_select_preserving("pid_dossier_id", d_choices)
    update_select_preserving("selected_dossier", d_choices)
    update_select_preserving("delete_dossier_id", d_choices)
  })

  shiny::observe({
    p <- projects()
    p_choices <- if (nrow(p) == 0) character() else stats::setNames(p$id, paste0(p$dossier, " - PID ", p$pid))
    for (id in c("rule_project_id", "quality_project_id", "users_project_id", "sync_project_id", "token_project_id")) {
      update_select_preserving(id, p_choices)
    }
  })

  output$api_endpoint_status <- shiny::renderUI({
    refresh()
    endpoint <- trimws(get_setting(conn, "redcap_api_endpoint", "") %||% "")
    if (!nzchar(endpoint)) {
      return(shiny::div(class = "status-line status-warn", "Endpoint global non configuré"))
    }
    shiny::div(class = "status-line status-ok", endpoint)
  })

  output$pid_endpoint_hint <- shiny::renderUI({
    refresh()
    endpoint <- trimws(get_setting(conn, "redcap_api_endpoint", "") %||% "")
    label <- if (nzchar(endpoint)) endpoint else "Endpoint global à configurer"
    shiny::div(class = "field-note", "Endpoint global: ", shiny::span(label))
  })

  output$pid_token_hint <- shiny::renderUI({
    pid <- trimws(input$pid %||% "")
    token_key <- if (nzchar(pid)) make_redcap_token_key_name(pid) else "redcap-pid-..."
    shiny::div(class = "field-note", "Clé token générée: ", shiny::code(token_key))
  })

  output$token_project_hint <- shiny::renderUI({
    shiny::req(input$token_project_id)
    p <- projects()
    p <- p[p[["id"]] == as.integer(input$token_project_id)]
    if (nrow(p) == 0) return(NULL)
    token_key <- p$token_key_name[[1]] %||% ""
    if (!nzchar(trimws(token_key))) token_key <- make_redcap_token_key_name(p$pid[[1]])
    shiny::div(
      class = "status-line",
      shiny::span("Clé trousseau: "),
      shiny::code(token_key)
    )
  })

  output$summary_cards <- shiny::renderUI({
    refresh()
    counts <- dashboard_counts(conn)
    shiny::div(
      class = "summary-grid",
      lapply(seq_len(nrow(counts)), function(i) {
        shiny::div(
          class = "summary-card",
          shiny::span(class = "summary-label", counts$indicateur[[i]]),
          shiny::strong(counts$valeur[[i]])
        )
      })
    )
  })

  output$project_overview_table <- shiny::renderTable({
    refresh()
    overview <- project_overview(conn)
    if (nrow(overview) == 0) return(data.frame(Message = "Aucun projet REDCap rattaché."))
    overview[, .(
      Dossier = dossier,
      PID = pid,
      Phase = phase,
      Records = records,
      Utilisateurs = utilisateurs,
      Rôles = roles,
      Formulaires = formulaires,
      `Incl. 30 j` = inclusions_30j,
      `Rythme /j` = rythme_30j,
      `Logs 30 j` = evenements_30j
    )]
  }, striped = TRUE)

  output$overview_records_plot <- shiny::renderPlot({
    refresh()
    overview <- project_overview(conn)
    if (nrow(overview) == 0 || sum(overview$records, na.rm = TRUE) == 0) {
      return(empty_plot("Aucun record synchronisé"))
    }
    chart_par(c(5, 4, 2, 1))
    labels <- paste0("PID ", overview$pid)
    graphics::barplot(
      height = overview$records,
      names.arg = labels,
      col = "#9D8FC7",
      border = NA,
      las = 2,
      ylab = "Records",
      main = ""
    )
    graphics::grid(nx = NA, ny = NULL, col = "#283043")
  })

  output$action_queue <- shiny::renderTable({
    refresh()
    out <- list_action_queue(conn)
    if (nrow(out) == 0) return(data.frame(Message = "Aucune action prioritaire."))
    out[, .(Catégorie = categorie, Dossier = dossier, Signal = signal, Échéance = echeance, Sévérité = severite)]
  }, striped = TRUE, bordered = FALSE)

  shiny::observeEvent(input$create_dossier, {
    shiny::req(input$dossier_title)
    create_dossier(
      conn,
      title = input$dossier_title,
      project_type = input$project_type,
      personal_data = input$personal_data,
      multicenter = input$multicenter,
      requires_cpp = input$requires_cpp,
      requires_ansm = input$requires_ansm,
      pilotage_status = input$pilotage_status,
      priority = input$priority
    )
    shiny::showNotification("Dossier créé.", type = "message")
    bump()
  })

  shiny::observeEvent(input$attach_pid, {
    shiny::req(input$pid_dossier_id, input$pid)
    attach_redcap_project(
      conn,
      dossier_id = as.integer(input$pid_dossier_id),
      pid = input$pid,
      redcap_url = "",
      phase = input$phase,
      is_inclusion_source = input$is_source,
      api_endpoint_key = "redcap_api_endpoint",
      token_key_name = make_redcap_token_key_name(input$pid)
    )
    shiny::showNotification("PID rattaché.", type = "message")
    bump()
  })

  shiny::observeEvent(input$save_inclusion_rule, {
    shiny::req(input$rule_project_id, input$date_field)
    project <- DBI::dbGetQuery(conn, "SELECT dossier_id FROM redcap_projects WHERE id = ?", params = list(as.integer(input$rule_project_id)))
    create_inclusion_rule(
      conn,
      dossier_id = project$dossier_id[[1]],
      redcap_project_id = as.integer(input$rule_project_id),
      date_field = input$date_field,
      inclusion_condition = input$inclusion_condition
    )
    shiny::showNotification("Règle d'inclusion enregistrée.", type = "message")
    bump()
  })

  output$delete_dossier_summary <- shiny::renderUI({
    refresh()
    if (is.null(input$delete_dossier_id) || !nzchar(input$delete_dossier_id)) {
      return(shiny::div(class = "status-line", "Aucun dossier sélectionné."))
    }
    current_dossiers <- dossiers()
    if (!as.integer(input$delete_dossier_id) %in% current_dossiers$id) {
      return(shiny::div(class = "status-line", "Aucun dossier sélectionné."))
    }
    summary <- tryCatch(
      dossier_delete_summary(conn, as.integer(input$delete_dossier_id)),
      error = function(err) NULL
    )
    if (is.null(summary)) return(shiny::div(class = "status-line status-warn", "Dossier introuvable."))

    total_snapshots <- summary$inclusion_snapshot_count + summary$api_snapshot_count
    shiny::div(
      class = "status-line status-warn",
      paste0(
        summary$pid_count, " PID, ",
        summary$roadmap_count, " tâche(s), ",
        summary$inclusion_rule_count, " règle(s) d'inclusion, ",
        total_snapshots, " snapshot(s) locaux."
      )
    )
  })

  shiny::observeEvent(input$request_delete_dossier, {
    shiny::req(input$delete_dossier_id)
    summary <- dossier_delete_summary(conn, as.integer(input$delete_dossier_id))
    pending_delete_dossier_id(summary$id)
    shiny::showModal(shiny::modalDialog(
      title = "Confirmer la suppression",
      shiny::tags$p(shiny::strong(summary$title)),
      shiny::tags$p("Cette action supprimera le dossier, ses PID REDCap et les données locales associées."),
      shiny::tags$ul(
        shiny::tags$li(paste0(summary$pid_count, " PID rattaché(s)")),
        shiny::tags$li(paste0(summary$roadmap_count, " tâche(s) de roadmap")),
        shiny::tags$li(paste0(summary$inclusion_snapshot_count + summary$api_snapshot_count, " snapshot(s) locaux"))
      ),
      shiny::tags$p("Les tokens du trousseau macOS ne seront pas supprimés."),
      footer = shiny::tagList(
        shiny::modalButton("Annuler"),
        shiny::actionButton("confirm_delete_dossier", "Supprimer définitivement", class = "btn-danger")
      ),
      easyClose = TRUE
    ))
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$confirm_delete_dossier, {
    id <- pending_delete_dossier_id()
    shiny::req(!is.null(id))
    result <- tryCatch(delete_dossier(conn, id), error = function(err) err)
    shiny::removeModal()
    pending_delete_dossier_id(NULL)
    if (inherits(result, "error")) {
      shiny::showNotification(conditionMessage(result), type = "error")
      return(invisible(FALSE))
    }
    shiny::showNotification(paste0("Dossier supprimé: ", result$title, "."), type = "message")
    bump()
  }, ignoreInit = TRUE)

  output$dossiers_table <- shiny::renderTable({
    refresh()
    d <- dossiers()
    if (nrow(d) == 0) return(data.frame(Message = "Aucun dossier."))
    d[, .(
      ID = id,
      Titre = title,
      Type = project_type,
      État = label_from_named(PILOTAGE_STATUSES, pilotage_status),
      Priorité = priority
    )]
  }, striped = TRUE)

  selected_dossier_id <- shiny::reactive({
    shiny::req(input$selected_dossier)
    as.integer(input$selected_dossier)
  })

  output$dossier_header <- shiny::renderUI({
    id <- selected_dossier_id()
    d <- dossiers()
    d <- d[d[["id"]] == id]
    if (nrow(d) == 0) return(NULL)
    shiny::div(
      class = "dossier-heading",
      shiny::h2(d$title[[1]]),
      shiny::span(class = "badge", label_from_named(PILOTAGE_STATUSES, d$pilotage_status[[1]])),
      shiny::span(class = "badge", d$project_type[[1]])
    )
  })

  output$dossier_indicator_cards <- shiny::renderUI({
    id <- selected_dossier_id()
    refresh()
    metric_cards(dossier_indicator_cards(conn, id))
  })

  output$roadmap_table <- shiny::renderTable({
    id <- selected_dossier_id()
    refresh()
    out <- data.table::as.data.table(DBI::dbGetQuery(
      conn,
      "SELECT task_group, title, owner, external_dependency, due_date, status
       FROM roadmap_tasks WHERE dossier_id = ? ORDER BY due_date, id",
      params = list(id)
    ))
    if (nrow(out) == 0) return(data.frame(Message = "Aucune tâche."))
    out[, .(Groupe = task_group, Tâche = title, Responsable = owner, Dépendance = external_dependency, Échéance = due_date, Statut = status)]
  }, striped = TRUE)

  output$dossier_sources_table <- shiny::renderTable({
    id <- selected_dossier_id()
    refresh()
    out <- dossier_sync_diagnostics(conn, dossier_id = id)
    if (nrow(out) == 0) return(data.frame(Message = "Aucun PID rattaché à ce dossier."))
    out[, .(
      PID = pid,
      Phase = phase,
      `Dernière synchro` = last_sync_at,
      `Info projet` = project_info_rows,
      Champs = metadata_rows,
      Formulaires = form_rows,
      Utilisateurs = user_rows,
      Records = record_metric_rows,
      Logs = log_rows,
      `API OK` = api_ok,
      Refus = api_refuse,
      Erreurs = api_error,
      État = sync_state
    )]
  }, striped = TRUE)

  output$projects_table <- shiny::renderTable({
    id <- selected_dossier_id()
    refresh()
    out <- filter_dossier_rows(projects(), id)
    if (nrow(out) == 0) return(data.frame(Message = "Aucun PID rattaché."))
    out[, .(
      PID = pid,
      Phase = phase,
      `PID source` = ifelse(is_inclusion_source == 1, "Oui", "Non"),
      Endpoint = ifelse(!is.na(redcap_url) & nzchar(redcap_url), "Spécifique", "Global"),
      `Clé token` = token_key_name
    )]
  }, striped = TRUE)

  output$inclusion_table <- shiny::renderTable({
    id <- selected_dossier_id()
    refresh()
    out <- data.table::as.data.table(DBI::dbGetQuery(
      conn,
      "SELECT snapshot_date, included_count, included_7_days, included_30_days,
              daily_rate_30_days, last_inclusion_date, records_evaluated, source
       FROM inclusion_snapshots WHERE dossier_id = ? ORDER BY snapshot_date DESC, id DESC LIMIT 10",
      params = list(id)
    ))
    if (nrow(out) == 0) return(data.frame(Message = "Aucun agrégat d'inclusion."))
    out[, .(
      Date = snapshot_date,
      Total = included_count,
      `7 jours` = included_7_days,
      `30 jours` = included_30_days,
      `Rythme /j` = daily_rate_30_days,
      `Dernière inclusion` = last_inclusion_date,
      `Records évalués` = records_evaluated,
      Source = source
    )]
  }, striped = TRUE)

  output$inclusion_velocity_plot <- shiny::renderPlot({
    id <- selected_dossier_id()
    refresh()
    history <- inclusion_history(conn, id)
    if (nrow(history) == 0) return(empty_plot("Aucune règle d'inclusion synchronisée"))
    latest <- history[nrow(history)]
    values <- c("7 jours" = latest$included_7_days %||% 0, "30 jours" = latest$included_30_days %||% 0)
    chart_par(c(5, 4, 2, 1))
    graphics::barplot(
      height = values,
      col = c("#9D8FC7", "#F2C94C"),
      border = NA,
      ylab = "Inclusions",
      ylim = c(0, max(values, 1, na.rm = TRUE) * 1.25)
    )
    graphics::mtext(
      paste0("Rythme 30 j: ", format(latest$daily_rate_30_days %||% 0, decimal.mark = ",", nsmall = 2), " inclusion/j"),
      side = 3,
      line = .2,
      col = "#CAD0DF",
      cex = .9
    )
    graphics::grid(nx = NA, ny = NULL, col = "#283043")
  })

  output$inclusion_history_plot <- shiny::renderPlot({
    id <- selected_dossier_id()
    refresh()
    history <- inclusion_history(conn, id)
    if (nrow(history) == 0) return(empty_plot("Aucun historique d'inclusion"))
    chart_par(c(5, 4, 2, 1))
    graphics::plot(
      history$snapshot_date,
      history$included_count,
      type = "b",
      pch = 19,
      col = "#F2C94C",
      lwd = 2,
      xlab = "Date du snapshot",
      ylab = "Inclusions cumulées"
    )
    graphics::grid(col = "#283043")
  })

  output$quality_table <- shiny::renderTable({
    id <- selected_dossier_id()
    refresh()
    out <- latest_quality_snapshots(conn)
    out <- filter_dossier_rows(out, id)
    if (nrow(out) == 0) return(data.frame(Message = "Aucun agrégat qualité."))
    out[, .(PID = pid, Date = snapshot_date, Règles = rule_count, Anomalies = active_errors, Nouvelles = new_errors, Résolues = resolved_errors)]
  }, striped = TRUE)

  output$project_structure_table <- shiny::renderTable({
    id <- selected_dossier_id()
    refresh()
    info <- latest_project_info_snapshots(conn)
    forms <- latest_form_snapshots(conn)
    dags <- data.table::as.data.table(DBI::dbGetQuery(
      conn,
      "SELECT d.redcap_project_id, p.dossier_id, COUNT(*) AS dag_count_snapshot
       FROM dag_snapshots d
       JOIN redcap_projects p ON p.id = d.redcap_project_id
       GROUP BY d.redcap_project_id, p.dossier_id"
    ))
    info <- filter_dossier_rows(info, id)
    if (nrow(info) == 0) return(data.frame(Message = "Aucune information projet synchronisée."))
    forms <- filter_dossier_rows(forms, id)
    forms_summary <- forms[, .(
      formulaires = data.table::uniqueN(form_name),
      champs = sum(field_count, na.rm = TRUE),
      fichiers = sum(file_field_count, na.rm = TRUE),
      répétés = sum(is_repeating == 1, na.rm = TRUE)
    ), by = .(redcap_project_id)]
    out <- merge(info, forms_summary, by = "redcap_project_id", all.x = TRUE)
    out <- merge(out, dags, by = c("redcap_project_id", "dossier_id"), all.x = TRUE)
    out[, .(
      PID = pid,
      Titre = project_title,
      Version = redcap_version,
      Statut = project_status,
      Formulaires = ifelse(is.na(formulaires), instrument_count, formulaires),
      Champs = ifelse(is.na(champs), 0, champs),
      Events = event_count,
      DAG = ifelse(is.na(dag_count_snapshot), dag_count, dag_count_snapshot),
      Surveys = ifelse(surveys_enabled == 1, "Oui", "Non"),
      Randomisation = ifelse(randomization_enabled == 1, "Oui", "Non")
    )]
  }, striped = TRUE)

  output$users_table <- shiny::renderTable({
    id <- selected_dossier_id()
    refresh()
    users <- latest_user_snapshots(conn)
    users <- filter_dossier_rows(users, id)
    if (nrow(users) == 0) return(data.frame(Message = "Aucun utilisateur synchronisé."))
    users[, .(
      PID = pid,
      Utilisateur = username,
      Rôle = role_label,
      Permission = permission_type,
      DAG = dag_label,
      Export = data_export,
      Sensible = ifelse(has_sensitive_rights == 1, "Oui", "Non"),
      Expiration = expiration
    )]
  }, striped = TRUE)

  output$records_table <- shiny::renderTable({
    id <- selected_dossier_id()
    refresh()
    records <- latest_record_metric_snapshots(conn)
    records <- filter_dossier_rows(records, id)
    if (nrow(records) == 0) return(data.frame(Message = "Aucun indicateur de records synchronisé."))
    records[, .(
      PID = pid,
      Date = snapshot_date,
      Records = total_records,
      Lignes = total_rows,
      DAG = dag_count,
      Events = event_count,
      Répétés = repeating_instrument_count
    )]
  }, striped = TRUE)

  output$logs_table <- shiny::renderTable({
    id <- selected_dossier_id()
    refresh()
    logs <- latest_log_activity_snapshots(conn)
    logs <- filter_dossier_rows(logs, id)
    if (nrow(logs) == 0) return(data.frame(Message = "Aucun log synchronisé."))
    logs[, .(
      PID = pid,
      Fenêtre = paste0(days, " jours"),
      Événements = total_events,
      Utilisateurs = active_users,
      `Records touchés` = records_touched,
      Exports = exports,
      Suppressions = record_deletes,
      `Modifs droits` = permission_changes
    )]
  }, striped = TRUE)

  output$forms_table <- shiny::renderTable({
    id <- selected_dossier_id()
    refresh()
    forms <- latest_form_snapshots(conn)
    forms <- filter_dossier_rows(forms, id)
    if (nrow(forms) == 0) return(data.frame(Message = "Aucun formulaire synchronisé."))
    forms[, .(
      PID = pid,
      Formulaire = form_name,
      Champs = field_count,
      Obligatoires = required_count,
      Fichiers = file_field_count,
      Répété = ifelse(is_repeating == 1, "Oui", "Non"),
      Complétion = pct_complete,
      `Avec données` = records_with_data
    )]
  }, striped = TRUE)

  output$forms_completion_plot <- shiny::renderPlot({
    id <- selected_dossier_id()
    refresh()
    forms <- forms_completion(conn, id)
    if (nrow(forms) == 0) return(empty_plot("Aucun formulaire synchronisé"))
    forms <- forms[seq_len(min(nrow(forms), 15))]
    values <- forms$completion_display
    names(values) <- forms$form_name
    chart_par(c(8, 4, 2, 1))
    graphics::barplot(
      height = values,
      names.arg = names(values),
      col = ifelse(values < 50, "#C08BAE", "#9D8FC7"),
      border = NA,
      las = 2,
      ylim = c(0, 100),
      ylab = "% complété"
    )
    graphics::abline(h = 50, col = "#F2C94C", lty = 2)
    graphics::grid(nx = NA, ny = NULL, col = "#283043")
  })

  output$roles_summary_table <- shiny::renderTable({
    id <- selected_dossier_id()
    refresh()
    roles <- users_by_role(conn, id)
    if (nrow(roles) == 0) return(data.frame(Message = "Aucun utilisateur synchronisé."))
    roles[, .(
      Rôle = role_display,
      Utilisateurs = utilisateurs,
      `Droits sensibles` = droits_sensibles,
      Expirés = expires
    )]
  }, striped = TRUE)

  output$users_by_role_plot <- shiny::renderPlot({
    id <- selected_dossier_id()
    refresh()
    roles <- users_by_role(conn, id)
    if (nrow(roles) == 0) return(empty_plot("Aucun utilisateur synchronisé"))
    values <- roles$utilisateurs
    names(values) <- roles$role_display
    chart_par(c(8, 4, 2, 1))
    graphics::barplot(
      height = values,
      names.arg = names(values),
      col = "#9D8FC7",
      border = NA,
      las = 2,
      ylab = "Utilisateurs"
    )
    graphics::grid(nx = NA, ny = NULL, col = "#283043")
  })

  shiny::observeEvent(input$import_quality, {
    shiny::req(input$quality_csv, input$quality_project_id)
    import_admin_csv(conn, input$quality_csv$datapath, "data_quality", as.integer(input$quality_project_id))
    shiny::showNotification("Qualité importée.", type = "message")
    bump()
  })

  shiny::observeEvent(input$import_users, {
    shiny::req(input$users_csv, input$users_project_id)
    import_admin_csv(conn, input$users_csv$datapath, "user_access", as.integer(input$users_project_id))
    shiny::showNotification("Utilisateurs importés.", type = "message")
    bump()
  })

  shiny::observeEvent(input$save_endpoint, {
    save_setting(conn, "redcap_api_endpoint", input$api_endpoint)
    shiny::showNotification("Endpoint global enregistré.", type = "message")
    bump()
  })

  shiny::observeEvent(input$save_project_token, {
    shiny::req(input$token_project_id, input$project_api_token)
    project <- DBI::dbGetQuery(
      conn,
      "SELECT id, pid, token_key_name FROM redcap_projects WHERE id = ?",
      params = list(as.integer(input$token_project_id))
    )
    shiny::req(nrow(project) == 1)
    token_key <- project$token_key_name[[1]] %||% ""
    if (!nzchar(trimws(token_key))) token_key <- make_redcap_token_key_name(project$pid[[1]])
    store_redcap_token(token_key, input$project_api_token)
    DBI::dbExecute(
      conn,
      "UPDATE redcap_projects SET token_key_name = ?, updated_at = ? WHERE id = ?",
      params = list(token_key, now_iso(), as.integer(input$token_project_id))
    )
    shiny::updateTextInput(session, "project_api_token", value = "")
    shiny::showNotification("Token enregistré pour le projet sélectionné.", type = "message")
    bump()
  })

  shiny::observeEvent(input$sync_project, {
    shiny::req(input$sync_project_id)
    result <- shiny::withProgress(message = "Synchronisation REDCap", value = 0.2, {
      sync_redcap_project(conn, as.integer(input$sync_project_id), days = input$sync_days %||% 30)
    })
    if (isTRUE(result$ok)) {
      shiny::showNotification(result$message %||% "Synchronisation terminée.", type = "message")
    } else {
      shiny::showNotification(result$error %||% "Synchronisation échouée.", type = "error")
    }
    bump()
  })

  shiny::observeEvent(input$sync_all_projects, {
    results <- shiny::withProgress(message = "Synchronisation de tous les projets", value = 0.2, {
      sync_all_redcap_projects(conn, only_active = TRUE, days = input$sync_days %||% 30)
    })
    ok_count <- sum(vapply(results, function(x) isTRUE(x$ok), logical(1)))
    shiny::showNotification(paste0(ok_count, " projet(s) synchronisé(s)."), type = if (ok_count > 0) "message" else "error")
    bump()
  })

  shiny::observeEvent(input$simulate_failed_sync, {
    shiny::req(input$sync_project_id)
    record_sync_run(conn, as.integer(input$sync_project_id), "api", "failed", "Simulation d'échec API.")
    shiny::showNotification("Échec simulé enregistré.", type = "warning")
    bump()
  })

  output$sync_sources_table <- shiny::renderTable({
    refresh()
    selected_project <- if (!is.null(input$sync_project_id) && nzchar(input$sync_project_id)) {
      as.integer(input$sync_project_id)
    } else {
      NULL
    }
    out <- dossier_sync_diagnostics(conn, redcap_project_id = selected_project)
    if (nrow(out) == 0) return(data.frame(Message = "Aucun projet REDCap configuré."))
    out[, .(
      Dossier = dossier,
      PID = pid,
      `Dernière synchro` = last_sync_at,
      `Info projet` = project_info_rows,
      Champs = metadata_rows,
      Formulaires = form_rows,
      Utilisateurs = user_rows,
      Records = record_metric_rows,
      Logs = log_rows,
      `API OK` = api_ok,
      Refus = api_refuse,
      Erreurs = api_error
    )]
  }, striped = TRUE)

  output$sync_log <- shiny::renderTable({
    refresh()
    out <- DBI::dbGetQuery(
      conn,
      "SELECT source, status, started_at, finished_at, message
       FROM sync_runs ORDER BY id DESC LIMIT 20"
    )
    if (nrow(out) == 0) return(data.frame(Message = "Aucun événement."))
    out
  }, striped = TRUE)

  output$api_capabilities_table <- shiny::renderTable({
    refresh()
    caps <- latest_api_capability_snapshots(conn)
    if (nrow(caps) == 0) return(data.frame(Message = "Aucune capacité API testée."))
    if (!is.null(input$sync_project_id) && nzchar(input$sync_project_id)) {
      caps <- filter_project_rows(caps, input$sync_project_id)
    }
    caps[, .(
      PID = pid,
      Endpoint = endpoint_name,
      Statut = status,
      HTTP = http_status,
      Message = message
    )][order(PID, Endpoint)]
  }, striped = TRUE)

  output$db_path <- shiny::renderText(dashboard_db_path())

  shiny::observeEvent(input$seed_demo, {
    seed_demo_data(conn)
    shiny::showNotification("Exemple fictif créé.", type = "message")
    bump()
  })
}

shiny::shinyApp(app_ui(), app_server)
