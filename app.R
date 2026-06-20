required_packages <- c("shiny", "bslib", "DBI", "RSQLite", "data.table", "httr2", "jsonlite", "keyring", "DT")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  stop(
    "Paquets R manquants: ", paste(missing_packages, collapse = ", "),
    ". Installez-les avec install.packages() ou renv::install().",
    call. = FALSE
  )
}

source("R/bootstrap.R")
dashboard_source_files(include_app = TRUE)

app_ui <- function() {
  shiny::navbarPage(
    title = "Pilotage REDCap",
    id = "main_nav",
    theme = bslib::bs_theme(
      version = 5,
      bg = ui_colors$page_bg,
      fg = ui_colors$text,
      primary = ui_colors$yellow,
      secondary = ui_colors$lavender,
      base_font = bslib::font_collection("Inter", "system-ui", "sans-serif")
    ),
    header = shiny::tagList(shiny::includeCSS("www/styles.css")),
    shiny::tabPanel(
      "File d'action",
      action_dashboard_ui()
    ),
    shiny::tabPanel(
      "Dossiers",
      shiny::fluidRow(
        shiny::column(
          12,
          dt_section_with_actions(
            "Dossiers suivis",
            "dossiers_table",
            shiny::actionButton("open_dossier_modal", "Créer un dossier", class = "btn-primary")
          )
        )
      )
    ),
    shiny::tabPanel(
      "Fiche dossier",
      shiny::fluidRow(
        shiny::column(4, shiny::selectInput("selected_dossier", "Dossier", choices = NULL)),
        shiny::column(3, shiny::uiOutput("selected_project_filter")),
        shiny::column(5, shiny::uiOutput("dossier_header"))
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
          "Synthèse opérationnelle",
          shiny::fluidRow(
            shiny::column(6, table_section("Résumé opérationnel", "dossier_operational_summary_table")),
            shiny::column(6, table_section("Readiness analyse", "dossier_readiness_table"))
          ),
          shiny::fluidRow(
            shiny::column(12, table_section("Signaux du dossier", "dossier_operational_signals_table"))
          )
        ),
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
          "Enregistrements",
          shiny::fluidRow(
            shiny::column(12, shiny::uiOutput("recording_cards"))
          ),
          shiny::fluidRow(
            shiny::column(
              12,
              record_export_panel_ui()
            )
          ),
          shiny::fluidRow(
            shiny::column(12, table_section("Statut des formulaires", "form_status_table"))
          ),
          shiny::fluidRow(
            shiny::column(6, plot_section("Inclusions et complétions", "recording_timeline_plot", height = "320px")),
            shiny::column(6, plot_section("Verrouillages", "form_lock_trend_plot", height = "320px"))
          )
        ),
        shiny::tabPanel(
          "Structure REDCap",
          shiny::fluidRow(
            shiny::column(12, table_section("Indicateurs de structure", "structure_indicators_table"))
          ),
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
          "Dictionnaire",
          shiny::fluidRow(
            shiny::column(
              12,
              shiny::div(
                class = "dictionary-actions",
                shiny::downloadButton("download_dictionary_csv", "Exporter le pack dictionnaire", class = "btn-secondary")
              )
            )
          ),
          shiny::fluidRow(
            shiny::column(12, shiny::uiOutput("dictionary_cards"))
          ),
          shiny::fluidRow(
            shiny::column(12, dt_section("Dictionnaire de données", "data_dictionary_table"))
          ),
          shiny::fluidRow(
            shiny::column(7, dt_section("Événements", "event_dictionary_table")),
            shiny::column(5, dt_section("Bras", "arm_dictionary_table"))
          )
        ),
        shiny::tabPanel(
          "Utilisateurs",
          shiny::fluidRow(
            shiny::column(12, dt_section("Liste filtrable des utilisateurs", "users_directory_table"))
          ),
          shiny::fluidRow(
            shiny::column(12, table_section("Synthèse d'activité par utilisateur", "user_activity_summary_table"))
          ),
          shiny::fluidRow(
            shiny::column(6, plot_section("Connexions et activité", "user_login_activity_plot", height = "320px")),
            shiny::column(6, plot_section("Créations d'enregistrements", "user_inclusion_plot", height = "320px"))
          )
        ),
        shiny::tabPanel(
          "Accès et logs",
          shiny::fluidRow(
            shiny::column(6, table_section("Sécurité des accès", "access_security_summary_table")),
            shiny::column(6, table_section("Audit et gouvernance", "audit_governance_summary_table"))
          ),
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
    )
  )
}

app_server <- function(input, output, session) {
  conn <- dashboard_connect()
  initialize_database(conn)
  shiny::onSessionEnded(function() DBI::dbDisconnect(conn))
  refresh <- shiny::reactiveVal(0L)
  pending_delete_dossier_id <- shiny::reactiveVal(NULL)
  pending_delete_redcap_project_id <- shiny::reactiveVal(NULL)
  dossier_modal_dossier_id <- shiny::reactiveVal(NULL)

  bump <- function() refresh(refresh() + 1L)
  update_select_preserving <- function(input_id, choices) {
    current <- shiny::isolate(input[[input_id]] %||% "")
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
  update_selectize_multiple <- function(input_id, choices, selected = character()) {
    values <- as.character(unname(choices))
    selected <- intersect(as.character(selected %||% character()), values)
    shiny::freezeReactiveValue(input, input_id)
    shiny::updateSelectizeInput(session, input_id, choices = choices, selected = selected, server = FALSE)
  }
  filter_dossier_rows <- function(data, dossier_id) {
    ctx <- resolve_selected_context(conn, dossier_id)
    filter_selected_context_rows(ctx, data)
  }
  filter_project_rows <- function(data, redcap_project_id) {
    target_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
    if (nrow(data) == 0 || !"redcap_project_id" %in% names(data)) return(data[0])
    if (is.na(target_project_id)) return(data[0])
    data[data[["redcap_project_id"]] == target_project_id, ]
  }
  filter_dossier_project_rows <- function(data, dossier_id, redcap_project_id = NULL) {
    ctx <- resolve_selected_context(conn, dossier_id, redcap_project_id)
    filter_selected_context_rows(ctx, data)
  }
  scoped_project_id <- function(project_id, dossier_id = NULL) {
    project_id <- suppressWarnings(as.integer(project_id %||% NA_integer_))
    dossier_id <- suppressWarnings(as.integer(dossier_id %||% NA_integer_))
    if (is.na(project_id)) return(NA_integer_)
    if (!is.na(dossier_id)) {
      ctx <- resolve_selected_context(conn, dossier_id, project_id)
      return(selected_context_project_id(ctx))
    }

    sql <- "SELECT id FROM redcap_projects WHERE id = ?"
    params <- list(project_id)
    rows <- DBI::dbGetQuery(conn, sql, params = params)
    if (nrow(rows) == 1) project_id else NA_integer_
  }
  selected_project_pid <- function(redcap_project_id) {
    redcap_project_id <- suppressWarnings(as.integer(redcap_project_id %||% NA_integer_))
    if (is.na(redcap_project_id)) return(NA_character_)
    p <- projects()
    p <- p[p[["id"]] == redcap_project_id]
    if (nrow(p) == 0) NA_character_ else as.character(p$pid[[1]])
  }
  filter_pid_column <- function(data, pid) {
    target_pid <- as.character(pid %||% NA_character_)
    if (nrow(data) == 0 || is.na(target_pid) || !"PID" %in% names(data)) return(data)
    data[data[["PID"]] == target_pid, ]
  }
  export_slug <- function(x) {
    x <- tolower(trimws(as.character(x %||% "")))
    x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
    x <- gsub("[^a-z0-9]+", "-", x)
    x <- gsub("(^-+|-+$)", "", x)
    if (!nzchar(x)) "dossier" else x
  }
  dossier_choices <- function() {
    d <- dossiers()
    if (nrow(d) == 0) character() else stats::setNames(as.character(d$id), d$title)
  }
  project_choices <- function(dossier_id = NULL) {
    p <- projects()
    target_dossier_id <- suppressWarnings(as.integer(dossier_id %||% NA_integer_))
    if (!is.na(target_dossier_id) && nrow(p) > 0) p <- p[p[["dossier_id"]] == target_dossier_id]
    if (nrow(p) == 0) character() else stats::setNames(as.character(p$id), paste0(p$dossier, " - PID ", p$pid))
  }
  first_choice_value <- function(choices) {
    values <- as.character(unname(choices))
    if (length(values) == 0) character(0) else values[[1]]
  }
  bool_value <- function(x) {
    isTRUE(as.integer(x %||% 0L) == 1L)
  }
  dossier_registry_dt <- function(data) {
    if (nrow(data) == 0) {
      return(dashboard_dt(data.frame(Message = "Aucun dossier."), page_length = 10))
    }
    data[, updated_date := as.character(as.Date(substr(updated_at, 1, 10)))]
    data[is.na(updated_date), updated_date := ""]
    display <- data[, .(
      .dossier_id = id,
      ID = id,
      Titre = title,
      Type = project_type,
      État = label_from_named(PILOTAGE_STATUSES, pilotage_status),
      Priorité = priority,
      `Données personnelles` = ifelse(personal_data == 1, "Oui", "Non"),
      Multicentrique = ifelse(multicenter == 1, "Oui", "Non"),
      `Mis à jour` = updated_date
    )]
    DT::datatable(
      display,
      rownames = FALSE,
      filter = "top",
      escape = TRUE,
      class = "compact stripe dashboard-data-table dossier-registry-table",
      selection = "none",
      callback = DT::JS(
        "table.on('click', 'tbody tr', function() {
          var row = table.row(this);
          var data = row.data();
          if (data && data.length) {
            Shiny.setInputValue('dossier_clicked', data[0], {priority: 'event'});
          }
        });"
      ),
      options = list(
        pageLength = 10,
        lengthMenu = list(c(10, 25, 50, 100, -1), c("10", "25", "50", "100", "Tous")),
        autoWidth = TRUE,
        scrollX = TRUE,
        dom = "lfrtip",
        stateSave = FALSE,
        destroy = TRUE,
        columnDefs = list(list(targets = 0, visible = FALSE, searchable = FALSE))
      )
    )
  }

  selected_dossier_id <- shiny::reactive({
    shiny::req(input$selected_dossier)
    as.integer(input$selected_dossier)
  })

  selected_context <- shiny::reactive({
    refresh()
    resolve_selected_context(conn, selected_dossier_id(), input$selected_project_id)
  })

  selected_record_export_context <- shiny::reactive({
    refresh()
    resolve_selected_context(conn, selected_dossier_id(), input$record_export_project_id)
  })

  selected_record_export_project_id <- shiny::reactive({
    selected_context_project_id(selected_record_export_context())
  })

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

  shiny::observe({
    dossier_id <- suppressWarnings(as.integer(input$selected_dossier %||% NA_integer_))
    p <- if (is.na(dossier_id)) {
      data.table::data.table()
    } else {
      data.table::as.data.table(DBI::dbGetQuery(
        conn,
        "SELECT id, pid FROM redcap_projects WHERE dossier_id = ? ORDER BY pid",
        params = list(dossier_id)
      ))
    }
    p_choices <- if (nrow(p) == 0) character() else stats::setNames(p$id, paste0("PID ", p$pid))
    update_select_preserving("record_export_project_id", p_choices)
  })

  register_record_export_server(
    input = input,
    output = output,
    session = session,
    conn = conn,
    refresh = refresh,
    bump = bump,
    dossiers = dossiers,
    projects = projects,
    selected_dossier_id = selected_dossier_id,
    selected_record_export_context = selected_record_export_context,
    selected_record_export_project_id = selected_record_export_project_id,
    scoped_project_id = scoped_project_id,
    update_selectize_multiple = update_selectize_multiple,
    export_slug = export_slug
  )
  register_recording_server(
    output = output,
    conn = conn,
    refresh = refresh,
    selected_context = selected_context
  )
  register_dictionary_server(
    output = output,
    conn = conn,
    refresh = refresh,
    selected_context = selected_context,
    export_slug = export_slug
  )
  register_action_dashboard_server(
    input = input,
    output = output,
    session = session,
    conn = conn,
    refresh = refresh,
    bump = bump
  )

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

  pid_field_id <- function(prefix, redcap_project_id) paste0(prefix, "_", as.integer(redcap_project_id))
  pid_action_js <- function(action, redcap_project_id) {
    sprintf(
      "Shiny.setInputValue('pid_card_action', {action: '%s', id: %d, nonce: Math.random()}, {priority: 'event'});",
      action,
      as.integer(redcap_project_id)
    )
  }
  modal_text_value <- function(x) {
    x <- as.character(x %||% "")
    if (length(x) == 0 || is.na(x[[1]])) "" else x[[1]]
  }
  pid_token_hint <- function(pid, token_key_name = "") {
    token_key <- trimws(modal_text_value(token_key_name))
    if (!nzchar(token_key)) token_key <- make_redcap_token_key_name(pid)
    shiny::div(class = "field-note", "Clé trousseau: ", shiny::code(token_key))
  }
  existing_pid_card_ui <- function(project) {
    redcap_project_id <- as.integer(project$id[[1]])
    shiny::div(
      class = "pid-card",
      shiny::div(
        class = "pid-card-heading",
        shiny::h4(paste0("PID ", project$pid[[1]])),
        shiny::div(
          class = "pid-card-meta",
          shiny::span(class = "badge", if (project$is_inclusion_source[[1]] == 1) "PID source" else "PID rattaché"),
          pid_token_hint(project$pid[[1]], project$token_key_name[[1]])
        )
      ),
      shiny::div(
        class = "pid-card-fields",
        shiny::passwordInput(pid_field_id("pid_token", redcap_project_id), "Token API"),
        shiny::textInput(
          pid_field_id("pid_date_field", redcap_project_id),
          "Champ date d'inclusion",
          value = modal_text_value(project$date_field[[1]])
        )
      ),
      shiny::div(
        class = "pid-card-footer",
        shiny::textAreaInput(
          pid_field_id("pid_condition", redcap_project_id),
          "Condition d'inclusion",
          value = modal_text_value(project$inclusion_condition[[1]]),
          rows = 2
        ),
        shiny::div(
          class = "pid-card-actions",
          shiny::actionButton(
            paste0("save_pid_", redcap_project_id),
            "Enregistrer",
            class = "btn-secondary",
            onclick = pid_action_js("save", redcap_project_id)
          ),
          shiny::actionButton(
            paste0("delete_pid_", redcap_project_id),
            "Supprimer le PID",
            class = "btn-danger",
            onclick = pid_action_js("delete", redcap_project_id)
          )
        )
      )
    )
  }
  new_pid_card_ui <- function() {
    shiny::div(
      class = "pid-card pid-card-new",
      shiny::div(class = "pid-card-heading", shiny::h4("Rattacher un PID")),
      shiny::div(
        class = "pid-card-fields pid-card-fields-new",
        shiny::textInput("new_pid", "PID REDCap"),
        shiny::passwordInput("new_project_api_token", "Token API"),
        shiny::textInput("new_date_field", "Champ date d'inclusion")
      ),
      shiny::div(
        class = "pid-card-footer",
        shiny::textAreaInput("new_inclusion_condition", "Condition d'inclusion", rows = 2),
        shiny::div(class = "pid-card-actions", shiny::actionButton("attach_pid", "Rattacher", class = "btn-primary"))
      )
    )
  }
  dossier_pid_cards_ui <- function(dossier_id) {
    projects_for_dossier <- list_dossier_redcap_projects(conn, dossier_id)
    shiny::tags$section(
      class = "dossier-modal-section",
      shiny::div(
        class = "dossier-modal-section-heading",
        shiny::h4("PID REDCap"),
        shiny::span(class = "field-note", paste0(nrow(projects_for_dossier), " PID rattaché(s)"))
      ),
      if (nrow(projects_for_dossier) > 0) {
        lapply(seq_len(nrow(projects_for_dossier)), function(i) existing_pid_card_ui(projects_for_dossier[i]))
      },
      new_pid_card_ui()
    )
  }
  dossier_modal_ui <- function(dossier = NULL) {
    edit_mode <- !is.null(dossier)
    current_dossier_id <- if (edit_mode) as.integer(dossier$id[[1]]) else NA_integer_
    priority_choices <- c("Standard" = "standard", "Haute" = "haute", "Urgente" = "urgente")
    phase_selected <- if (edit_mode) dossier_redcap_phase(conn, current_dossier_id) else "conception"

    shiny::modalDialog(
      title = if (edit_mode) dossier$title[[1]] else "Créer un dossier",
      size = "l",
      shiny::div(
        class = "dossier-modal",
        shiny::tags$section(
          class = "dossier-modal-section",
          shiny::h4(if (edit_mode) "Informations du dossier" else "Créer un dossier"),
          shiny::fluidRow(
            shiny::column(6, shiny::textInput("dossier_title", "Titre", value = if (edit_mode) dossier$title[[1]] else "")),
            shiny::column(6, shiny::selectInput("project_type", "Type de projet", PROJECT_TYPES, selected = if (edit_mode) dossier$project_type[[1]] else PROJECT_TYPES[[1]]))
          ),
          shiny::fluidRow(
            shiny::column(3, shiny::selectInput("pilotage_status", "État de pilotage", status_choices, selected = if (edit_mode) dossier$pilotage_status[[1]] else "a_cadrer")),
            shiny::column(3, shiny::selectInput("priority", "Priorité", priority_choices, selected = if (edit_mode) dossier$priority[[1]] else "standard")),
            shiny::column(3, shiny::selectInput("dossier_phase", "Phase REDCap commune", phase_choices, selected = phase_selected)),
            shiny::column(3, shiny::checkboxInput("personal_data", "Données personnelles", value = if (edit_mode) bool_value(dossier$personal_data[[1]]) else TRUE))
          ),
          shiny::fluidRow(
            shiny::column(4, shiny::checkboxInput("multicenter", "Multicentrique", value = if (edit_mode) bool_value(dossier$multicenter[[1]]) else FALSE)),
            shiny::column(4, shiny::checkboxInput("requires_cpp", "CPP requis", value = if (edit_mode) bool_value(dossier$requires_cpp[[1]]) else FALSE)),
            shiny::column(4, shiny::checkboxInput("requires_ansm", "ANSM requise", value = if (edit_mode) bool_value(dossier$requires_ansm[[1]]) else FALSE))
          ),
          shiny::actionButton("save_dossier_modal", if (edit_mode) "Enregistrer le dossier" else "Créer", class = "btn-primary")
        ),
        if (edit_mode) dossier_pid_cards_ui(current_dossier_id),
        if (edit_mode) {
          shiny::tags$section(
            class = "dossier-modal-section dossier-modal-danger",
            shiny::h4("Supprimer le dossier"),
            shiny::fluidRow(
              shiny::column(9, shiny::uiOutput("delete_dossier_summary")),
              shiny::column(3, shiny::div(class = "delete-actions", shiny::actionButton("request_delete_dossier", "Supprimer le dossier", class = "btn-danger")))
            )
          )
        },
        shiny::tags$details(
          class = "dossier-modal-details",
          shiny::tags$summary("Paramètres globaux"),
          shiny::fluidRow(
            shiny::column(6, shiny::textInput("api_endpoint", "Endpoint API", value = get_setting(conn, "redcap_api_endpoint", ""))),
            shiny::column(6, shiny::uiOutput("api_endpoint_status"))
          ),
          shiny::actionButton("save_endpoint", "Enregistrer l'endpoint", class = "btn-primary"),
          shiny::hr(),
          shiny::verbatimTextOutput("db_path"),
          shiny::actionButton("seed_demo", "Créer un exemple fictif", class = "btn-secondary")
        )
      ),
      footer = shiny::modalButton("Fermer"),
      easyClose = TRUE
    )
  }

  open_dossier_modal <- function(dossier = NULL) {
    dossier_modal_dossier_id(if (is.null(dossier)) NULL else dossier$id[[1]])
    shiny::showModal(dossier_modal_ui(dossier))
  }

  shiny::observeEvent(input$open_dossier_modal, {
    open_dossier_modal()
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$dossier_clicked, {
    dossier <- tryCatch(get_dossier(conn, input$dossier_clicked), error = function(err) err)
    if (inherits(dossier, "error")) {
      shiny::showNotification(conditionMessage(dossier), type = "error")
      return(invisible(FALSE))
    }
    open_dossier_modal(dossier)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$save_dossier_modal, {
    shiny::req(input$dossier_title)
    dossier_id <- dossier_modal_dossier_id()
    result <- tryCatch({
      if (is.null(dossier_id)) {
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
      } else {
        update_dossier(
          conn,
          dossier_id = dossier_id,
          title = input$dossier_title,
          project_type = input$project_type,
          personal_data = input$personal_data,
          multicenter = input$multicenter,
          requires_cpp = input$requires_cpp,
          requires_ansm = input$requires_ansm,
          pilotage_status = input$pilotage_status,
          priority = input$priority
        )
        update_dossier_redcap_phase(conn, dossier_id, input$dossier_phase)
      }
    }, error = function(err) err)
    if (inherits(result, "error")) {
      shiny::showNotification(conditionMessage(result), type = "error")
      return(invisible(FALSE))
    }
    shiny::removeModal()
    dossier_modal_dossier_id(NULL)
    shiny::showNotification(if (is.null(dossier_id)) "Dossier créé." else "Dossier modifié.", type = "message")
    bump()
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$attach_pid, {
    dossier_id <- dossier_modal_dossier_id()
    shiny::req(!is.null(dossier_id), input$new_pid)
    result <- tryCatch({
      token <- trimws(as.character(input$new_project_api_token %||% ""))
      pid <- trimws(as.character(input$new_pid %||% ""))
      date_field <- trimws(as.character(input$new_date_field %||% ""))
      inclusion_condition <- trimws(as.character(input$new_inclusion_condition %||% ""))
      if (nzchar(inclusion_condition) && !nzchar(date_field)) {
        stop("Champ date d'inclusion requis pour enregistrer une condition.", call. = FALSE)
      }
      token_key <- make_redcap_token_key_name(pid)
      if (nzchar(token)) store_redcap_token(token_key, token)
      existing_projects <- list_dossier_redcap_projects(conn, dossier_id)
      project_id <- attach_redcap_project(
        conn,
        dossier_id = as.integer(dossier_id),
        pid = pid,
        redcap_url = "",
        phase = input$dossier_phase %||% dossier_redcap_phase(conn, dossier_id),
        is_inclusion_source = nrow(existing_projects) == 0,
        api_endpoint_key = "redcap_api_endpoint",
        token_key_name = token_key
      )
      if (nzchar(date_field)) {
        save_project_inclusion_rule(conn, dossier_id, project_id, date_field, inclusion_condition)
      }
      project_id
    }, error = function(err) err)
    if (inherits(result, "error")) {
      shiny::showNotification(conditionMessage(result), type = "error")
      return(invisible(FALSE))
    }
    shiny::showNotification("PID rattaché.", type = "message")
    bump()
    open_dossier_modal(get_dossier(conn, dossier_id))
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$pid_card_action, {
    action <- input$pid_card_action$action %||% ""
    redcap_project_id <- suppressWarnings(as.integer(input$pid_card_action$id %||% NA_integer_))
    dossier_id <- dossier_modal_dossier_id()
    shiny::req(!is.null(dossier_id), !is.na(redcap_project_id))

    if (identical(action, "delete")) {
      project <- tryCatch(get_redcap_project(conn, dossier_id, redcap_project_id), error = function(err) err)
      if (inherits(project, "error")) {
        shiny::showNotification(conditionMessage(project), type = "error")
        return(invisible(FALSE))
      }
      pending_delete_redcap_project_id(redcap_project_id)
      shiny::showModal(shiny::modalDialog(
        title = "Confirmer la suppression du PID",
        shiny::tags$p(shiny::strong(paste0("PID ", project$pid[[1]]))),
        shiny::tags$p("Cette action supprimera ce PID REDCap et les données locales associées."),
        shiny::tags$p("Le token du trousseau macOS ne sera pas supprimé."),
        footer = shiny::tagList(
          shiny::modalButton("Annuler"),
          shiny::actionButton("confirm_delete_redcap_project", "Supprimer le PID", class = "btn-danger")
        ),
        easyClose = TRUE
      ))
      return(invisible(TRUE))
    }

    if (identical(action, "save")) {
      result <- tryCatch({
        project <- get_redcap_project(conn, dossier_id, redcap_project_id)
        token <- trimws(as.character(input[[pid_field_id("pid_token", redcap_project_id)]] %||% ""))
        date_field <- trimws(as.character(input[[pid_field_id("pid_date_field", redcap_project_id)]] %||% ""))
        inclusion_condition <- trimws(as.character(input[[pid_field_id("pid_condition", redcap_project_id)]] %||% ""))
        if (nzchar(inclusion_condition) && !nzchar(date_field)) {
          stop("Champ date d'inclusion requis pour enregistrer une condition.", call. = FALSE)
        }
        if (nzchar(token)) {
          token_key <- project$token_key_name[[1]] %||% ""
          if (!nzchar(trimws(token_key))) token_key <- make_redcap_token_key_name(project$pid[[1]])
          store_redcap_token(token_key, token)
          update_redcap_project_token_key(conn, dossier_id, redcap_project_id, token_key)
        }
        save_project_inclusion_rule(conn, dossier_id, redcap_project_id, date_field, inclusion_condition)
      }, error = function(err) err)
      if (inherits(result, "error")) {
        shiny::showNotification(conditionMessage(result), type = "error")
        return(invisible(FALSE))
      }
      shiny::showNotification("PID mis à jour.", type = "message")
      bump()
      open_dossier_modal(get_dossier(conn, dossier_id))
    }
  }, ignoreInit = TRUE)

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
    dossier_id <- dossier_modal_dossier_id()
    if (is.null(dossier_id)) {
      return(shiny::div(class = "status-line", "Aucun dossier sélectionné."))
    }
    current_dossiers <- dossiers()
    if (!as.integer(dossier_id) %in% current_dossiers$id) {
      return(shiny::div(class = "status-line", "Aucun dossier sélectionné."))
    }
    summary <- tryCatch(
      dossier_delete_summary(conn, as.integer(dossier_id)),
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
    dossier_id <- dossier_modal_dossier_id()
    shiny::req(!is.null(dossier_id))
    summary <- dossier_delete_summary(conn, as.integer(dossier_id))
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

  shiny::observeEvent(input$confirm_delete_redcap_project, {
    dossier_id <- dossier_modal_dossier_id()
    redcap_project_id <- pending_delete_redcap_project_id()
    shiny::req(!is.null(dossier_id), !is.null(redcap_project_id))
    result <- tryCatch(delete_redcap_project(conn, dossier_id, redcap_project_id), error = function(err) err)
    pending_delete_redcap_project_id(NULL)
    if (inherits(result, "error")) {
      shiny::removeModal()
      shiny::showNotification(conditionMessage(result), type = "error")
      return(invisible(FALSE))
    }
    shiny::showNotification(paste0("PID supprimé: ", result$pid[[1]], "."), type = "message")
    bump()
    open_dossier_modal(get_dossier(conn, dossier_id))
  }, ignoreInit = TRUE)

  output$dossiers_table <- DT::renderDT({
    refresh()
    dossier_registry_dt(dossiers())
  })

  output$dossier_header <- shiny::renderUI({
    ctx <- selected_context()
    id <- ctx$dossier_id
    d <- dossiers()
    d <- d[d[["id"]] == id]
    if (nrow(d) == 0) return(NULL)
    shiny::div(
      class = "dossier-heading",
      shiny::h2(d$title[[1]]),
      shiny::span(class = "badge", label_from_named(PILOTAGE_STATUSES, d$pilotage_status[[1]])),
      shiny::span(class = "badge", d$project_type[[1]]),
      shiny::span(class = "badge", ctx$label)
    )
  })

  output$selected_project_filter <- shiny::renderUI({
    refresh()
    dossier_id <- selected_dossier_id()
    p <- data.table::as.data.table(DBI::dbGetQuery(
      conn,
      "SELECT id, pid FROM redcap_projects WHERE dossier_id = ? ORDER BY pid",
      params = list(dossier_id)
    ))
    choices <- if (nrow(p) == 0) c("Tous" = "") else c("Tous" = "", stats::setNames(as.character(p$id), paste0("PID ", p$pid)))
    current <- shiny::isolate(as.character(input$selected_project_id %||% ""))
    selected <- if (nzchar(current) && current %in% unname(choices)) current else ""
    shiny::selectInput("selected_project_id", "Projet REDCap", choices = choices, selected = selected, selectize = FALSE)
  })

  output$dossier_indicator_cards <- shiny::renderUI({
    ctx <- selected_context()
    refresh()
    metric_cards(dossier_detail_indicator_cards(conn, ctx))
  })

  output$dossier_operational_summary_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    out <- dossier_detail_operational_summary(conn, ctx)
    if (nrow(out) == 0) return(data.frame(Message = "Aucun résumé opérationnel."))
    out[, .(
      Axe = axe,
      Indicateur = indicateur,
      Valeur = valeur,
      Détail = detail
    )]
  }, striped = TRUE)

  output$dossier_readiness_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    out <- dossier_detail_readiness_summary(conn, ctx)
    if (nrow(out) == 0) return(data.frame(Message = "Aucun indicateur de readiness."))
    out[, .(
      Axe = axe,
      Indicateur = indicateur,
      Valeur = valeur,
      Détail = detail
    )]
  }, striped = TRUE)

  output$dossier_operational_signals_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    signals <- dossier_detail_operational_signals(conn, ctx)
    if (nrow(signals) == 0) return(data.frame(Message = "Aucun signal prioritaire pour ce dossier."))
    signals[, .(
      Catégorie = categorie,
      PID = pid,
      Signal = signal,
      Détail = detail,
      Sévérité = severite
    )]
  }, striped = TRUE)

  output$roadmap_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    out <- dossier_detail_roadmap_tasks(conn, ctx)
    if (nrow(out) == 0) return(data.frame(Message = "Aucune tâche."))
    out[is.na(task_code) | !nzchar(task_code), task_code := paste0("T-", sprintf("%03d", seq_len(.N)))]
    out[is.na(pid), pid := ""]
    out[, created_date := as.character(as.Date(substr(created_at, 1, 10)))]
    out[is.na(created_date), created_date := ""]
    out[, .(
      ID = task_code,
      PID = pid,
      Groupe = label_from_named(TASK_GROUPS, vapply(task_group, normalize_task_group, character(1))),
      Tâche = title,
      Responsable = owner,
      Dépendance = external_dependency,
      Importance = label_from_named(TASK_IMPORTANCE, importance),
      `Créée le` = created_date,
      Échéance = due_date,
      Statut = label_from_named(TASK_STATUSES, status)
    )]
  }, striped = TRUE)

  output$dossier_sources_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    out <- dossier_detail_sync_diagnostics(conn, ctx)
    if (nrow(out) == 0) return(data.frame(Message = "Aucun PID rattaché à ce dossier."))
    out[, .(
      PID = pid,
      Phase = phase,
      `Dernière synchro` = last_sync_at,
      `Info projet` = project_info_rows,
      Champs = metadata_rows,
      Formulaires = form_rows,
      Utilisateurs = user_rows,
      Enregistrements = total_records,
      `Snapshots records` = record_metric_rows,
      Logs = log_rows,
      `API OK` = api_ok,
      Refus = api_refuse,
      Erreurs = api_error,
      État = sync_state
    )]
  }, striped = TRUE)

  output$projects_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    out <- dossier_detail_projects(conn, ctx)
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
    ctx <- selected_context()
    refresh()
    out <- dossier_detail_inclusion_snapshots(conn, ctx)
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
    ctx <- selected_context()
    refresh()
    history <- dossier_detail_inclusion_history(conn, ctx)
    if (nrow(history) == 0) return(empty_plot("Aucune règle d'inclusion synchronisée"))
    latest <- history[nrow(history)]
    values <- c("7 jours" = latest$included_7_days %||% 0, "30 jours" = latest$included_30_days %||% 0)
    chart_par(c(5, 4, 2, 1))
    graphics::barplot(
      height = values,
      col = c(ui_colors$lavender, ui_colors$yellow),
      border = NA,
      ylab = "Inclusions",
      ylim = c(0, max(values, 1, na.rm = TRUE) * 1.25)
    )
    graphics::mtext(
      paste0("Rythme 30 j: ", format(latest$daily_rate_30_days %||% 0, decimal.mark = ",", nsmall = 2), " inclusion/j"),
      side = 3,
      line = .2,
      col = ui_colors$soft,
      cex = .9
    )
    graphics::grid(nx = NA, ny = NULL, col = ui_colors$grid)
  })

  output$inclusion_history_plot <- shiny::renderPlot({
    ctx <- selected_context()
    refresh()
    history <- dossier_detail_inclusion_history(conn, ctx)
    if (nrow(history) == 0) return(empty_plot("Aucun historique d'inclusion"))
    chart_par(c(5, 4, 2, 1))
    graphics::plot(
      history$snapshot_date,
      history$included_count,
      type = "b",
      pch = 19,
      col = ui_colors$yellow,
      lwd = 2,
      xlab = "Date du snapshot",
      ylab = "Inclusions cumulées"
    )
    graphics::grid(col = ui_colors$grid)
  })

  output$quality_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    out <- local_registry_quality_snapshots(conn, ctx)
    if (nrow(out) == 0) return(data.frame(Message = "Aucun agrégat qualité."))
    out[, .(PID = pid, Date = snapshot_date, Règles = rule_count, Anomalies = active_errors, Nouvelles = new_errors, Résolues = resolved_errors)]
  }, striped = TRUE)

  output$project_structure_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    info <- local_registry_project_info_snapshots(conn, ctx)
    forms <- local_registry_form_snapshots(conn, ctx)
    dags <- data.table::as.data.table(DBI::dbGetQuery(
      conn,
      "SELECT d.redcap_project_id, p.dossier_id, COUNT(*) AS dag_count_snapshot
       FROM dag_snapshots d
       JOIN redcap_projects p ON p.id = d.redcap_project_id
       GROUP BY d.redcap_project_id, p.dossier_id"
    ))
    if (nrow(info) == 0) return(data.frame(Message = "Aucune information projet synchronisée."))
    dags <- local_registry_view_rows(ctx, dags)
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

  output$structure_indicators_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    out <- dossier_detail_structure_indicators(conn, ctx)
    if (nrow(out) == 0) return(data.frame(Message = "Aucun dictionnaire REDCap synchronisé."))
    out
  }, striped = TRUE)

  output$users_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    users <- local_registry_user_snapshots(conn, ctx)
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

  output$users_directory_table <- DT::renderDT({
    ctx <- selected_context()
    refresh()
    users <- dossier_detail_user_directory(conn, ctx)
    if (nrow(users) == 0) users <- data.frame(Message = "Aucun utilisateur synchronisé.")
    DT::datatable(
      users,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 10,
        lengthMenu = list(c(10, 25, 50, 100, -1), c("10", "25", "50", "100", "Tous")),
        autoWidth = TRUE,
        scrollX = TRUE,
        dom = "lfrtip"
      )
    )
  })

  output$user_activity_summary_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    users <- dossier_detail_user_directory(conn, ctx)
    if (nrow(users) == 0) return(data.frame(Message = "Aucune activité utilisateur agrégée."))
    users[, .(
      Utilisateur,
      Nom,
      Rôle,
      Connexions,
      Activité,
      Créations,
      Complétions,
      Verrouillages
    )][order(-Activité, -Créations, Nom)]
  }, striped = TRUE)

  output$user_login_activity_plot <- shiny::renderPlot({
    ctx <- selected_context()
    refresh()
    activity <- dossier_detail_user_activity_timeline(conn, ctx)
    if (nrow(activity) == 0) return(empty_plot("Aucune activité utilisateur datée"))
    totals <- activity[, .(total = sum(activite + connexions, na.rm = TRUE)), by = username][order(-total)]
    keep <- head(totals$username, 5)
    activity <- activity[username %in% keep]
    wide <- data.table::dcast(activity, date ~ username, value.var = "activite", fun.aggregate = sum, fill = 0)
    if (ncol(wide) <= 1) return(empty_plot("Aucune activité utilisateur datée"))
    chart_par(c(5, 4, 2, 1))
    dates <- as.Date(wide$date)
    values <- as.matrix(wide[, -1, with = FALSE])
    colors <- c(ui_colors$yellow, ui_colors$lavender, ui_colors$rose, ui_colors$blue, ui_colors$peach)[seq_len(ncol(values))]
    xlim <- range(dates, na.rm = TRUE)
    if (identical(xlim[[1]], xlim[[2]])) xlim <- xlim + c(-1, 1)
    graphics::plot(
      xlim,
      c(0, max(values, 1, na.rm = TRUE) * 1.2),
      type = "n",
      xlab = "Date",
      ylab = "Événements REDCap"
    )
    for (i in seq_len(ncol(values))) {
      graphics::lines(dates, values[, i], type = "b", pch = 19, lty = 1, lwd = 2, col = colors[[i]])
    }
    graphics::legend("topleft", legend = colnames(values), col = colors, lty = 1, lwd = 2, bty = "n", text.col = ui_colors$soft)
    graphics::grid(col = ui_colors$grid)
  })

  output$user_inclusion_plot <- shiny::renderPlot({
    ctx <- selected_context()
    refresh()
    inclusions <- dossier_detail_user_inclusion_timeline(conn, ctx)
    if (nrow(inclusions) == 0) return(empty_plot("Aucune création d'enregistrement détectée"))
    totals <- inclusions[, .(total = sum(inclusions, na.rm = TRUE)), by = username][order(-total)]
    keep <- head(totals$username, 5)
    inclusions <- inclusions[username %in% keep]
    wide <- data.table::dcast(inclusions, date ~ username, value.var = "inclusions", fun.aggregate = sum, fill = 0)
    if (ncol(wide) <= 1) return(empty_plot("Aucune création d'enregistrement détectée"))
    chart_par(c(5, 4, 2, 1))
    dates <- as.Date(wide$date)
    values <- as.matrix(wide[, -1, with = FALSE])
    colors <- c(ui_colors$yellow, ui_colors$lavender, ui_colors$rose, ui_colors$blue, ui_colors$peach)[seq_len(ncol(values))]
    xlim <- range(dates, na.rm = TRUE)
    if (identical(xlim[[1]], xlim[[2]])) xlim <- xlim + c(-1, 1)
    graphics::plot(
      xlim,
      c(0, max(values, 1, na.rm = TRUE) * 1.2),
      type = "n",
      xlab = "Date",
      ylab = "Créations"
    )
    for (i in seq_len(ncol(values))) {
      graphics::lines(dates, values[, i], type = "b", pch = 19, lty = 1, lwd = 2, col = colors[[i]])
    }
    graphics::legend("topleft", legend = colnames(values), col = colors, lty = 1, lwd = 2, pch = 19, bty = "n", text.col = ui_colors$soft)
    graphics::grid(col = ui_colors$grid)
  })

  output$records_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    records <- local_registry_record_metric_snapshots(conn, ctx)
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
    ctx <- selected_context()
    refresh()
    logs <- local_registry_log_activity_snapshots(conn, ctx)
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

  output$access_security_summary_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    out <- dossier_detail_access_security_summary(conn, ctx)
    if (nrow(out) == 0) return(data.frame(Message = "Aucun utilisateur synchronisé."))
    out[, .(
      Indicateur = indicateur,
      Valeur = valeur,
      Détail = detail,
      Sévérité = severite
    )]
  }, striped = TRUE)

  output$audit_governance_summary_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    out <- dossier_detail_audit_governance_summary(conn, ctx)
    if (nrow(out) == 0) return(data.frame(Message = "Aucun indicateur d'audit."))
    out[, .(
      Indicateur = indicateur,
      Valeur = valeur,
      Détail = detail,
      Sévérité = severite
    )]
  }, striped = TRUE)

  output$forms_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    forms <- local_registry_form_snapshots(conn, ctx)
    if (nrow(forms) == 0) return(data.frame(Message = "Aucun formulaire synchronisé."))
    completion_icon <- data.table::fifelse(
      is.na(forms$pct_complete), "",
      data.table::fifelse(forms$pct_complete >= 80, "🟢 ", data.table::fifelse(forms$pct_complete >= 50, "🟠 ", "🔴 "))
    )
    forms[, .(
      PID = pid,
      Formulaire = form_name,
      Champs = field_count,
      Obligatoires = required_count,
      Fichiers = file_field_count,
      Répété = ifelse(is_repeating == 1, "🔁 Répété", "Standard"),
      Complétion = paste0(completion_icon, ifelse(is.na(pct_complete), "NA", paste0(pct_complete, " %"))),
      `Avec données` = records_with_data
    )]
  }, striped = TRUE)

  output$forms_completion_plot <- shiny::renderPlot({
    ctx <- selected_context()
    refresh()
    forms <- dossier_detail_forms_completion(conn, ctx)
    if (nrow(forms) == 0) return(empty_plot("Aucun formulaire synchronisé"))
    forms <- forms[seq_len(min(nrow(forms), 15))]
    values <- forms$completion_display
    names(values) <- forms$form_name
    chart_par(c(8, 4, 2, 1))
    graphics::barplot(
      height = values,
      names.arg = names(values),
      col = ifelse(values < 50, ui_colors$rose, ui_colors$lavender),
      border = NA,
      las = 2,
      ylim = c(0, 100),
      ylab = "% complété"
    )
    graphics::abline(h = 50, col = ui_colors$yellow, lty = 2)
    graphics::grid(nx = NA, ny = NULL, col = ui_colors$grid)
  })

  output$roles_summary_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    roles <- dossier_detail_users_by_role(conn, ctx)
    if (nrow(roles) == 0) return(data.frame(Message = "Aucun utilisateur synchronisé."))
    roles[, .(
      Rôle = role_display,
      Utilisateurs = utilisateurs,
      `Droits sensibles` = droits_sensibles,
      Expirés = expires
    )]
  }, striped = TRUE)

  output$users_by_role_plot <- shiny::renderPlot({
    ctx <- selected_context()
    refresh()
    roles <- dossier_detail_users_by_role(conn, ctx)
    if (nrow(roles) == 0) return(empty_plot("Aucun utilisateur synchronisé"))
    values <- roles$utilisateurs
    names(values) <- roles$role_display
    chart_par(c(8, 4, 2, 1))
    graphics::barplot(
      height = values,
      names.arg = names(values),
      col = ui_colors$lavender,
      border = NA,
      las = 2,
      ylab = "Utilisateurs"
    )
    graphics::grid(nx = NA, ny = NULL, col = ui_colors$grid)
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
      Enregistrements = total_records,
      `Snapshots records` = record_metric_rows,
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
