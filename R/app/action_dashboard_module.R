action_dashboard_ui <- function() {
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(
        12,
        shiny::div(
          class = "action-dashboard-heading",
          shiny::h2("Portefeuille REDCap"),
          shiny::span(class = "status-line", paste0("Synthèse du ", format(Sys.Date(), "%d/%m/%Y")))
        )
      )
    ),
    shiny::fluidRow(
      shiny::column(12, shiny::uiOutput("dashboard_key_indicators"))
    ),
    shiny::fluidRow(
      shiny::column(
        12,
        shiny::div(
          class = "task-toolbar",
          shiny::actionButton("open_new_task_modal", "Nouvelle tâche", class = "btn-primary")
        )
      )
    ),
    shiny::fluidRow(
      shiny::column(12, dt_section("Tâches de projet", "dashboard_tasks_table"))
    ),
    shiny::fluidRow(
      shiny::column(12, dt_section("Tous les projets REDCap", "dashboard_projects_table"))
    ),
    shiny::fluidRow(
      shiny::column(7, dt_section("Actions prioritaires", "dashboard_actions_table")),
      shiny::column(5, dt_section("Indicateurs clés", "dashboard_indicators_table"))
    )
  )
}

dashboard_dt <- function(data, page_length = 10, escape = TRUE) {
  DT::datatable(
    data,
    rownames = FALSE,
    filter = "top",
    escape = escape,
    class = "compact stripe dashboard-data-table",
    options = list(
      pageLength = page_length,
      lengthMenu = list(c(10, 25, 50, 100, -1), c("10", "25", "50", "100", "Tous")),
      autoWidth = TRUE,
      scrollX = TRUE,
      dom = "lfrtip",
      stateSave = FALSE,
      destroy = TRUE
    )
  )
}

dashboard_task_dt <- function(data, page_length = 10) {
  if (!".task_id" %in% names(data)) return(dashboard_dt(data, page_length = page_length))
  DT::datatable(
    data,
    rownames = FALSE,
    filter = "top",
    escape = FALSE,
    class = "compact stripe dashboard-data-table dashboard-task-table",
    selection = "none",
    callback = DT::JS(
      "table.on('click', 'tbody tr', function() {
        var row = table.row(this);
        var data = row.data();
        if (data && data.length) {
          Shiny.setInputValue('dashboard_task_clicked', data[0], {priority: 'event'});
        }
      });"
    ),
    options = list(
      pageLength = page_length,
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

register_action_dashboard_server <- function(input, output, session, conn, refresh, bump) {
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

  first_choice_value <- function(choices) {
    values <- as.character(unname(choices))
    if (length(values) == 0) character(0) else values[[1]]
  }

  task_modal_task_id <- shiny::reactiveVal(NULL)

  task_dossier_choices <- function() {
    dossiers <- data.table::as.data.table(DBI::dbGetQuery(conn, "SELECT id, title FROM dossiers ORDER BY title"))
    if (nrow(dossiers) == 0) character() else stats::setNames(as.character(dossiers$id), dossiers$title)
  }

  task_project_choices <- function(dossier_id) {
    dossier_id <- suppressWarnings(as.integer(dossier_id %||% NA_integer_))
    projects <- if (is.na(dossier_id)) {
      data.table::data.table()
    } else {
      data.table::as.data.table(DBI::dbGetQuery(
        conn,
        "SELECT id, pid FROM redcap_projects WHERE dossier_id = ? ORDER BY pid",
        params = list(dossier_id)
      ))
    }
    if (nrow(projects) == 0) character() else stats::setNames(as.character(projects$id), paste0("PID ", projects$pid))
  }

  task_owner_input_choices <- function(project_id, current_owner = "") {
    target_project_id <- suppressWarnings(as.integer(project_id %||% NA_integer_))
    choices <- task_owner_choices(conn, redcap_project_id = target_project_id)
    current_owner <- trimws(as.character(current_owner %||% ""))
    if (nzchar(current_owner) && !current_owner %in% unname(choices)) {
      choices <- c(stats::setNames(current_owner, current_owner), choices)
    }
    choices
  }

  task_modal_ui <- function(task = NULL) {
    edit_mode <- !is.null(task)
    task_code <- if (edit_mode) as.character(task$task_code[[1]] %||% "") else ""
    if (edit_mode && !nzchar(task_code)) task_code <- paste0("T-", sprintf("%03d", task$id[[1]]))
    pid_label <- if (edit_mode) {
      pid <- as.character(task$pid[[1]] %||% "")
      if (nzchar(pid)) paste0("PID ", pid) else "Sans PID"
    } else {
      ""
    }
    dossier_choices <- if (edit_mode) {
      stats::setNames(as.character(task$dossier_id[[1]]), task$dossier[[1]])
    } else {
      task_dossier_choices()
    }
    dossier_selected <- if (edit_mode) as.character(task$dossier_id[[1]]) else first_choice_value(dossier_choices)

    project_id <- if (edit_mode) suppressWarnings(as.integer(task$redcap_project_id[[1]] %||% NA_integer_)) else NA_integer_
    project_choices <- if (edit_mode && !is.na(project_id)) {
      stats::setNames(as.character(project_id), paste0("PID ", task$pid[[1]] %||% ""))
    } else {
      task_project_choices(dossier_selected)
    }
    project_selected <- if (edit_mode && !is.na(project_id)) as.character(project_id) else first_choice_value(project_choices)

    owner_choices <- task_owner_input_choices(
      project_selected,
      current_owner = if (edit_mode) task$owner[[1]] else ""
    )
    owner_selected <- if (edit_mode) task$owner[[1]] else first_choice_value(owner_choices)

    due_value <- if (edit_mode && !is.na(task$due_date[[1]]) && nzchar(task$due_date[[1]])) {
      as.Date(task$due_date[[1]])
    } else {
      Sys.Date() + 7
    }
    shiny::modalDialog(
      title = if (edit_mode) paste0("Modifier la tâche ", task_code) else "Nouvelle tâche",
      size = "l",
      shiny::div(
        class = "task-modal",
        if (edit_mode) {
          shiny::div(
            class = "task-modal-id",
            shiny::code(task_code),
            shiny::span(paste0(task$dossier[[1]], " | ", pid_label))
          )
        },
        shiny::fluidRow(
          shiny::column(4, shiny::selectInput("task_dossier_id", "Projet", choices = dossier_choices, selected = dossier_selected)),
          shiny::column(3, shiny::selectInput("task_project_id", "PID", choices = project_choices, selected = project_selected)),
          shiny::column(5, shiny::selectInput("task_owner", "Assigné à", choices = owner_choices, selected = owner_selected))
        ),
        shiny::fluidRow(
          shiny::column(5, shiny::textInput("task_title", "Tâche", value = if (edit_mode) task$title[[1]] else "")),
          shiny::column(3, shiny::selectInput("task_group", "Type", task_group_choices, selected = if (edit_mode) task$task_group[[1]] else "cadrage")),
          shiny::column(2, shiny::selectInput("task_importance", "Importance", task_importance_choices, selected = if (edit_mode) task$importance[[1]] else "normale")),
          shiny::column(2, shiny::dateInput("task_due_date", "Échéance", value = due_value, format = "yyyy-mm-dd", language = "fr"))
        ),
        if (edit_mode) {
          shiny::fluidRow(
            shiny::column(4, shiny::selectInput("task_status", "Statut", task_status_choices, selected = task$status[[1]]))
          )
        }
      ),
      footer = shiny::tagList(
        shiny::modalButton("Annuler"),
        shiny::actionButton("save_task_modal", if (edit_mode) "Enregistrer" else "Créer", class = "btn-primary")
      ),
      easyClose = TRUE
    )
  }

  open_task_modal <- function(task = NULL) {
    task_modal_task_id(if (is.null(task)) NULL else task$id[[1]])
    shiny::showModal(task_modal_ui(task))
  }

  shiny::observeEvent(input$open_new_task_modal, {
    open_task_modal()
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$task_dossier_id, {
    if (!is.null(task_modal_task_id())) return(invisible(FALSE))
    project_choices <- task_project_choices(input$task_dossier_id)
    update_select_preserving("task_project_id", project_choices)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$task_project_id, {
    current_owner <- if (is.null(task_modal_task_id())) "" else {
      tryCatch(get_roadmap_task(conn, task_modal_task_id())$owner[[1]], error = function(err) "")
    }
    choices <- task_owner_input_choices(input$task_project_id, current_owner = current_owner)
    update_select_preserving("task_owner", choices)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$dashboard_task_clicked, {
    task <- tryCatch(get_roadmap_task(conn, input$dashboard_task_clicked), error = function(err) err)
    if (inherits(task, "error")) {
      shiny::showNotification(conditionMessage(task), type = "error")
      return(invisible(FALSE))
    }
    open_task_modal(task)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$save_task_modal, {
    task_id <- task_modal_task_id()
    if (is.null(input$task_owner) || !nzchar(input$task_owner)) {
      shiny::showNotification("Aucun utilisateur synchronisé pour ce PID.", type = "error")
      return(invisible(FALSE))
    }
    result <- tryCatch({
      if (is.null(task_id)) {
        if (is.null(input$task_project_id) || !nzchar(input$task_project_id)) {
          stop("Rattache d'abord un PID REDCap au projet.", call. = FALSE)
        }
        insert_roadmap_task(
          conn,
          dossier_id = as.integer(input$task_dossier_id),
          redcap_project_id = as.integer(input$task_project_id),
          task_group = input$task_group,
          title = input$task_title,
          owner = input$task_owner,
          due_date = input$task_due_date,
          importance = input$task_importance,
          status = "a_faire",
          source_template = "manual"
        )
      } else {
        update_roadmap_task(
          conn,
          task_id = task_id,
          task_group = input$task_group,
          title = input$task_title,
          owner = input$task_owner,
          due_date = input$task_due_date,
          importance = input$task_importance,
          status = input$task_status
        )
      }
    }, error = function(err) err)
    if (inherits(result, "error")) {
      shiny::showNotification(conditionMessage(result), type = "error")
      return(invisible(FALSE))
    }
    shiny::removeModal()
    task_modal_task_id(NULL)
    shiny::showNotification(if (is.null(task_id)) "Tâche créée." else "Tâche modifiée.", type = "message")
    bump()
  }, ignoreInit = TRUE)

  output$dashboard_key_indicators <- shiny::renderUI({
    refresh()
    metric_cards(dashboard_key_indicators(conn))
  })

  output$dashboard_projects_table <- DT::renderDT({
    refresh()
    dashboard_dt(dashboard_project_matrix(conn), page_length = 25)
  })

  output$dashboard_tasks_table <- DT::renderDT({
    refresh()
    dashboard_task_dt(dashboard_project_tasks(conn), page_length = 10)
  })

  output$dashboard_actions_table <- DT::renderDT({
    refresh()
    dashboard_dt(dashboard_priority_actions(conn), page_length = 10)
  })

  output$dashboard_indicators_table <- DT::renderDT({
    refresh()
    dashboard_dt(dashboard_main_indicators(conn), page_length = 10)
  })

  invisible(TRUE)
}
