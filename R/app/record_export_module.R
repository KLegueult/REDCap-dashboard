record_export_panel_ui <- function() {
  panel(
    "Exporter les enregistrements",
    shiny::fluidRow(
      shiny::column(
        4,
        shiny::selectInput(
          "record_export_recipe_id",
          "Recette sauvegardée",
          choices = c("Aucune" = ""),
          selectize = FALSE
        )
      ),
      shiny::column(4, shiny::textInput("record_export_recipe_name", "Nom de recette", placeholder = "Cohorte analysable")),
      shiny::column(
        4,
        shiny::div(
          class = "record-export-recipe-actions",
          shiny::actionButton("record_export_recipe_load", "Charger", class = "btn-secondary"),
          shiny::actionButton("record_export_recipe_save", "Enregistrer", class = "btn-secondary"),
          shiny::actionButton("record_export_recipe_delete", "Supprimer", class = "btn-ghost")
        )
      )
    ),
    shiny::fluidRow(
      shiny::column(2, shiny::selectInput("record_export_project_id", "PID", choices = NULL)),
      shiny::column(
        3,
        shiny::selectizeInput(
          "record_export_dags",
          "Groupe d'accès (multi-sélection)",
          choices = NULL,
          multiple = TRUE,
          options = list(plugins = list("remove_button"), closeAfterSelect = FALSE)
        )
      ),
      shiny::column(
        2,
        shiny::selectizeInput(
          "record_export_arms",
          "Bras (multi-sélection)",
          choices = NULL,
          multiple = TRUE,
          options = list(plugins = list("remove_button"), closeAfterSelect = FALSE)
        )
      ),
      shiny::column(
        2,
        shiny::selectizeInput(
          "record_export_events",
          "Événements (multi-sélection)",
          choices = NULL,
          multiple = TRUE,
          options = list(plugins = list("remove_button"), closeAfterSelect = FALSE)
        )
      ),
      shiny::column(
        3,
        shiny::selectizeInput(
          "record_export_forms",
          "Formulaires (multi-sélection)",
          choices = NULL,
          multiple = TRUE,
          options = list(plugins = list("remove_button"), closeAfterSelect = FALSE)
        )
      )
    ),
    shiny::fluidRow(
      shiny::column(
        12,
        shiny::selectizeInput(
          "record_export_fields",
          "Variables (multi-sélection)",
          choices = NULL,
          multiple = TRUE,
          options = list(plugins = list("remove_button"), closeAfterSelect = FALSE)
        )
      )
    ),
    shiny::fluidRow(
      shiny::column(
        12,
        shiny::div(
          class = "record-filter-editor logic-builder",
          shiny::div(
            class = "logic-builder-heading",
            shiny::h4("Filtres")
          ),
          shiny::uiOutput("record_export_filter_editor"),
          shiny::div(
            class = "logic-builder-footer",
            shiny::actionButton("record_filter_add_group", "+ groupe", icon = shiny::icon("plus"), class = "btn-secondary logic-add-btn logic-add-group-btn")
          )
        )
      )
    ),
    shiny::fluidRow(
      shiny::column(
        12,
        shiny::div(
          class = "record-export-command-row",
          shiny::div(
            class = "record-export-command-buttons",
            shiny::actionButton("record_filter_apply", "Appliquer", icon = shiny::icon("check"), class = "btn-primary"),
            shiny::actionButton("record_filter_reset", "Réinitialiser", icon = shiny::icon("undo"), class = "btn-ghost")
          ),
          shiny::downloadButton("download_records_export", "Exporter le pack d'enregistrements", class = "btn-secondary")
        ),
        shiny::textAreaInput(
          "record_export_filter_logic",
          "Logique REDCap",
          value = "",
          rows = 2,
          placeholder = "Ex. [age] >= 18"
        )
        )
      )
  )
}

record_filter_field_row <- function(dictionary, variable) {
  if (is.null(dictionary) || nrow(dictionary) == 0) return(NULL)
  variable_key <- as.character(variable %||% "")
  row <- dictionary[dictionary[["variable"]] == variable_key]
  if (nrow(row) == 0) return(NULL)
  row[1]
}

record_filter_operator_choices <- function(field, mapping = NULL) {
  if (is.null(field) || nrow(field) == 0) return(character())
  type <- tolower(as.character(field$type_analyse[[1]] %||% ""))
  redcap_type <- tolower(as.character(field$type_redcap[[1]] %||% ""))
  has_choices <- length(record_filter_choice_options(mapping, field$variable[[1]])) > 0
  RedcapPack::redcap_logic_operator_choices(type, redcap_type, has_choices)
}

record_filter_choice_options <- function(mapping, variable) {
  if (is.null(mapping) || nrow(mapping) == 0) return(character())
  variable_key <- as.character(variable %||% "")
  rows <- mapping[mapping[["variable"]] == variable_key]
  if (nrow(rows) == 0) return(character())
  rows <- rows[!is.na(code) & nzchar(trimws(code))]
  if (nrow(rows) == 0) return(character())
  labels <- paste0(rows$code, " - ", dictionary_truncate(rows$libelle, 72))
  stats::setNames(rows$code, labels)
}

record_filter_value_input_id <- function(id, variable) {
  variable_key <- gsub("[^A-Za-z0-9_]+", "_", as.character(variable %||% ""))
  variable_key <- gsub("(^_+|_+$)", "", variable_key)
  if (!nzchar(variable_key)) variable_key <- "value"
  paste("record_filter_value", id, variable_key, sep = "_")
}

record_filter_value_ui <- function(id, field, mapping, operator, input = NULL) {
  if (is.null(field) || nrow(field) == 0) return(NULL)
  variable <- field$variable[[1]]
  type <- tolower(as.character(field$type_analyse[[1]] %||% ""))
  redcap_type <- tolower(as.character(field$type_redcap[[1]] %||% ""))
  value_id <- record_filter_value_input_id(id, variable)
  selected_value <- if (is.null(input)) NULL else input[[value_id]]
  input_kind <- RedcapPack::redcap_logic_operator_input_kind(operator)
  if (identical(input_kind, "none")) return(NULL)
  multiple <- identical(input_kind, "multi")

  if (identical(redcap_type, "checkbox")) {
    choices <- record_filter_choice_options(mapping, variable)
    if (length(choices) == 0) return(shiny::div(class = "field-note", "Aucune modalité synchronisée."))
    selected <- intersect(as.character(selected_value %||% character()), unname(choices))
    return(shiny::selectInput(value_id, "Valeurs", choices = choices, selected = selected, multiple = TRUE))
  }
  if (length(record_filter_choice_options(mapping, variable)) > 0) {
    choices <- record_filter_choice_options(mapping, variable)
    if (multiple) {
      selected <- intersect(as.character(selected_value %||% character()), unname(choices))
      return(shiny::selectInput(value_id, "Valeurs", choices = choices, selected = selected, multiple = TRUE))
    }
    return(shiny::selectInput(value_id, "Valeur", choices = c("Choisir..." = "", choices), selected = selected_value %||% ""))
  }
  if (type %in% c("date", "posixct")) {
    date_value <- suppressWarnings(as.Date(selected_value %||% NA_character_))
    return(suppressWarnings(shiny::dateInput(value_id, "Date", value = date_value, format = "yyyy-mm-dd", language = "fr")))
  }
  if (type %in% c("integer", "numeric")) {
    numeric_value <- suppressWarnings(as.numeric(selected_value %||% NA_real_))
    return(shiny::numericInput(value_id, "Valeur", value = if (is.na(numeric_value)) NULL else numeric_value))
  }
  shiny::textInput(value_id, "Valeur", value = selected_value %||% "")
}

record_filter_row_ui <- function(id, dictionary, mapping, input) {
  choices <- record_filter_field_choices(dictionary)
  if (length(choices) == 0) return(NULL)

  field_id <- paste0("record_filter_field_", id)
  operator_id <- paste0("record_filter_operator_", id)
  selected_field <- input[[field_id]] %||% unname(choices[[1]])
  if (!selected_field %in% unname(choices)) selected_field <- unname(choices[[1]])
  field <- record_filter_field_row(dictionary, selected_field)

  operators <- record_filter_operator_choices(field, mapping)
  selected_operator <- input[[operator_id]] %||% unname(operators[[1]])
  if (!selected_operator %in% unname(operators)) selected_operator <- unname(operators[[1]])

  shiny::div(
    class = "record-filter-row logic-rule logic-pill-condition",
    shiny::div(class = "record-filter-field logic-rule-field", shiny::selectizeInput(
      field_id,
      "Variable",
      choices = choices,
      selected = selected_field,
      options = list(placeholder = "Rechercher une variable", maxOptions = 2000)
    )),
    shiny::div(class = "record-filter-operator logic-rule-operator", shiny::selectInput(operator_id, "Condition", choices = operators, selected = selected_operator)),
    shiny::div(class = "record-filter-value logic-rule-value", record_filter_value_ui(id, field, mapping, selected_operator, input)),
    shiny::div(class = "record-filter-remove logic-rule-actions", record_filter_button_event("record_filter_remove_rule", id, "Retirer", class = "btn btn-sm btn-ghost btn-icon-only", icon = "xmark"))
  )
}

record_filter_op_label <- function(op) {
  if (identical(op, "OR")) "OU" else "ET"
}

record_filter_op_class <- function(op) {
  if (identical(op, "OR")) "logic-op-or" else "logic-op-and"
}

record_filter_toggle_event <- function(input_id, current_op, title = "Basculer ET / OU") {
  current_op <- if (identical(current_op, "OR")) "OR" else "AND"
  next_op <- if (identical(current_op, "OR")) "AND" else "OR"
  shiny::tags$button(
    type = "button",
    class = paste("logic-connector-chip logic-toggle-chip", record_filter_op_class(current_op)),
    title = title,
    onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;", input_id, next_op),
    record_filter_op_label(current_op)
  )
}

record_filter_group_ui <- function(group, display_index, dictionary, mapping, input) {
  group_op <- input[[paste0("record_filter_group_op_", group$gid)]] %||% "AND"
  rule_rows <- lapply(seq_along(group$rules), function(index) {
    id <- group$rules[[index]]
    item <- list(record_filter_row_ui(id, dictionary, mapping, input))
    if (index < length(group$rules)) {
      item <- c(item, list(record_filter_toggle_event(
        paste0("record_filter_group_op_", group$gid),
        group_op,
        "Basculer les filtres du groupe"
      )))
    }
    shiny::tagList(item)
  })
  join_op <- input[[paste0("record_filter_group_join_", group$gid)]] %||% "AND"
  join_control <- if (display_index <= 1L) {
    shiny::span(class = "logic-group-join-start", "SI")
  } else {
    record_filter_toggle_event(
      paste0("record_filter_group_join_", group$gid),
      join_op,
      "Basculer le lien avec le groupe précédent"
    )
  }
  shiny::div(
    class = "record-filter-group logic-group",
    shiny::div(class = paste("logic-group-join logic-connector-select", record_filter_op_class(join_op)), join_control),
    shiny::div(
      class = paste("logic-pill-group", record_filter_op_class(group_op)),
      shiny::span(class = "logic-group-bracket", "("),
      shiny::div(
        class = "logic-group-body",
        shiny::div(
          class = "record-filter-group-heading logic-group-heading",
          shiny::div(
            class = "logic-group-actions",
            record_filter_button_event("record_filter_add_rule_to", group$gid, "+ filtre", class = "btn btn-sm btn-secondary logic-add-btn logic-inline-add-btn", icon = "plus"),
            record_filter_button_event("record_filter_remove_group", group$gid, "Supprimer le groupe", class = "btn btn-sm btn-ghost btn-icon-only", icon = "xmark")
          )
        ),
        shiny::div(class = "logic-rule-list", do.call(shiny::tagList, rule_rows))
      ),
      shiny::span(class = "logic-group-bracket", ")")
    )
  )
}

record_filter_button_event <- function(input_id, value, label, class = "btn btn-sm btn-secondary", icon = NULL) {
  shiny::tags$button(
    type = "button",
    class = class,
    title = label,
    onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'}); return false;", input_id, value),
    if (!is.null(icon)) shiny::icon(icon),
    shiny::span(label)
  )
}

build_record_filter_tree <- function(structure, top_op, input, dictionary, mapping) {
  group_nodes <- lapply(structure, function(group) {
    rules <- lapply(group$rules, build_record_filter_rule, input = input, dictionary = dictionary, mapping = mapping)
    rules <- Filter(Negate(is.null), rules)
    if (length(rules) == 0) return(NULL)
    list(
      type = "group",
      op = input[[paste0("record_filter_group_op_", group$gid)]] %||% "AND",
      children = rules
    )
  })
  group_nodes <- Filter(Negate(is.null), group_nodes)
  if (length(group_nodes) == 0) return(NULL)
  if (length(group_nodes) == 1) return(group_nodes[[1]])
  tree <- group_nodes[[1]]
  for (index in seq.int(2L, length(group_nodes))) {
    gid <- structure[[index]]$gid
    join_op <- input[[paste0("record_filter_group_join_", gid)]] %||% top_op %||% "AND"
    tree <- list(type = "group", op = join_op, children = list(tree, group_nodes[[index]]))
  }
  tree
}

build_record_filter_rule <- function(id, input, dictionary, mapping) {
  field_id <- paste0("record_filter_field_", id)
  operator_id <- paste0("record_filter_operator_", id)
  variable <- input[[field_id]] %||% ""
  operator <- input[[operator_id]] %||% ""
  field <- record_filter_field_row(dictionary, variable)
  if (is.null(field) || nrow(field) == 0) return(NULL)

  value_id <- record_filter_value_input_id(id, variable)
  value <- input[[value_id]] %||% NULL
  if (inherits(value, "Date")) value <- format(value, "%Y-%m-%d")
  input_kind <- RedcapPack::redcap_logic_operator_input_kind(operator)
  predicate <- if (identical(input_kind, "multi")) {
    RedcapPack::redcap_logic_predicate(operator, values = value)
  } else {
    RedcapPack::redcap_logic_predicate(operator, value = value)
  }
  if (is.null(predicate)) return(NULL)

  list(
    type = "rule",
    form = field$formulaire[[1]] %||% "",
    variable = variable,
    deduced_type = field$type_analyse[[1]] %||% "character",
    predicate = predicate
  )
}

register_record_export_server <- function(input, output, session, conn, refresh, bump,
                                          dossiers, projects,
                                          selected_dossier_id,
                                          selected_record_export_context,
                                          selected_record_export_project_id,
                                          scoped_project_id,
                                          update_selectize_multiple,
                                          export_slug) {
  record_filter_structure <- shiny::reactiveVal(list(list(gid = 1L, rules = integer(0))))
  record_filter_group_counter <- shiny::reactiveVal(1L)
  record_filter_rule_counter <- shiny::reactiveVal(0L)
  record_export_recipe_loading <- shiny::reactiveVal(FALSE)

  update_record_export_scope_inputs <- function(project_id, selected_arms = NULL,
                                                selected_dags = NULL,
                                                selected_events = NULL,
                                                selected_forms = NULL) {
    choices <- record_export_scope_choices(
      conn,
      project_id,
      selected_arms = selected_arms,
      selected_dags = selected_dags,
      selected_events = selected_events,
      selected_forms = selected_forms
    )
    if (!isTRUE(choices$valid)) {
      update_selectize_multiple("record_export_arms", character())
      update_selectize_multiple("record_export_dags", character())
      update_selectize_multiple("record_export_events", character())
      update_selectize_multiple("record_export_forms", character())
      update_selectize_multiple("record_export_fields", character())
      return(invisible(FALSE))
    }

    update_selectize_multiple("record_export_arms", choices$arms, choices$selected_arms)
    update_selectize_multiple("record_export_dags", choices$dags, choices$selected_dags)
    update_selectize_multiple("record_export_events", choices$events, choices$selected_events)
    update_selectize_multiple("record_export_forms", choices$forms, choices$selected_forms)
    invisible(TRUE)
  }

  update_record_export_field_inputs <- function(project_id, selected_forms = NULL,
                                                selected_fields = NULL) {
    project_id <- suppressWarnings(as.integer(project_id %||% NA_integer_))
    if (is.na(project_id)) {
      update_selectize_multiple("record_export_fields", character())
      return(invisible(FALSE))
    }
    current_forms <- selected_forms
    if (is.null(current_forms)) current_forms <- shiny::isolate(input$record_export_forms)
    current_fields <- selected_fields
    if (is.null(current_fields)) current_fields <- shiny::isolate(input$record_export_fields)

    field_data <- record_export_field_data(conn, project_id, forms = current_forms, selected_fields = current_fields)
    update_selectize_multiple("record_export_fields", field_data$choices, field_data$selected_fields)
    invisible(TRUE)
  }

  update_record_export_recipe_input <- function(selected_recipe = NULL) {
    dossier_id <- suppressWarnings(as.integer(input$selected_dossier %||% NA_integer_))
    if (is.na(dossier_id)) {
      d <- dossiers()
      if (nrow(d) > 0) dossier_id <- as.integer(d$id[[1]])
    }
    project_id <- scoped_project_id(input$record_export_project_id, dossier_id)
    if (is.na(project_id)) {
      p <- projects()
      if (!is.na(dossier_id)) p <- p[p[["dossier_id"]] == dossier_id]
      if (nrow(p) > 0) project_id <- as.integer(p$id[[1]])
    }
    recipes <- if (is.na(dossier_id)) data.table::data.table() else list_export_recipes(conn, dossier_id = dossier_id)
    if (nrow(recipes) == 0 && !is.na(project_id)) {
      recipes <- list_export_recipes(conn, redcap_project_id = project_id)
    }
    choices <- if (nrow(recipes) == 0) character() else stats::setNames(as.character(recipes$id), paste0(recipes$name, " - PID ", recipes$pid))
    if (is.null(selected_recipe)) {
      current <- shiny::isolate(as.character(input$record_export_recipe_id %||% ""))
      selected_recipe <- if (nzchar(current) && current %in% unname(choices)) current else ""
    } else {
      selected_recipe <- as.character(selected_recipe %||% "")
      if (!selected_recipe %in% unname(choices)) selected_recipe <- ""
    }
    shiny::updateSelectInput(
      session,
      "record_export_recipe_id",
      choices = c("Aucune" = "", choices),
      selected = selected_recipe
    )
    invisible(TRUE)
  }

  record_export_filter_data <- shiny::reactive({
    refresh()
    ctx <- selected_record_export_context()
    project_id <- selected_context_project_id(ctx)
    if (is.na(project_id)) return(record_filter_empty_dictionary())
    out <- record_export_field_data(conn, project_id, forms = input$record_export_forms)
    dictionary <- data.table::as.data.table(out$dictionary %||% data.table::data.table())
    mapping <- data.table::as.data.table(out$mapping %||% data.table::data.table())
    if (nrow(dictionary) == 0) return(record_filter_empty_dictionary())

    if (!"type_redcap" %in% names(dictionary)) dictionary[, type_redcap := ""]
    dictionary <- dictionary[is.na(type_redcap) | !tolower(type_redcap) %in% "descriptive"]
    dictionary <- dictionary[!is.na(variable) & nzchar(trimws(variable))]
    dictionary <- dictionary[order(formulaire, variable)]
    list(dictionary = dictionary, mapping = mapping)
  })

  shiny::observe({
    refresh()
    update_record_export_recipe_input()
  })
  session$onFlushed(function() shiny::isolate(update_record_export_recipe_input()), once = TRUE)

  shiny::observe({
    refresh()
    input$dossier_detail_tabs
    project_id <- selected_record_export_project_id()
    selected_arms <- shiny::isolate(input$record_export_arms)
    selected_dags <- shiny::isolate(input$record_export_dags)
    selected_events <- shiny::isolate(input$record_export_events)
    selected_forms <- shiny::isolate(input$record_export_forms)
    selected_fields <- shiny::isolate(input$record_export_fields)
    update_record_export_scope_inputs(
      project_id,
      selected_arms = selected_arms,
      selected_dags = selected_dags,
      selected_events = selected_events,
      selected_forms = selected_forms
    )
    update_record_export_field_inputs(project_id, selected_forms = selected_forms, selected_fields = selected_fields)
  })

  shiny::observeEvent(input$record_export_forms, {
    project_id <- selected_record_export_project_id()
    update_record_export_field_inputs(
      project_id,
      selected_forms = input$record_export_forms,
      selected_fields = shiny::isolate(input$record_export_fields)
    )
  })

  shiny::observeEvent(input$record_export_recipe_save, {
    project_id <- selected_record_export_project_id()
    name <- trimws(as.character(input$record_export_recipe_name %||% ""))
    if (is.na(project_id) || !nzchar(name)) {
      shiny::showNotification("Nom de recette et PID requis.", type = "warning")
      return()
    }
    recipe_id <- upsert_export_recipe(
      conn,
      project_id,
      name,
      arms = input$record_export_arms,
      dags = input$record_export_dags,
      events = input$record_export_events,
      forms = input$record_export_forms,
      fields = input$record_export_fields,
      filter_logic = input$record_export_filter_logic
    )
    bump()
    update_record_export_recipe_input(recipe_id)
    session$onFlushed(function() shiny::isolate(update_record_export_recipe_input(recipe_id)), once = TRUE)
    shiny::showNotification("Recette d'export enregistrée.", type = "message")
  })

  shiny::observeEvent(input$record_export_recipe_load, {
    recipe_id <- suppressWarnings(as.integer(input$record_export_recipe_id %||% NA_integer_))
    if (is.na(recipe_id)) {
      shiny::showNotification("Sélectionne une recette à charger.", type = "warning")
      return()
    }
    recipe <- get_export_recipe(conn, recipe_id)
    project_id <- scoped_project_id(recipe$redcap_project_id[[1]], selected_dossier_id())
    if (is.na(project_id)) {
      update_record_export_recipe_input("")
      shiny::showNotification("Recette hors du dossier sélectionné.", type = "warning")
      return()
    }
    forms <- recipe$forms[[1]]
    fields <- recipe$fields[[1]]
    record_export_recipe_loading(TRUE)
    shiny::updateTextInput(session, "record_export_recipe_name", value = recipe$name[[1]])
    shiny::updateSelectInput(session, "record_export_project_id", selected = as.character(project_id))
    update_record_export_scope_inputs(
      project_id,
      selected_arms = recipe$arms[[1]],
      selected_dags = recipe$dags[[1]],
      selected_events = recipe$events[[1]],
      selected_forms = forms
    )
    update_record_export_field_inputs(project_id, selected_forms = forms, selected_fields = fields)
    record_filter_group_counter(record_filter_group_counter() + 1L)
    record_filter_structure(list(list(gid = record_filter_group_counter(), rules = integer(0))))
    shiny::updateTextAreaInput(session, "record_export_filter_logic", value = recipe$filter_logic[[1]] %||% "")
    session$onFlushed(function() record_export_recipe_loading(FALSE), once = TRUE)
    shiny::showNotification("Recette d'export chargée.", type = "message")
  })

  shiny::observeEvent(input$record_export_recipe_delete, {
    recipe_id <- suppressWarnings(as.integer(input$record_export_recipe_id %||% NA_integer_))
    if (is.na(recipe_id)) {
      shiny::showNotification("Sélectionne une recette à supprimer.", type = "warning")
      return()
    }
    recipe <- delete_export_recipe(conn, recipe_id)
    bump()
    update_record_export_recipe_input("")
    shiny::updateTextInput(session, "record_export_recipe_name", value = "")
    shiny::showNotification(paste0("Recette supprimée: ", recipe$name[[1]]), type = "message")
  })

  shiny::observeEvent(input$record_export_project_id, {
    record_filter_group_counter(record_filter_group_counter() + 1L)
    record_filter_structure(list(list(gid = record_filter_group_counter(), rules = integer(0))))
    if (!isTRUE(record_export_recipe_loading())) {
      shiny::updateTextAreaInput(session, "record_export_filter_logic", value = "")
    }
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$record_filter_add_group, {
    record_filter_group_counter(record_filter_group_counter() + 1L)
    record_filter_structure(c(record_filter_structure(), list(list(gid = record_filter_group_counter(), rules = integer(0)))))
  })

  shiny::observeEvent(input$record_filter_add_rule_to, {
    gid <- input$record_filter_add_rule_to
    record_filter_rule_counter(record_filter_rule_counter() + 1L)
    rid <- record_filter_rule_counter()
    record_filter_structure(lapply(record_filter_structure(), function(group) {
      if (identical(as.integer(group$gid), as.integer(gid))) group$rules <- c(group$rules, rid)
      group
    }))
  })

  shiny::observeEvent(input$record_filter_remove_rule, {
    rid <- input$record_filter_remove_rule
    record_filter_structure(lapply(record_filter_structure(), function(group) {
      group$rules <- setdiff(group$rules, rid)
      group
    }))
  })

  shiny::observeEvent(input$record_filter_remove_group, {
    gid <- input$record_filter_remove_group
    record_filter_structure(Filter(function(group) !identical(as.integer(group$gid), as.integer(gid)), record_filter_structure()))
  })

  shiny::observeEvent(input$record_filter_reset, {
    record_filter_group_counter(record_filter_group_counter() + 1L)
    record_filter_structure(list(list(gid = record_filter_group_counter(), rules = integer(0))))
    shiny::updateTextAreaInput(session, "record_export_filter_logic", value = "")
  })

  output$record_export_filter_editor <- shiny::renderUI({
    filter_data <- record_export_filter_data()
    dictionary <- filter_data$dictionary
    mapping <- filter_data$mapping
    groups <- record_filter_structure()
    if (nrow(dictionary) == 0) {
      return(shiny::div(class = "status-line status-warn", "Synchronise le dictionnaire REDCap du PID pour activer les filtres guidés."))
    }
    if (length(groups) == 0) {
      return(shiny::div(class = "field-note", "Aucune règle. La logique REDCap peut aussi être saisie directement ci-dessous."))
    }
    shiny::div(
      class = "logic-pill-root",
      lapply(seq_along(groups), function(index) {
        record_filter_group_ui(groups[[index]], index, dictionary = dictionary, mapping = mapping, input = input)
      })
    )
  })

  record_export_filter_logic_from_editor <- shiny::reactive({
    filter_data <- record_export_filter_data()
    dictionary <- filter_data$dictionary
    mapping <- filter_data$mapping
    if (nrow(dictionary) == 0) return("")

    tree <- build_record_filter_tree(record_filter_structure(), input$record_filter_top_op, input, dictionary, mapping)
    RedcapPack::redcap_logic_render_node(tree)
  })

  shiny::observeEvent(input$record_filter_apply, {
    logic <- record_export_filter_logic_from_editor()
    shiny::updateTextAreaInput(session, "record_export_filter_logic", value = logic)
  })

  output$download_records_export <- shiny::downloadHandler(
    filename = function() {
      ctx <- tryCatch(selected_record_export_context(), error = function(err) NULL)
      record_export_download_filename(
        ctx,
        recipe_name = input$record_export_recipe_name,
        export_slug = export_slug
      )
    },
    content = function(file) {
      request <- NULL
      result <- tryCatch({
        ctx <- selected_record_export_context()
        project_id <- selected_context_project_id(ctx, require = TRUE)
        request <- record_export_request(
          project_id,
          arms = input$record_export_arms,
          dags = input$record_export_dags,
          events = input$record_export_events,
          forms = input$record_export_forms,
          fields = input$record_export_fields,
          filter_logic = input$record_export_filter_logic
        )
        write_record_export_request_zip(conn, request, file)
        TRUE
      }, error = function(err) {
        write_record_export_error_zip(file, conditionMessage(err), request = request)
        shiny::showNotification(
          paste0("Export impossible: ", conditionMessage(err)),
          type = "error",
          duration = 8
        )
        FALSE
      })
      invisible(result)
    },
    contentType = "application/zip"
  )

  invisible(TRUE)
}
