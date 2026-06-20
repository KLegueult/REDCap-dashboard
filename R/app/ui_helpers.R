status_choices <- setNames(names(PILOTAGE_STATUSES), PILOTAGE_STATUSES)
phase_choices <- setNames(names(REDCAP_PHASES), REDCAP_PHASES)
task_group_choices <- setNames(names(TASK_GROUPS), TASK_GROUPS)
task_importance_choices <- setNames(names(TASK_IMPORTANCE), TASK_IMPORTANCE)
task_status_choices <- setNames(names(TASK_STATUSES), TASK_STATUSES)

ui_colors <- list(
  page_bg = "#F8F5FF",
  surface = "#FFFFFF",
  text = "#2E3247",
  muted = "#737C96",
  soft = "#505A74",
  grid = "#DED8F2",
  lavender = "#B8A7E4",
  yellow = "#E8C75A",
  rose = "#E6B9D0",
  blue = "#AFC2EA",
  peach = "#FFD3A8"
)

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

dt_section <- function(title, output_id) {
  shiny::div(
    class = "table-section dt-section",
    shiny::div(class = "section-title", shiny::h3(title)),
    DT::dataTableOutput(output_id)
  )
}

dt_section_with_actions <- function(title, output_id, ...) {
  actions <- list(...)
  shiny::div(
    class = "table-section dt-section",
    shiny::div(
      class = "section-title",
      shiny::h3(title),
      if (length(actions) > 0) shiny::div(class = "section-actions", actions)
    ),
    DT::dataTableOutput(output_id)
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
      severity_class <- ""
      if ("severity" %in% names(data)) {
        severity <- trimws(as.character(data$severity[[i]] %||% ""))
        if (nzchar(severity)) severity_class <- paste0(" metric-card-", severity)
      }
      shiny::div(
        class = paste0("metric-card", severity_class),
        shiny::span(class = "metric-label", data$label[[i]]),
        shiny::strong(data$value[[i]]),
        shiny::span(class = "metric-detail", data$detail[[i]])
      )
    })
  )
}

empty_plot <- function(message) {
  graphics::par(bg = ui_colors$surface, mar = c(1, 1, 1, 1), fg = ui_colors$text)
  graphics::plot.new()
  graphics::text(.5, .5, message, col = ui_colors$muted, cex = 1)
}

chart_par <- function(mar = c(5, 4, 3, 1)) {
  graphics::par(
    bg = ui_colors$surface,
    fg = ui_colors$text,
    col.axis = ui_colors$soft,
    col.lab = ui_colors$soft,
    col.main = ui_colors$text,
    mar = mar
  )
}
