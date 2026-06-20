register_dictionary_server <- function(output, conn, refresh, selected_context, export_slug) {
  output$dictionary_cards <- shiny::renderUI({
    ctx <- selected_context()
    refresh()
    metric_cards(dossier_detail_dictionary_cards(conn, ctx))
  })

  output$download_dictionary_csv <- shiny::downloadHandler(
    filename = function() {
      ctx <- selected_context()
      if (!isTRUE(ctx$valid)) return(paste0("redcap-pack-dictionnaire-selection-invalide-", format(Sys.Date(), "%Y%m%d"), ".zip"))
      scope <- if (is.na(ctx$pid)) export_slug(ctx$dossier_title) else paste0(export_slug(ctx$dossier_title), "-pid-", export_slug(ctx$pid))
      paste0("redcap-pack-dictionnaire-", scope, "-", format(Sys.Date(), "%Y%m%d"), ".zip")
    },
    content = function(file) {
      ctx <- selected_context()
      shiny::req(isTRUE(ctx$valid))
      write_dictionary_export_zip(conn, ctx$dossier_id, file, redcap_project_id = selected_context_project_id(ctx))
    },
    contentType = "application/zip"
  )

  output$data_dictionary_table <- DT::renderDT({
    ctx <- selected_context()
    refresh()
    fields <- local_registry_dictionary(conn, ctx)
    if (nrow(fields) == 0) fields <- data.frame(Message = "Aucun dictionnaire REDCap synchronisé.")
    options <- list(
      pageLength = 25,
      lengthMenu = list(c(10, 25, 50, 100, -1), c("10", "25", "50", "100", "Tous")),
      autoWidth = TRUE,
      scrollX = TRUE,
      dom = "lfrtip",
      stateSave = FALSE,
      destroy = TRUE
    )
    class_col <- match("Classe", names(fields))
    if (!is.na(class_col)) {
      options$columnDefs <- list(list(targets = class_col - 1L, visible = FALSE, searchable = FALSE))
      options$rowCallback <- DT::JS(
        "function(row, data) {
          var cls = data[data.length - 1];
          if (cls) { $(row).addClass('dict-row').addClass(cls); }
        }"
      )
    }
    DT::datatable(
      fields,
      rownames = FALSE,
      filter = "top",
      escape = FALSE,
      class = "compact stripe dict-data-table",
      options = options,
      selection = "single"
    )
  })

  output$event_dictionary_table <- DT::renderDT({
    ctx <- selected_context()
    refresh()
    events <- local_registry_event_dictionary(conn, ctx)
    if (nrow(events) == 0) events <- data.frame(Message = "Aucun événement synchronisé.")
    DT::datatable(
      events,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 10,
        lengthMenu = list(c(10, 25, 50, 100, -1), c("10", "25", "50", "100", "Tous")),
        autoWidth = TRUE,
        scrollX = TRUE,
        dom = "lfrtip",
        stateSave = FALSE,
        destroy = TRUE
      )
    )
  })

  output$arm_dictionary_table <- DT::renderDT({
    ctx <- selected_context()
    refresh()
    arms <- local_registry_arm_dictionary(conn, ctx)
    if (nrow(arms) == 0) arms <- data.frame(Message = "Aucun bras synchronisé.")
    DT::datatable(
      arms,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 10,
        lengthMenu = list(c(10, 25, 50, 100, -1), c("10", "25", "50", "100", "Tous")),
        autoWidth = TRUE,
        scrollX = TRUE,
        dom = "lfrtip",
        stateSave = FALSE,
        destroy = TRUE
      )
    )
  })

  invisible(TRUE)
}
