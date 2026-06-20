register_recording_server <- function(output, conn, refresh, selected_context) {
  output$recording_cards <- shiny::renderUI({
    ctx <- selected_context()
    refresh()
    metric_cards(dossier_detail_recording_cards(conn, ctx))
  })

  output$form_status_table <- shiny::renderTable({
    ctx <- selected_context()
    refresh()
    out <- dossier_detail_form_status(conn, ctx)
    if (nrow(out) == 0) return(data.frame(Message = "Aucun statut de formulaire synchronisé."))
    out
  }, striped = TRUE)

  output$recording_timeline_plot <- shiny::renderPlot({
    ctx <- selected_context()
    refresh()
    timeline <- dossier_detail_recording_timeline(conn, ctx)
    if (nrow(timeline) == 0) return(empty_plot("Aucune date d'inclusion ou de complétion"))
    ymax <- max(timeline$inclusions, timeline$completions, 1, na.rm = TRUE)
    chart_par(c(5, 4, 2, 1))
    graphics::plot(
      timeline$date,
      timeline$inclusions,
      type = "h",
      lwd = 6,
      lend = "butt",
      col = ui_colors$lavender,
      xlab = "Date",
      ylab = "Événements",
      ylim = c(0, ymax * 1.25)
    )
    graphics::lines(timeline$date, timeline$completions, type = "b", pch = 19, lwd = 2, col = ui_colors$yellow)
    graphics::legend(
      "topleft",
      legend = c("Inclusions", "Complétions"),
      col = c(ui_colors$lavender, ui_colors$yellow),
      lty = c(1, 1),
      pch = c(NA, 19),
      bty = "n",
      text.col = ui_colors$soft
    )
    graphics::grid(col = ui_colors$grid)
  })

  output$form_lock_trend_plot <- shiny::renderPlot({
    ctx <- selected_context()
    refresh()
    trend <- dossier_detail_form_lock_trend(conn, ctx)
    if (nrow(trend) == 0) return(empty_plot("Aucun verrouillage détecté dans les logs"))
    daily <- trend[, .(
      verrouillages = sum(verrouillages, na.rm = TRUE),
      deverrouillages = sum(deverrouillages, na.rm = TRUE)
    ), by = date][order(date)]
    ymax <- max(daily$verrouillages, daily$deverrouillages, 1, na.rm = TRUE)
    chart_par(c(5, 4, 2, 1))
    graphics::plot(
      daily$date,
      daily$verrouillages,
      type = "b",
      pch = 19,
      lwd = 2,
      col = ui_colors$rose,
      xlab = "Date",
      ylab = "Événements",
      ylim = c(0, ymax * 1.25)
    )
    graphics::lines(daily$date, daily$deverrouillages, type = "b", pch = 17, lwd = 2, col = ui_colors$lavender)
    graphics::legend(
      "topleft",
      legend = c("Verrouillages", "Déverrouillages"),
      col = c(ui_colors$rose, ui_colors$lavender),
      lty = 1,
      pch = c(19, 17),
      bty = "n",
      text.col = ui_colors$soft
    )
    graphics::grid(col = ui_colors$grid)
  })

  invisible(TRUE)
}
