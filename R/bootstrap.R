dashboard_source_files <- function(include_app = FALSE, envir = parent.frame()) {
  domain_files <- file.path(
    "R",
    c(
      "constants.R",
      "utils.R",
      "selected_context.R",
      "local_registry_persistence_contract.R",
      "db.R",
      "models.R",
      "imports.R",
      "local_registry_snapshots.R",
      "queries.R",
      "local_registry_view.R",
      "dossier_detail_projection.R",
      "record_export_workbench.R",
      "pilotage_state.R",
      "secrets.R",
      "redcap_client.R",
      "redcap_api.R",
      "inclusion_evaluator.R",
      "redcap_sync.R",
      "demo_data.R"
    )
  )

  app_files <- file.path(
    "R",
    "app",
    c(
      "ui_helpers.R",
      "action_dashboard_module.R",
      "record_export_module.R",
      "recording_module.R",
      "dictionary_module.R"
    )
  )

  files <- if (isTRUE(include_app)) c(domain_files, app_files) else domain_files
  for (file in files) {
    source(file, local = envir)
  }
  invisible(files)
}
