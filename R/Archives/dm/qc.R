# =============================================================================
# R/45_qc_report.R — Contrôle qualité après data management
# =============================================================================
#
# EXPORTE   : qc_report, redcap_cache_info
# DÉPEND DE : R/00_operators.R (%||%), R/01_logging.R (.msg), data.table
#
# Conçu pour être appelé après `tar_make()` :
#   targets::tar_load(project)
#   qc_report(project)
#
# Affiche en console :
#   - dimensions par formulaire,
#   - % de données manquantes par variable (top 10),
#   - doublons potentiels de record_id,
#   - variables constantes (suspectes : champ jamais rempli ou figé),
#   - résumé global.
# =============================================================================


#' Rapport de contrôle qualité après import / DM
#'
#' @param x Soit un `redcap_project` (sortie de `import_redcap_project()`),
#'   soit une liste nommée de `data.table` (un par formulaire), soit la
#'   structure historique `list(records = ..., metadata = ...)`.
#' @param top_missing Nombre de variables les plus lacunaires à afficher.
#' @return Liste invisible (par formulaire) : missing, dups, constants.
#' @export
qc_report <- function(x, top_missing = 10L) {

  records <- if (inherits(x, "redcap_project"))           x$data
             else if (is.list(x) && !is.null(x$records))  x$records
             else if (is.list(x) && !is.data.frame(x))    x
             else NULL

  if (is.null(records) || !length(records)) {
    .msg("qc_report : aucun formulaire trouvé en entrée", "warn")
    return(invisible(NULL))
  }

  rule <- strrep("─", 64)
  cat("\n", rule, "\n", sep = "")
  cat("  Rapport QC — ", length(records),
      " formulaire(s)\n", sep = "")
  cat(rule, "\n", sep = "")

  out <- list()

  for (form_name in names(records)) {
    dt <- records[[form_name]]
    if (!nrow(dt)) {
      cat(sprintf("\n[%s] vide\n", form_name))
      next
    }

    cat(sprintf("\n[%s]  %d lignes × %d colonnes\n",
                form_name, nrow(dt), ncol(dt)))

    # ---- Missing par colonne ----------------------------------------------
    miss <- vapply(dt, function(x) mean(is.na(x)) * 100, numeric(1))
    miss_dt <- data.table::data.table(
      variable   = names(miss),
      pct_missing = round(miss, 1)
    )[order(-pct_missing)]
    high_miss <- miss_dt[pct_missing > 0]

    if (nrow(high_miss)) {
      cat(sprintf("  Données manquantes (top %d) :\n",
                  min(top_missing, nrow(high_miss))))
      to_show <- utils::head(high_miss, top_missing)
      for (i in seq_len(nrow(to_show))) {
        cat(sprintf("    %-40s %5.1f %%\n",
                    to_show$variable[i], to_show$pct_missing[i]))
      }
    } else {
      cat("  Données manquantes : aucune\n")
    }

    # ---- Doublons record_id -----------------------------------------------
    dups_msg <- "n/a"
    dups <- character()
    if ("record_id" %in% names(dt)) {
      ids <- as.character(dt$record_id)
      tab <- table(ids)
      dups <- names(tab[tab > 1])
      if (length(dups)) {
        dups_msg <- sprintf("%d record_id en doublon (ex: %s)",
                            length(dups),
                            paste(utils::head(dups, 3), collapse = ", "))
      } else {
        dups_msg <- "aucun"
      }
    }
    cat(sprintf("  Doublons record_id  : %s\n", dups_msg))

    # ---- Variables constantes ---------------------------------------------
    constants <- names(Filter(function(x) {
      vals <- unique(x[!is.na(x)])
      length(vals) <= 1L
    }, dt))
    constants <- setdiff(constants, c("record_id", "redcap_event_name",
                                      "redcap_repeat_instrument"))
    if (length(constants)) {
      cat(sprintf("  Variables constantes : %d  (%s)\n",
                  length(constants),
                  paste(utils::head(constants, 5), collapse = ", ")))
    } else {
      cat("  Variables constantes : aucune\n")
    }

    out[[form_name]] <- list(
      missing   = miss_dt,
      dups      = dups,
      constants = constants
    )
  }

  cat("\n", rule, "\n\n", sep = "")
  invisible(out)
}
