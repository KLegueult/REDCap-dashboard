# =============================================================================
# R/43_dm_filter.R — Filtrage des formulaires sur les IDs du flowchart
# =============================================================================
#
# EXPORTE   : dm_filter_ids
# DÉPEND DE : (aucun)
#
# Étape générique : applique la sélection de sujets (issue du flowchart CONSORT)
# à tous les formulaires qui contiennent une colonne `record_id`.
# =============================================================================


#' Restreindre chaque formulaire aux `record_id` sélectionnés
#'
#' @param records Liste nommée de `data.table` (typiquement `project$data`).
#' @param ids Vecteur de `record_id` à conserver. Si `NULL`, retourne `records`.
#' @return Liste de `data.table` filtrés.
#' @export
dm_filter_ids <- function(records, ids = NULL) {
  if (is.null(ids)) return(records)
  ids <- as.character(ids)
  lapply(records, function(x) {
    if ("record_id" %in% names(x)) x[as.character(record_id) %in% ids] else x
  })
}
