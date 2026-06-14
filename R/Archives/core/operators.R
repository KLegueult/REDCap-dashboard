# =============================================================================
# R/00_operators.R — Opérateurs et prédicats utilitaires
# =============================================================================
#
# EXPORTE   : (aucun — tous internes)
# INTERNE   : %||%, .is_installed, .not_empty
# DÉPEND DE : (rien — fichier feuille de l'arbre de dépendances)
# =============================================================================


#' Opérateur null-coalescing
#'
#' Retourne `y` si `x` est `NULL`, sinon `x`. Pratique pour fournir des
#' valeurs par défaut aux champs de configuration YAML qui peuvent être absents.
#'
#' @param x Valeur à tester.
#' @param y Valeur de repli si `x` est `NULL`.
#' @noRd
`%||%` <- function(x, y) if (is.null(x)) y else x


#' Vérifier qu'un package est installé
#'
#' @param pkg Nom du package.
#' @return `TRUE` si le namespace peut être chargé, `FALSE` sinon.
#' @keywords internal
.is_installed <- function(pkg) {
  requireNamespace(pkg, quietly = TRUE)
}


#' Vérifier qu'une chaîne est non-vide (longueur 1, non-`NA`, non-`""`)
#'
#' @param x Objet à tester.
#' @return `TRUE` si `x` est une chaîne non-vide, `FALSE` sinon.
#' @keywords internal
.not_empty <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}
