# R/00_utils.R
# ============================================================================
# Utilitaires génériques - Fonctions de base sans dépendance métier
# ============================================================================

# ---- Opérateur null-coalescing ----

#' Opérateur null-coalescing (si x est NULL, retourne y)
#' @keywords internal
`%||%` <- function(x, y) if (is.null(x)) y else x

# ---- Vérifications ----

#' Vérifier si un package est installé
#' @keywords internal
.rc_is_installed <- function(pkg) {
  requireNamespace(pkg, quietly = TRUE)
}

#' Vérifier qu'une chaîne est non-vide
#' @keywords internal
.rc_not_empty <- function(x) {
  is.character(x) && length(x) == 1L && nzchar(x)
}

#' Vérifier plusieurs arguments requis
#' @keywords internal
.rc_check_args <- function(...) {
  args <- list(...)
  for (nm in names(args)) {
    val <- args[[nm]]
    if (is.null(val) || (is.character(val) && !nzchar(val))) {
      .rc_abort("Argument requis manquant ou vide: ", nm)
    }
  }
  invisible(TRUE)
}

# ---- Utilitaires de conversion ----

#' Convertir en data.frame standard (évite problèmes data.table/tibble)
#' @keywords internal
.rc_as_df <- function(x) {
  if (!is.data.frame(x)) {
    .rc_abort("L'objet fourni n'est pas un data.frame.")
  }
  as.data.frame(x, stringsAsFactors = FALSE)
}

#' Nettoyer une chaîne (trim + gestion NA)
#' @keywords internal
.rc_clean_string <- function(x) {
  x <- trimws(as.character(x))
  x[x == "" | x == "NA"] <- NA_character_
  x
}

#' Convertir en Title Case simple
#' @keywords internal
.title_case_simple <- function(x) {
  x <- trimws(as.character(x))
  if (!nzchar(x)) return(x)
  words <- strsplit(tolower(x), "\\s+")[[1]]
  words <- paste0(toupper(substring(words, 1, 1)), substring(words, 2))
  paste(words, collapse = " ")
}

#' Formater un âge en jours vers une forme lisible
#' @keywords internal
.age_human <- function(delta_days) {
  if (is.na(delta_days)) return(NA_character_)
  if (delta_days < 30) return(paste0(delta_days, " jours"))
  if (delta_days < 365) return(paste0(round(delta_days / 30.44, 1), " mois"))
  paste0(round(delta_days / 365.25, 1), " ans")
}

#' Convertir en POSIXct UTC de manière sécurisée
#' @keywords internal
.safe_posix_utc <- function(x) {
  x <- trimws(as.character(x))
  if (!nzchar(x)) return(as.POSIXct(NA))
  as.POSIXct(x, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
}

#' Collecter les variables d'environnement avec un préfixe donné
#' @keywords internal
.collect_env_prefixed <- function(prefix) {
  env <- Sys.getenv()
  nms <- names(env)[startsWith(names(env), prefix)]
  vals <- env[nms]
  vals <- vals[nzchar(vals)]
  vals
}

# ---- Dépendances optionnelles ----

#' Vérifier et charger une dépendance
#' @keywords internal
.rc_require <- function(pkg, purpose = NULL) {
  if (!.rc_is_installed(pkg)) {
    msg <- sprintf("Package requis manquant: %s", pkg)
    if (!is.null(purpose)) {
      msg <- sprintf("%s (pour %s)", msg, purpose)
    }
    .rc_abort(msg)
  }
  invisible(TRUE)
}
