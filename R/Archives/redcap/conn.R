# R/20_redcap_config.R
# ============================================================================
# Configuration REDCap mono-projet (un seul token, une seule URL)
# ============================================================================

#' Connexion REDCap : token + api_url
#'
#' Mono-projet : token et URL lus dans `.Renviron`
#'   - `REDCAP_TOKEN` : token API du projet
#'   - `REDCAP_URL`   : URL de base de l'instance (ex: https://redcap.example.org/)
#'
#' Fallback historique : si `REDCAP_URL` est absent, on relit `CONFIG$redcap$url`.
#'
#' @return Liste avec `token`, `api_url`, `base_url`
#' @keywords internal
.redcap_conn <- function() {
  token <- Sys.getenv("REDCAP_TOKEN", unset = "")
  if (!nzchar(token)) {
    .rc_abort("REDCAP_TOKEN manquant. Définissez-le dans `.Renviron`.")
  }

  base_url <- Sys.getenv("REDCAP_URL", unset = "")
  if (!nzchar(base_url)) base_url <- CONFIG$redcap$url %||% ""
  if (!nzchar(base_url)) {
    .rc_abort("REDCAP_URL manquant. Définissez-le dans `.Renviron`.")
  }

  api_url <- paste0(sub("/?$", "/", base_url), "api/")

  list(token = token, api_url = api_url, base_url = base_url)
}
