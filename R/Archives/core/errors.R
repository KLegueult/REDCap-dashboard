# R/02_errors.R
# ============================================================================
# Gestion des erreurs
# ============================================================================

#' Arrêter avec un message d'erreur clair (sans call stack)
#' @keywords internal
.rc_abort <- function(...) {
  args <- list(...)

  # Si premier arg contient des %, c'est un format string
  if (length(args) > 1 && is.character(args[[1]]) && grepl("%", args[[1]], fixed = TRUE)) {
    msg <- do.call(sprintf, args)
  } else {
    msg <- paste0(...)
  }

  .rc_error(msg)
  stop(msg, call. = FALSE)
}

#' Exécuter avec capture d'erreur
#' @keywords internal
.rc_try <- function(expr, on_error = NULL, msg_prefix = "") {
  tryCatch(
    expr,
    error = function(e) {
      err_msg <- conditionMessage(e)
      if (nzchar(msg_prefix)) {
        .rc_warn("%s: %s", msg_prefix, err_msg)
      }
      if (is.function(on_error)) on_error(e) else on_error
    }
  )
}
