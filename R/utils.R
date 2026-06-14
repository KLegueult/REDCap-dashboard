`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) return(y)
  if ((is.atomic(x) || is.list(x)) && all(is.na(x))) return(y)
  x
}

named_lookup <- function(x, key, default = NA_character_) {
  if (is.null(x) || length(x) == 0 || is.null(key) || length(key) == 0) return(default)
  key <- as.character(key[[1]])
  if (is.na(key) || !nzchar(key) || !key %in% names(x)) return(default)
  x[[key]] %||% default
}

make_redcap_token_key_name <- function(pid) {
  pid <- trimws(as.character(pid %||% ""))
  key <- gsub("[^A-Za-z0-9_-]+", "-", pid)
  key <- gsub("(^-+|-+$)", "", key)
  if (!nzchar(key)) key <- "sans-pid"
  paste0("redcap-pid-", key)
}

now_iso <- function() {
  format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

as_iso_date <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x) || identical(x, "")) {
    return(NA_character_)
  }
  as.character(as.Date(x))
}

truthy_int <- function(x) {
  if (is.logical(x)) return(as.integer(isTRUE(x)))
  as.integer(tolower(as.character(x)) %in% c("1", "true", "yes", "y", "oui", "vrai"))
}

require_columns <- function(data, columns) {
  missing <- setdiff(columns, names(data))
  if (length(missing) > 0) {
    stop("Colonnes manquantes: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}

stop_if_secret_value <- function(key, value = "") {
  key <- tolower(key %||% "")
  value <- value %||% ""
  key_allows_reference <- grepl("(key_name|service|reference|endpoint|url)", key)
  key_mentions_secret <- grepl("(token|password|secret|mot_de_passe|mot de passe)", key)
  value_looks_like_token <- grepl("^[A-Za-z0-9_-]{32,}$", value)

  if ((key_mentions_secret && !key_allows_reference) || value_looks_like_token) {
    stop("Secret détecté: utilisez le trousseau local au lieu du registre SQLite.", call. = FALSE)
  }

  invisible(TRUE)
}

label_from_named <- function(values, code) {
  vapply(as.character(code %||% ""), function(one_code) {
    if (one_code %in% names(values)) unname(values[[one_code]]) else one_code
  }, character(1))
}
