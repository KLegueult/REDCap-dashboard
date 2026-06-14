store_redcap_token <- function(token_key_name, token, service = "redcap-dashboard") {
  stopifnot(nzchar(token_key_name), nzchar(token))
  keyring::key_set_with_value(service = service, username = token_key_name, password = token)
  invisible(TRUE)
}

get_redcap_token <- function(token_key_name, service = "redcap-dashboard") {
  stopifnot(nzchar(token_key_name))
  keyring::key_get(service = service, username = token_key_name)
}

