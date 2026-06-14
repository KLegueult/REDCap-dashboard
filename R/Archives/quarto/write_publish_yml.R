write_publish_yml <- function(
    file = "_publish.yml",
    id = Sys.getenv("QUARTO_PUB_ID"),
    url = Sys.getenv("QUARTO_PUB_URL")
) {
  if (!nzchar(id)) {
    stop("Variable d'environnement QUARTO_PUB_ID manquante.", call. = FALSE)
  }

  if (!nzchar(url)) {
    stop("Variable d'environnement QUARTO_PUB_URL manquante.", call. = FALSE)
  }

  publish_yml <- sprintf(
    '- source: project
  quarto-pub:
    - id: "%s"
      url: "%s"
',
    id,
    url
  )

  writeLines(publish_yml, file, useBytes = TRUE)

  invisible(file)
}
