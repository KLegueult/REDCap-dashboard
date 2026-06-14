# R/setup.R
# ============================================================================
# Initialisation du projet : sourcing récursif de R/ + CONFIG global
# ----------------------------------------------------------------------------
# Les packages ne sont PAS gérés ici : `renv::restore()` est la source de
# vérité (lancée manuellement après un clone ou un sync).
# ============================================================================

#' Charger config/config.yml dans CONFIG (.GlobalEnv)
#'
#' Le titre du projet REDCap n'est plus défini ici : il est récupéré via
#' l'API à `import_redcap_project()` (`project$project_info$project$project_title`).
#' L'URL et le token REDCap sont lus dans `.Renviron` (`REDCAP_URL`,
#' `REDCAP_TOKEN`).
#'
#' @param config_path Chemin vers le fichier YAML
#' @param verbose Afficher un message de confirmation
#' @return La configuration (invisible)
#' @export
setup_project <- function(config_path = "config/config.yml", verbose = TRUE) {

  if (!file.exists(config_path)) {
    .rc_abort("Configuration introuvable: ", config_path)
  }
  if (!.rc_is_installed("yaml")) {
    .rc_abort("Package 'yaml' requis. Lancez `renv::restore()`.")
  }

  config <- yaml::read_yaml(config_path)

  # Options R basiques
  options(
    stringsAsFactors       = FALSE,
    dplyr.summarise.inform = FALSE,
    knitr.kable.NA         = ""
  )

  # Seed reproductible si défini
  seed <- config$default$random_seed %||% config$random_seed
  if (!is.null(seed)) set.seed(seed)

  # Logging (no-op si .setup_logging absent)
  if (exists(".setup_logging", mode = "function")) {
    .setup_logging(cfg = config)
  }

  .GlobalEnv$CONFIG <- config

  # Répertoires de sortie communs utilisés par les qmd (ggsave, fwrite, etc.).
  # Idempotent : aucun bruit si déjà présents.
  for (d in c("outputs/figures", "outputs/tables")) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }

  if (isTRUE(verbose)) {
    message("CONFIG chargée (titre projet récupéré via l'API à l'import)")
  }

  invisible(config)
}


#' Bootstrap du projet : source récursivement R/ puis charge CONFIG
#'
#' Source tous les `*.R` sous `R/` (y compris sous-dossiers `core/`,
#' `redcap/`, `dm/`, `stats/`, `viz/`, `tables/`), en s'excluant lui-même
#' (évite la récursion infinie). Puis appelle `setup_project()`.
#'
#' @param verbose Afficher les messages
#' @return Vecteur des fichiers sourcés (invisible)
#' @export
bootstrap <- function(verbose = TRUE) {

  r_files <- sort(list.files(
    "R", pattern = "\\.R$", full.names = TRUE, recursive = TRUE
  ))
  # Exclure le fichier courant (ce qui définit `bootstrap()` lui-même)
  r_files <- r_files[basename(r_files) != "setup.R"]

  for (f in r_files) {
    source(f, local = FALSE, encoding = "UTF-8")
  }

  if (isTRUE(verbose)) {
    message(sprintf("%d modules R sourcés", length(r_files)))
  }

  setup_project(verbose = verbose)

  invisible(r_files)
}


