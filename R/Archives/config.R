# =============================================================================
# R/03_config.R — Chargement de la configuration YAML (projet + analyse)
# =============================================================================
#
# Deux niveaux de configuration :
#
#   1. `config/config.yml`            — identité projet + infra partagée
#   2. `config/analyses/<nom>.yml`    — paramètres d'une analyse donnée
#
# L'API publique (`load_config()`) retourne une liste fusionnée contenant le
# projet + l'analyse active. Sélection de l'analyse :
#   - argument `analysis` explicite
#   - variable d'environnement `ANALYSIS`
#   - défaut `project$default_analysis` du YAML projet
#
# EXPORTE   : load_config, list_analyses
# INTERNE   : .load_project_config, .load_analysis_config,
#             .derive_token_env, .ensure_analysis_paths
# DÉPEND DE : R/00_operators.R (%||%), R/02_errors.R (.rc_abort), config, yaml
# =============================================================================


# ---- API publique ----------------------------------------------------------

#' Charger la configuration projet + analyse active
#'
#' Lit `config/config.yml` (identité projet + infra) puis fusionne l'analyse
#' sélectionnée depuis `config/analyses/<nom>.yml`. Les champs dérivables
#' (token env, chemins de sortie) sont remplis automatiquement si absents.
#'
#' @param analysis Nom de l'analyse (basename du fichier dans
#'   `config/analyses/`, sans `.yml`). Défaut : `Sys.getenv("ANALYSIS")`
#'   puis `project$default_analysis`.
#' @param profile Profil d'environnement (`default`, `dev`, `prod`). Défaut :
#'   `R_CONFIG_ACTIVE`.
#' @param project_path Chemin du YAML projet.
#' @param analyses_dir Répertoire des YAML d'analyses.
#' @return Liste `project`, `paths`, `packages`, `analysis` (+ toute clé
#'   supplémentaire du YAML d'analyse à la racine : `stats`, `missing`,
#'   `outliers`, `criteres`, `outputs`, `date_range`, ...).
#' @export
load_config <- function(analysis     = NULL,
                        profile      = Sys.getenv("R_CONFIG_ACTIVE", "default"),
                        project_path = "config/config.yml",
                        analyses_dir = "config/analyses") {

  proj <- .load_project_config(path = project_path, profile = profile)

  # ---- Sélection de l'analyse active
  if (is.null(analysis) || !nzchar(analysis)) {
    analysis <- Sys.getenv("ANALYSIS", "")
    if (!nzchar(analysis)) analysis <- proj$default_analysis %||% NA_character_
  }
  if (is.na(analysis) || !nzchar(analysis)) {
    .rc_abort("Aucune analyse active (argument `analysis`, env `ANALYSIS`, ",
           "ou `default_analysis` dans config.yml).")
  }

  ana <- .load_analysis_config(analysis, dir = analyses_dir)

  # ---- Dérivations auto
  proj$project$token_env <- proj$project$token_env %||%
    .derive_token_env(proj$project$name)

  ana <- .ensure_analysis_paths(ana, proj = proj)

  # ---- Fusion
  c(proj, list(analysis = ana))
}


#' Lister les analyses disponibles
#' @param analyses_dir Répertoire des YAML d'analyses.
#' @return Data frame `name`, `label`, `path`.
#' @export
list_analyses <- function(analyses_dir = "config/analyses") {
  if (!dir.exists(analyses_dir)) return(data.frame(
    name = character(), label = character(), path = character()
  ))
  files <- list.files(analyses_dir, pattern = "\\.ya?ml$", full.names = TRUE)
  if (length(files) == 0) return(data.frame(
    name = character(), label = character(), path = character()
  ))
  rows <- lapply(files, function(f) {
    y <- tryCatch(yaml::read_yaml(f), error = function(e) list())
    data.frame(
      name  = y$name  %||% tools::file_path_sans_ext(basename(f)),
      label = y$label %||% NA_character_,
      path  = f,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}


# ---- Helpers internes ------------------------------------------------------

#' @keywords internal
.load_project_config <- function(path = "config/config.yml",
                                 profile = Sys.getenv("R_CONFIG_ACTIVE", "default")) {
  if (!file.exists(path)) .rc_abort("Configuration projet introuvable: ", path)
  raw <- yaml::read_yaml(path)

  # Applique le profil (default/dev/prod) : le profil fournit les overrides
  # pour `cache_hours`, `log_level`, `paths`, etc. Les clés racines non
  # profilées (project, default_analysis, packages) sont conservées telles
  # quelles.
  base_profile <- raw$default %||% list()
  env_profile  <- if (!identical(profile, "default")) raw[[profile]] %||% list() else list()
  merged_prof  <- utils::modifyList(base_profile, env_profile)

  keep <- setdiff(names(raw), c("default", "dev", "prod"))
  out  <- raw[keep]
  # Les clés du profil viennent compléter la racine sans la masquer
  for (k in names(merged_prof)) {
    if (is.null(out[[k]])) out[[k]] <- merged_prof[[k]]
  }
  out
}

#' @keywords internal
.load_analysis_config <- function(name, dir = "config/analyses") {
  if (!dir.exists(dir)) .rc_abort("Répertoire d'analyses introuvable: ", dir)
  candidates <- file.path(dir, paste0(name, c(".yml", ".yaml")))
  hit <- candidates[file.exists(candidates)]
  if (length(hit) == 0) {
    available <- tools::file_path_sans_ext(
      list.files(dir, pattern = "\\.ya?ml$")
    )
    .rc_abort(sprintf("Analyse '%s' introuvable dans %s. Disponibles : %s",
                   name, dir, paste(available, collapse = ", ")))
  }
  y <- yaml::read_yaml(hit[1])
  y$name <- y$name %||% name
  y
}

#' Dérive `REDCAP_TOKEN_<PROJECT>` à partir du nom de projet
#' @keywords internal
.derive_token_env <- function(project_name) {
  if (is.null(project_name) || !nzchar(project_name)) {
    .rc_abort("project$name est requis dans config.yml.")
  }
  paste0("REDCAP_TOKEN_", toupper(project_name))
}

#' Complète les chemins manquants de l'analyse à partir des defaults projet
#' @keywords internal
.ensure_analysis_paths <- function(ana, proj) {
  out_root <- proj$paths$outputs %||% "outputs"
  ana$outputs <- ana$outputs %||% list()
  ana$outputs$dir <- ana$outputs$dir %||%
    file.path(out_root, ana$name)
  ana$outputs$flowchart_pdf <- ana$outputs$flowchart_pdf %||%
    file.path(ana$outputs$dir, "flowchart.pdf")
  ana$outputs$report_dir <- ana$outputs$report_dir %||%
    file.path(ana$outputs$dir, "report")
  ana
}
