# R/01_logging.R
# ============================================================================
# Système de logging unifié
# ============================================================================

#' Niveaux de log disponibles
#' @keywords internal
.RC_LOG_LEVELS <- c("DEBUG" = 1L, "INFO" = 2L, "WARN" = 3L, "ERROR" = 4L, "NONE" = 99L)

#' Niveau de log courant (modifiable via options)
#' @keywords internal
.rc_log_level <- function() {
  lvl <- getOption("redcap.log_level", "INFO")
  .RC_LOG_LEVELS[[toupper(lvl)]] %||% 2L
}

#' Afficher un message formaté avec icône
#' @keywords internal
.msg <- function(text, type = "info") {

  icons <- list(
    # Statuts généraux
    ok        = "\u2705",        # ✅ succès
    info      = "\u2139\uFE0F",  # ℹ️ information
    warn      = "\u26A0\uFE0F",  # ⚠️ avertissement
    error     = "\u274C",        # ❌ erreur
    debug     = "\U0001F50D",    # 🔍 debug
    trace     = "\U0001F9F5",    # 🧵 trace / suivi fin

    # Étapes / workflow
    start     = "\U0001F680",    # 🚀 démarrage
    end       = "\U0001F3C1",    # 🏁 fin
    step      = "\U0001F9ED",    # 🧭 étape
    progress  = "\u23F3",        # ⏳ en cours
    wait      = "\u23F1\uFE0F",  # ⏱️ attente
    retry     = "\U0001F504",    # 🔄 nouvelle tentative

    # Data / I/O
    file      = "\U0001F4C2",    # 📂 dossier/fichier
    read      = "\U0001F4E5",    # 📥 lecture
    write     = "\U0001F4E4",    # 📤 écriture
    save      = "\U0001F4BE",    # 💾 sauvegarde
    cache     = "\U0001F9E0",    # 🧠 cache
    db        = "\U0001F5C3\uFE0F", # 🗃️ base de données
    net       = "\U0001F310",    # 🌐 réseau

    # Contenu / mesures
    data      = "\U0001F4CA",    # 📊 données
    stats     = "\U0001F4C8",    # 📈 stats
    chart     = "\U0001F4C9",    # 📉 graphique
    report    = "\U0001F4DD",    # 📝 rapport

    # Qualité / sécurité
    check     = "\u2705",        # ✅ contrôle (alias "ok" possible)
    validate  = "\U0001F9EA",    # 🧪 validation
    lock      = "\U0001F512",    # 🔒 sécurité / verrou
    key       = "\U0001F511",    # 🔑 token/clé
    config    = "\u2699\uFE0F",  # ⚙️ configuration

    # Intégrations spécifiques (REDCap/ETL)
    api       = "\U0001F4E1",    # 📡 API
    import    = "\U0001F4E6",    # 📦 import
    export    = "\U0001F4E4",    # 📤 export (réutilise write)
    transform = "\U0001F500",    # 🔀 transformation
    merge     = "\U0001F9F7",    # 🧷 fusion/jointure (approx)
    map       = "\U0001F5FA\uFE0F" # 🗺️ mapping (OMOP, codes)
  )

  # Alias (vous pouvez en ajouter selon vos habitudes)
  aliases <- list(
    success = "ok",
    warning = "warn",
    danger  = "error",
    loading = "progress",
    done    = "end",
    io_read = "read",
    io_write = "write"
  )

  type <- tolower(as.character(type))
  if (!is.null(aliases[[type]])) type <- aliases[[type]]

  icon <- icons[[type]]
  if (is.null(icon)) icon <- "\u2022"  # • fallback

  message(paste(icon, text))
}

#' Logger structuré
#'
#' @param msg Message à logger
#' @param level Niveau: DEBUG, INFO, WARN, ERROR
#' @param ... Arguments additionnels pour sprintf
#' @keywords internal
.rc_log <- function(msg, level = "INFO", ...) {
  lvl_num <- .RC_LOG_LEVELS[[toupper(level)]] %||% 2L
  if (lvl_num < .rc_log_level()) return(invisible(NULL))

  # Formater le message si arguments supplémentaires
  if (length(list(...)) > 0) {
    msg <- sprintf(msg, ...)
  }

  # Préfixe avec timestamp
  prefix <- sprintf("[%s] [%s]", format(Sys.time(), "%H:%M:%S"), toupper(level))

  # Couleur si terminal interactif (optionnel)
  col <- switch(toupper(level),
                ERROR = "\033[31m",  # rouge
                WARN  = "\033[33m",  # jaune
                INFO  = "\033[36m",  # cyan
                DEBUG = "\033[90m",  # gris
                "")
  reset <- if (nzchar(col)) "\033[0m" else ""

  message(col, prefix, " ", msg, reset)
  invisible(NULL)
}

#' Raccourcis pour les différents niveaux de log
#' @keywords internal
.rc_debug <- function(msg, ...) .rc_log(msg, "DEBUG", ...)
.rc_info  <- function(msg, ...) .rc_log(msg, "INFO", ...)
.rc_warn  <- function(msg, ...) .rc_log(msg, "WARN", ...)
.rc_error <- function(msg, ...) .rc_log(msg, "ERROR", ...)

#' Configurer le système de logging
#' @keywords internal
.setup_logging <- function(cfg) {
  if (!.rc_is_installed("logger")) {
    .msg("Package 'logger' non installe - logging basique active", "warn")
    return(invisible(NULL))
  }

  log_level <- cfg$logging$level %||% "INFO"
  log_file  <- cfg$logging$file  %||% "logs/pipeline.log"

  log_dir <- dirname(log_file)
  if (!dir.exists(log_dir)) {
    dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  }

  logger::log_threshold(log_level)

  if (isTRUE(cfg$logging$console)) {
    tryCatch({
      logger::log_appender(logger::appender_tee(log_file))
    }, error = function(e) {
      .msg(paste("Impossible de configurer le log fichier:", e$message), "warn")
    })
  }

  invisible(NULL)
}
