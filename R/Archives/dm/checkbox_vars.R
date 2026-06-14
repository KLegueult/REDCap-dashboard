# =============================================================================
# R/dm/checkbox_vars.R — Helpers pour variables checkbox REDCap
# =============================================================================

# Étendre les variables REDCap listées par leur nom parent.
#
# REDCap exporte les checkboxes sous forme de colonnes `parent___code`.
# Les formulaires/events répétés sont également pivotés en wide par
# `prepare_analysis_dataset()` avec des suffixes sentinelles (`_i<N>`,
# `_ev_<event>`, `_ev_<event>_i<N>`). Cette aide permet aux fichiers de
# configuration de déclarer simplement `parent` : si la colonne exacte est
# absente mais que des enfants existent, ils sont tous injectés dans l'ordre
# du dataset.
.redcap_expand_checkbox_vars <- function(vars, data_names) {
  vars <- unique(as.character(vars %||% character()))
  vars <- vars[nzchar(vars)]
  data_names <- as.character(data_names %||% character())

  if (!length(vars) || !length(data_names)) {
    return(vars)
  }

  out <- character()

  for (v in vars) {
    if (v %in% data_names) {
      out <- c(out, v)
      next
    }

    checkbox_children <- data_names[startsWith(data_names, paste0(v, "___"))]
    repeated_children <- data_names[.redcap_is_repeated_child(data_names, v)]
    children <- unique(c(checkbox_children, repeated_children))

    if (length(children)) {
      out <- c(out, children)
    } else {
      out <- c(out, v)
    }
  }

  unique(out)
}


# Détecter les colonnes wide issues d'un formulaire/event répété pour une
# variable YAML donnée. Les sentinelles `_ev_` et `_i<N>` évitent de confondre
# une variable dérivée (`poids_max`) avec les instances de `poids`.
.redcap_is_repeated_child <- function(data_names, var) {
  if (!length(data_names) || !length(var) || is.na(var) || !nzchar(var)) {
    return(rep(FALSE, length(data_names)))
  }

  var_rx <- .redcap_regex_escape(var)
  grepl(
    paste0("^", var_rx, "(_i[0-9]+|_ev_.+)$"),
    data_names,
    perl = TRUE
  )
}


.redcap_regex_escape <- function(x) {
  paste0("\\Q", gsub("\\E", "\\\\E\\\\\\\\E\\\\Q", x, fixed = TRUE), "\\E")
}
