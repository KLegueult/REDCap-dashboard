# =============================================================================
# R/globals.R — Déclaration des variables "globales" apparentes
# =============================================================================
#
# Les expressions `data.table` non-standard (`dt[, col := ...]`) et la
# tidy-evaluation (`ggplot2` + `dplyr`) font que `R CMD check` ne voit pas
# la provenance de certaines variables. `utils::globalVariables()` les
# déclare pour éviter des NOTE "no visible binding for global variable".
# =============================================================================

utils::globalVariables(c(
  # ---- Colonnes techniques posées par import_dt()
  "dt_name",
  "dt_timestamp",
  "row_id",
  "updated",
  ".id_key",
  "i.latest_dt_name",
  "latest_ts",
  "latest_dt_name",

  # ---- data.table NSE (sélection par variable externe)
  "..keep",

  # ---- REDCap (metadata/records NSE)
  "redcap_repeat_instrument",
  "redcap_repeat_instance",
  "field_name",
  "field_type",
  "field_type_r",
  "field_type_redcap",
  "field_role",
  "field_label",
  "validation_type",
  "choice_code",
  "choice_label",

  # ---- SAMPL / stats
  "estimate",
  "ci_low",
  "ci_high",
  "p_value",
  "SAMPL",
  "CI_low",
  "CI_high",

  # ---- Visualisations (ggplot2 / dplyr tidyeval)
  "mean_y",
  "se_y",
  "Correlation",
  "Var1",
  "Var2",
  "variable",
  "pct_missing",
  "n_missing",
  "n_total",
  "above_threshold",
  "name"
))
