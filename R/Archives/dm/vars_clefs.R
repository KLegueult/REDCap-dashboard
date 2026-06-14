library(data.table)

varsClefs <- function(data, vars, id_col = "record_id",
                              digits_num = 2, digits_prop = 3) {

  # ---- Validation ---------------------------------------------------------

  dt <- as.data.table(data)

  # On accepte dans le YAML le nom parent d'une checkbox (`var`) ou
  # d'une variable issue d'un formulaire/event répété (`var`, pivotée en
  # `var_i1`, `var_ev_event`, etc.) et on l'étend ici avant validation,
  # pour que les targets `tbl_<cohorte>_varsClefs` fonctionnent également.
  vars <- .redcap_expand_checkbox_vars(vars, names(dt))

  vars_absentes <- setdiff(c(id_col, vars), names(dt))
  if (length(vars_absentes) > 0) {
    stop("Variables absentes : ", toString(vars_absentes))
  }

  n_total <- nrow(dt)

  # ---- 1. Résumé statistique ----------------------------------------------

  resume <- rbindlist(lapply(vars, function(v) {
    x   <- dt[[v]]
    lab <- attr(x, "label", exact = TRUE)

    label <- if (is.null(lab) || is.na(lab) || !nzchar(trimws(as.character(lab)))) {
      NA_character_
    } else {
      as.character(lab)
    }

    is_num <- is.numeric(x)
    is_log <- is.logical(x)

    list(
      variable  = v,
      label     = label,
      n_nonmiss = sum(!is.na(x)),
      n_miss    = sum(is.na(x)),
      mean      = if (is_num) round(mean(x,   na.rm = TRUE), digits_num)  else NA_real_,
      sd        = if (is_num) round(sd(x,     na.rm = TRUE), digits_num)  else NA_real_,
      median    = if (is_num) round(median(x, na.rm = TRUE), digits_num)  else NA_real_,
      iqr       = if (is_num) round(IQR(x,    na.rm = TRUE), digits_num)  else NA_real_,
      prop_true = if (is_log) round(mean(x,   na.rm = TRUE), digits_prop) else NA_real_
    )
  }))

  # ---- 2. Audit des manquantes par variable -------------------------------
  # Dérivé de `resume` pour éviter de recompter les NA.

  audit_manquantes <- resume[, .(variable, n_missing = n_miss)]
  audit_manquantes[, pct_missing := round(100 * n_missing / n_total, 1)]
  audit_manquantes[, strategie := fcase(
    pct_missing <  5,                                   "Analyse en cas complets acceptable",
    pct_missing >= 5  & pct_missing <= 20,              "Imputation multiple recommandée",
    pct_missing >  20,                                  "Imputation possible mais résultats fragiles"
  )]

  # ---- 3. Détail des manquantes par identifiant ---------------------------

  ids <- dt[[id_col]]
  missing_by_id <- rbindlist(lapply(vars, function(v) {
    idx <- which(is.na(dt[[v]]))
    if (length(idx) == 0) return(NULL)
    data.table(.id = ids[idx], variable = v)
  }))

  if (nrow(missing_by_id) > 0) {
    setnames(missing_by_id, ".id", id_col)
    setorderv(missing_by_id, c(id_col, "variable"))
  }

  # ---- Sortie -------------------------------------------------------------

  list(
    n_total          = n_total,
    resume           = resume,
    audit_manquantes = audit_manquantes,
    missing_by_id    = missing_by_id
  )
}
