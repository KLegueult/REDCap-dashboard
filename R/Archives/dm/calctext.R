# =============================================================================
# R/44_dm_labels.R — Conversion CALCTEXT en facteurs
# =============================================================================
#
# EXPORTE   : dm_apply_calctext_factors
# DÉPEND DE : data.table
#
# Appelée depuis `import_redcap_project()` après le typage et la pose des
# labels, pour convertir les champs `text @CALCTEXT(if(...))` en facteurs.
# =============================================================================


#' Convertir les champs `text` annotés `@CALCTEXT` en facteurs
#'
#' Les champs `text` REDCap dont l'annotation contient `@CALCTEXT` produisent
#' du texte calculé à partir d'expressions conditionnelles : leurs valeurs
#' forment un ensemble fini, ce qui revient à une variable catégorielle.
#' Cette fonction les convertit en `factor` (modalités déduites des valeurs
#' observées) dans tous les formulaires où elles apparaissent. Les dates
#' calculées (`@CALCTEXT(datediff(...))`) sont exclues : elles sont typées
#' `Date` en amont par `infer_types_from_metadata()`.
#'
#' @param records Liste de `data.table`.
#' @param metadata `data.table` REDCap (`field_name`, `field_type`,
#'   `field_annotation`).
#' @return `records` avec les champs CALCTEXT convertis en `factor`.
#' @export
dm_apply_calctext_factors <- function(records, metadata) {
  required <- c("field_name", "field_type", "field_annotation")
  if (!all(required %in% names(metadata))) return(records)

  ann <- ifelse(is.na(metadata$field_annotation), "", metadata$field_annotation)
  is_calctext  <- metadata$field_type %in% "text" &
    grepl("@CALCTEXT\\s*\\(", ann, ignore.case = TRUE)

  # Dates calculées : exclues (typées `Date` en amont via la metadata)
  is_calc_date <- is_calctext &
    grepl("datediff", ann, ignore.case = TRUE) &
    grepl("\\bdate\\b", metadata$field_name, ignore.case = TRUE)

  cat_vars <- metadata$field_name[is_calctext & !is_calc_date]
  if (!length(cat_vars)) return(records)

  applied <- character(0)
  for (f in names(records)) {
    dt <- records[[f]]
    for (v in intersect(cat_vars, names(dt))) {
      x <- dt[[v]]
      if (is.factor(x)) next
      lbl   <- attr(x, "label")
      x_chr <- trimws(as.character(x))
      x_chr[x_chr == ""] <- NA_character_
      lvls  <- sort(unique(x_chr[!is.na(x_chr)]))
      new_x <- factor(x_chr, levels = lvls)
      if (!is.null(lbl)) attr(new_x, "label") <- lbl
      data.table::set(dt, j = v, value = new_x)
      applied <- c(applied, v)
    }
  }

  if (length(applied) > 0) {
    message(sprintf(
      "[dm] Champs @CALCTEXT convertis en factor (%d) : %s",
      length(unique(applied)),
      paste(unique(applied), collapse = ", ")
    ))
  }

  records
}
