# R/23_redcap_normalize.R
# ============================================================================
# Normalisation des données REDCap exportées
# ============================================================================

#' Normaliser un export REDCap (records) de manière prudente
#'
#' Objectif: nettoyage stable (trim, encodage, NA), sans règles métier.
#' Cette fonction ne modifie pas les types, seulement le formatage des chaînes.
#'
#' @param records data.frame des records exportés
#' @param metadata_typed data.frame optionnel issu de infer_types_from_metadata()
#' @param na_strings Chaînes à convertir en NA
#' @param trim_chars Si TRUE, applique trim sur les champs character
#' @param empty_to_na_scope "all" ou "typed_only"
#'   - "typed_only": ne convertit en NA que les variables non "free_text"
#'   - "all": convertit toutes les chaînes vides
#' @param fix_encoding Si TRUE, tente de corriger les problèmes d'encodage UTF-8
#' @return data.frame normalisé
#' @export
normalize_records <- function(records,
                              metadata_typed = NULL,
                              na_strings = c("", "NA"),
                              trim_chars = TRUE,
                              empty_to_na_scope = c("typed_only", "all"),
                              fix_encoding = FALSE) {

  empty_to_na_scope <- match.arg(empty_to_na_scope)

  if (!is.data.frame(records)) {
    .rc_abort("records doit être un data.frame.")
  }

  df <- .rc_as_df(records)
  n_rows <- nrow(df)
  n_cols <- ncol(df)

  .rc_info("Normalisation: %d lignes x %d colonnes", n_rows, n_cols)

  # 1) Correction encodage (optionnel)
  if (isTRUE(fix_encoding)) {
    chr_cols <- names(df)[vapply(df, is.character, logical(1))]
    for (nm in chr_cols) {
      df[[nm]] <- .rc_fix_encoding(df[[nm]])
    }
    .rc_debug("Encodage vérifié pour %d colonnes", length(chr_cols))
  }

  # 2) Trim des champs texte
  if (isTRUE(trim_chars)) {
    chr_cols <- names(df)[vapply(df, is.character, logical(1))]
    for (nm in chr_cols) {
      df[[nm]] <- trimws(df[[nm]])
    }
    .rc_debug("Trim appliqué sur %d colonnes", length(chr_cols))
  }

  # 3) Déterminer les colonnes cibles pour conversion NA
  target_cols <- names(df)

  if (identical(empty_to_na_scope, "typed_only") && is.data.frame(metadata_typed)) {
    # Exclure les champs "free_text" de la conversion NA
    if ("field_name" %in% names(metadata_typed) && "field_role" %in% names(metadata_typed)) {
      free_text_fields <- metadata_typed$field_name[
        metadata_typed$field_role %in% "free_text"
      ]
      n_excluded <- length(intersect(target_cols, free_text_fields))
      target_cols <- setdiff(target_cols, free_text_fields)

      if (n_excluded > 0) {
        .rc_debug("Champs free_text exclus de la conversion NA: %d", n_excluded)
      }
    }
  }

  # 4) Convertir na_strings -> NA dans les colonnes character ciblées
  chr_target_cols <- intersect(
    target_cols,
    names(df)[vapply(df, is.character, logical(1))]
  )

  if (length(chr_target_cols) > 0) {
    n_converted <- 0L
    for (nm in chr_target_cols) {
      x <- df[[nm]]
      mask <- x %in% na_strings
      n_converted <- n_converted + sum(mask, na.rm = TRUE)
      x[mask] <- NA_character_
      df[[nm]] <- x
    }

    if (n_converted > 0) {
      .rc_debug("Valeurs converties en NA: %d", n_converted)
    }
  }

  .rc_info("Normalisation terminée")
  df
}

#' Corriger les problèmes d'encodage UTF-8
#' @keywords internal
.rc_fix_encoding <- function(x) {
  if (!is.character(x)) return(x)

  # Détecter et corriger les problèmes d'encodage courants
  Encoding(x) <- "UTF-8"

  # Remplacer les caractères invalides
  x <- iconv(x, from = "UTF-8", to = "UTF-8", sub = "")

  x
}

