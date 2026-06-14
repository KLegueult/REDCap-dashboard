# R/24_redcap_types.R
# ============================================================================
# Typage et labellisation des données REDCap
# ============================================================================

# ---- Parsing des choices ----

#' Parser select_choices_or_calculations en table code/label
#'
#' Robuste aux virgules dans les labels.
#' Format REDCap attendu: "1, Oui | 2, Non | 3, Ne sait pas"
#'
#' @param choices_str Chaîne de choices REDCap
#' @return data.frame avec colonnes code et label
#' @keywords internal
.parse_choices <- function(choices_str) {
  s <- trimws(as.character(choices_str %||% ""))
  if (!nzchar(s)) {
    return(data.frame(code = character(), label = character(), stringsAsFactors = FALSE))
  }

  # Séparer par pipe
  parts <- strsplit(s, "\\s*\\|\\s*")[[1]]
  parts <- trimws(parts)
  parts <- parts[nzchar(parts)]

  if (length(parts) == 0) {
    return(data.frame(code = character(), label = character(), stringsAsFactors = FALSE))
  }

  # Extraire code (avant première virgule) et label (après)
  code <- sub(",.*$", "", parts)
  label <- sub("^[^,]*,\\s*", "", parts)

  data.frame(
    code  = trimws(code),
    label = trimws(label),
    stringsAsFactors = FALSE
  )
}

#' Construire le choices_map à partir de la metadata
#' @keywords internal
.build_choices_map <- function(metadata) {
  md <- .rc_as_df(metadata)

  ch_col <- "select_choices_or_calculations"
  choices_str <- if (ch_col %in% names(md)) {
    as.character(md[[ch_col]])
  } else {
    rep(NA_character_, nrow(md))
  }

  choices_map <- vector("list", length = nrow(md))
  names(choices_map) <- md$field_name

  for (i in seq_len(nrow(md))) {
    ft <- md$field_type_redcap[i] %||% md$field_type[i] %||% ""

    # Parser pour les types à modalités ou si choices présent
    if (ft %in% c("radio", "dropdown", "checkbox") ||
        (!is.na(choices_str[i]) && nzchar(trimws(choices_str[i])))) {
      choices_map[[md$field_name[i]]] <- .parse_choices(choices_str[i])
    }
  }

  choices_map
}

# ---- Inférence de types ----

#' Inférer un type R cible et un rôle à partir de la metadata REDCap
#'
#' Enrichit la metadata avec:
#' - field_type_redcap: type REDCap d'origine
#' - field_type_r: type R cible (numeric, integer, Date, POSIXct, factor, logical, character)
#' - field_role: "free_text" vs "coded"
#' - validation_type: type de validation REDCap
#'
#' L'attribut "choices_map" contient les tables code/label par champ.
#'
#' @param metadata_raw data.frame exporté via export_metadata_raw()
#' @return data.frame metadata_typed (avec attribut "choices_map")
#' @export
infer_types_from_metadata <- function(metadata_raw) {
  if (!is.data.frame(metadata_raw)) {
    .rc_abort("metadata_raw doit être un data.frame.")
  }

  md <- .rc_as_df(metadata_raw)

  if (!"field_name" %in% names(md)) {
    .rc_abort("metadata_raw doit contenir 'field_name'.")
  }
  if (!"field_type" %in% names(md)) {
    .rc_abort("metadata_raw doit contenir 'field_type'.")
  }

  n <- nrow(md)
  .rc_info("Inférence de types pour %d champs...", n)

  md$field_type_redcap <- as.character(md$field_type)

  # ---- Colonnes sources (nettoyage NA -> "") ----
  val_col <- "text_validation_type_or_show_slider_number"
  validation_raw <- if (val_col %in% names(md)) as.character(md[[val_col]]) else rep(NA_character_, n)
  validation_clean <- ifelse(is.na(validation_raw), "", trimws(validation_raw))

  ch_col <- "select_choices_or_calculations"
  choices_raw <- if (ch_col %in% names(md)) as.character(md[[ch_col]]) else rep(NA_character_, n)
  choices_clean <- ifelse(is.na(choices_raw), "", trimws(choices_raw))

  ann_col <- "field_annotation"
  ann_raw <- if (ann_col %in% names(md)) as.character(md[[ann_col]]) else rep(NA_character_, n)
  ann_clean <- ifelse(is.na(ann_raw), "", ann_raw)

  # IMPORTANT: stocker validation_type en NA si vide (sinon .coerce_date() tombe en fallback ISO)
  md$validation_type <- ifelse(nzchar(validation_clean), validation_clean, NA_character_)

  # ---- Bases ----
  is_text <- md$field_type_redcap %in% "text"

  # Rôle (free_text vs coded)
  has_validation <- nzchar(validation_clean)
  has_choices <- nzchar(choices_clean)
  md$field_role <- ifelse(is_text & !has_validation & !has_choices, "free_text", "coded")

  # Type R cible
  field_type_r <- rep("character", n)

  # ---- 1) Dates / datetimes (standard REDCap via validation) ----
  is_date_by_val <- is_text &
    !is.na(md$validation_type) &
    grepl("^date_", md$validation_type, ignore.case = TRUE) &
    !grepl("^datetime", md$validation_type, ignore.case = TRUE)

  is_dt_by_val <- is_text &
    !is.na(md$validation_type) &
    grepl("^datetime", md$validation_type, ignore.case = TRUE)

  # ---- 1bis) Dates probables sans validation (CALCTEXT / naming) ----
  name_contains_date <- grepl("\\bdate\\b", md$field_name, ignore.case = TRUE)

  calctext_present <- grepl("@CALCTEXT\\s*\\(", ann_clean, ignore.case = TRUE)
  has_datediff <- grepl("datediff", ann_clean, ignore.case = TRUE)

  looks_like_calctext_date <- is_text &
    is.na(md$validation_type) &
    name_contains_date &
    calctext_present &
    has_datediff

  is_date <- is_date_by_val | looks_like_calctext_date
  is_dt   <- is_dt_by_val

  field_type_r[is_date] <- "Date"
  field_type_r[is_dt]   <- "POSIXct"

  # ---- 2) Numeric / Integer (text + validation) ----
  is_int <- is_text & !is.na(md$validation_type) & grepl("integer", md$validation_type, ignore.case = TRUE)
  is_num <- is_text & !is.na(md$validation_type) & grepl("number|float|numeric", md$validation_type, ignore.case = TRUE)

  field_type_r[is_int] <- "integer"
  field_type_r[is_num] <- "numeric"

  # ---- 3) Champs calculés ----
  is_calc <- md$field_type_redcap %in% "calc"
  field_type_r[is_calc] <- "numeric"

  # ---- 4) Sliders ----
  is_slider <- md$field_type_redcap %in% "slider"
  field_type_r[is_slider] <- "integer"

  # ---- 5) Champs à modalités ----
  is_coded <- md$field_type_redcap %in% c("radio", "dropdown", "yesno", "truefalse")
  field_type_r[is_coded] <- "factor"

  # ---- 6) Checkbox ----
  is_cb <- md$field_type_redcap %in% "checkbox"
  field_type_r[is_cb] <- "checkbox"

  # ---- 7) Notes/Textarea ----
  is_notes <- md$field_type_redcap %in% c("notes", "textarea")
  md$field_role[is_notes] <- "free_text"

  # ---- 8) Descriptive ----
  is_desc <- md$field_type_redcap %in% "descriptive"
  field_type_r[is_desc] <- "descriptive"

  # ---- 9) File ----
  is_file <- md$field_type_redcap %in% "file"
  field_type_r[is_file] <- "file"

  md$field_type_r <- field_type_r

  # choices_map
  choices_map <- .build_choices_map(md)
  attr(md, "choices_map") <- choices_map

  type_counts <- table(md$field_type_r)
  .rc_debug(
    "Types inférés: %s",
    paste(sprintf("%s=%d", names(type_counts), as.integer(type_counts)), collapse = ", ")
  )

  # Avertir sur dates sans validation (typiquement CALCTEXT)
  idx_calcd_dates <- which(looks_like_calctext_date)
  if (length(idx_calcd_dates) > 0) {
    .rc_debug(
      "Dates inférées via CALCTEXT/nommage: %s",
      paste(utils::head(md$field_name[idx_calcd_dates], 15), collapse = ", ")
    )
  }

  .rc_info("Inférence terminée")
  md
}

# ---- Expansion des checkboxes ----

#' Générer une metadata "dépliée" pour les colonnes checkbox var___code
#'
#' REDCap exporte les checkboxes en colonnes séparées (var___1, var___2, etc.).
#' Cette fonction crée une ligne de metadata pour chaque colonne checkbox.
#'
#' @param metadata_typed Output de infer_types_from_metadata()
#' @param records data.frame des records (pour savoir quelles colonnes existent)
#' @return metadata expanded (incluant var___code)
#' @export
expand_checkbox_metadata <- function(metadata_typed, records) {
  if (!is.data.frame(metadata_typed)) {
    .rc_abort("metadata_typed doit être un data.frame.")
  }
  if (!is.data.frame(records)) {
    .rc_abort("records doit être un data.frame.")
  }

  md <- .rc_as_df(metadata_typed)
  choices_map <- attr(metadata_typed, "choices_map")

  # Reconstruire si perdu
  if (is.null(choices_map)) {
    .rc_debug("Reconstruction du choices_map...")
    choices_map <- .build_choices_map(md)
  }

  # Assurer colonnes communes
  if (!"choice_label" %in% names(md)) {
    md$choice_label <- NA_character_
  }
  if (!"choice_code" %in% names(md)) {
    md$choice_code <- NA_character_
  }

  # Identifier les checkboxes
  cb_idx <- which(md$field_type_redcap %in% "checkbox")

  if (length(cb_idx) == 0) {
    .rc_debug("Aucun checkbox à expandre")
    attr(md, "choices_map") <- choices_map
    return(md)
  }

  .rc_debug("Expansion de %d champs checkbox...", length(cb_idx))

  extra_rows <- list()

  for (i in cb_idx) {
    base_name <- md$field_name[i]
    cm <- choices_map[[base_name]]

    if (is.null(cm) || nrow(cm) == 0) {
      .rc_warn("Checkbox '%s' sans choices définis", base_name)
      next
    }

    for (j in seq_len(nrow(cm))) {
      code <- cm$code[j]
      expanded_name <- paste0(base_name, "___", code)

      # Vérifier que la colonne existe dans les records
      if (!expanded_name %in% names(records)) {
        .rc_debug("Colonne checkbox absente: %s", expanded_name)
        next
      }

      # Copier la ligne de base et modifier
      row <- md[i, , drop = FALSE]
      row$field_name <- expanded_name
      row$field_type_r <- "logical"
      row$field_role <- "coded"
      row$choice_code <- code
      row$choice_label <- cm$label[j]

      extra_rows[[length(extra_rows) + 1L]] <- row
    }
  }

  # Retirer les lignes checkbox de base (elles n'existent pas en "flat")
  md_base <- md[!(md$field_type_redcap %in% "checkbox"), , drop = FALSE]

  if (length(extra_rows) == 0) {
    .rc_debug("Aucune colonne checkbox trouvée dans les records")
    attr(md_base, "choices_map") <- choices_map
    return(md_base)
  }

  md_extra <- do.call(rbind, extra_rows)

  # Sécuriser l'ordre des colonnes
  md_extra <- md_extra[, names(md_base), drop = FALSE]

  md2 <- rbind(md_base, md_extra)
  rownames(md2) <- NULL

  attr(md2, "choices_map") <- choices_map

  .rc_info("Metadata expandue: %d -> %d lignes (%d colonnes checkbox)",
           nrow(md), nrow(md2), length(extra_rows))

  md2
}

# ---- Coercions internes ----------------------------------------------------

#' Convertir en `integer` en validant strictement le format
#'
#' Variante stricte de `as.integer()` :
#'   - rejette tout ce qui n'est pas `^[-+]?[0-9]+$` (ex. "1.0", "abc"),
#'   - traite `""`, `"NA"`, `"NaN"`, `"NULL"` comme `NA`,
#'   - préserve l'attribut `label` (utile pour les variables REDCap labellisées).
#'
#' Lève une erreur explicite si la coercion silencieuse aurait perdu de
#' l'information. À utiliser quand on tient à garantir l'intégrité du typage.
#'
#' @param x Vecteur à convertir.
#' @return Un `integer`, label REDCap conservé.
#' @keywords internal
.conv_int_safe <- function(x) {
  lab <- attr(x, "label", exact = TRUE)

  x_chr <- trimws(as.character(x))
  x_chr[x_chr %in% c("", "NA", "NaN", "NULL")] <- NA_character_

  bad <- !is.na(x_chr) & !grepl("^[-+]?[0-9]+$", x_chr)
  if (any(bad)) {
    stop("Valeurs non convertibles en integer : ",
         paste(unique(x_chr[bad]), collapse = ", "))
  }

  out <- as.integer(x_chr)
  data.table::setattr(out, "label", lab)
  out
}


#' Convertir en logical (0/1, true/false, yes/no, oui/non)
#'
#' @param na_as_false Si TRUE, les valeurs réellement manquantes sont traitées
#'   comme `FALSE`. Utilisé pour les colonnes checkbox REDCap, où une case non
#'   cochée est exportée vide/NA. Les valeurs non reconnues restent `NA`.
#' @keywords internal
.to_logical <- function(x, na_as_false = FALSE) {
  if (is.logical(x)) {
    if (isTRUE(na_as_false)) x[is.na(x)] <- FALSE
    return(x)
  }

  if (is.numeric(x)) {
    out <- x != 0
    if (isTRUE(na_as_false)) out[is.na(out)] <- FALSE
    return(out)
  }

  x_chr <- trimws(tolower(as.character(x)))
  missing_input <- is.na(x) | x_chr %in% c("", "na", "nan", "null")

  true_vals  <- c("1", "true",  "t", "yes", "y", "oui", "o", "checked")
  false_vals <- c("0", "false", "f", "no",  "n", "non", "",  "unchecked")

  result <- rep(NA, length(x_chr))
  result[x_chr %in% true_vals]  <- TRUE
  result[x_chr %in% false_vals] <- FALSE
  if (isTRUE(na_as_false)) result[missing_input] <- FALSE
  result
}


#' Coerce -> Date (API REDCap renvoie toujours en ISO)
#' @keywords internal
.coerce_date <- function(x, validation_type = NULL) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  if (all(is.na(x))) return(as.Date(x))

  result <- suppressWarnings(as.Date(x, format = "%Y-%m-%d"))
  non_na_input  <- sum(!is.na(x))
  non_na_result <- sum(!is.na(result))
  if (non_na_input > 0 && non_na_result / non_na_input >= 0.8) return(result)

  fmts <- c("%Y-%m-%d", "%d-%m-%Y", "%d/%m/%Y", "%Y/%m/%d", "%m-%d-%Y", "%m/%d/%Y")
  parsed <- lapply(fmts, function(f) suppressWarnings(as.Date(x, format = f)))
  nn <- vapply(parsed, function(v) sum(!is.na(v)), integer(1))
  if (max(nn) > 0) return(parsed[[which.max(nn)]])
  as.Date(x)
}


#' Coerce -> POSIXct (API REDCap renvoie toujours en ISO)
#' @keywords internal
.coerce_posix <- function(x, validation_type = NULL) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  if (all(is.na(x))) return(as.POSIXct(x, tz = "UTC"))

  iso_fmts <- c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M")
  for (fmt in iso_fmts) {
    result <- suppressWarnings(as.POSIXct(x, format = fmt, tz = "UTC"))
    non_na_input  <- sum(!is.na(x))
    non_na_result <- sum(!is.na(result))
    if (non_na_input > 0 && non_na_result / non_na_input >= 0.8) return(result)
  }

  fmts <- c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M",
            "%d-%m-%Y %H:%M:%S", "%d-%m-%Y %H:%M",
            "%d/%m/%Y %H:%M:%S", "%d/%m/%Y %H:%M")
  parsed <- lapply(fmts, function(f) suppressWarnings(as.POSIXct(x, format = f, tz = "UTC")))
  nn <- vapply(parsed, function(v) sum(!is.na(v)), integer(1))
  if (max(nn) > 0) return(parsed[[which.max(nn)]])

  as.POSIXct(x, tz = "UTC")
}




# ---- Application des types et labels ----

#' Appliquer types et labels aux records à partir de la metadata typée
#'
#' @param records data.frame des records
#' @param metadata_expanded metadata issue de expand_checkbox_metadata()
#' @param mode Mode de conversion:
#'   - "factor": convertit en factors R (pour analyses)
#'   - "labelled": utilise haven::labelled (pour exports SPSS/Stata)
#'   - "raw": garde les codes bruts
#' @param warn_missing Si TRUE, avertit pour les colonnes non trouvées dans metadata
#' @return data.frame typé
#' @export
apply_types_and_labels <- function(records,
                                   metadata_expanded,
                                   mode = c("factor", "labelled", "raw"),
                                   warn_missing = FALSE) {
  mode <- match.arg(mode)

  if (!is.data.frame(records)) {
    .rc_abort("records doit être un data.frame.")
  }
  if (!is.data.frame(metadata_expanded)) {
    .rc_abort("metadata_expanded doit être un data.frame.")
  }

  df <- .rc_as_df(records)
  md <- .rc_as_df(metadata_expanded)

  # Récupérer choices_map
  choices_map <- attr(metadata_expanded, "choices_map")
  if (is.null(choices_map)) {
    .rc_debug("Reconstruction du choices_map...")
    choices_map <- .build_choices_map(md)
  }

  # Vérifier dépendance haven si mode labelled
  if (identical(mode, "labelled")) {
    .rc_require("haven", "mode='labelled'")
  }

  .rc_info("Application des types (mode=%s)...", mode)

  n_converted <- 0L
  cols_not_in_md <- character(0)

  # Colonnes présentes dans records mais pas dans metadata
  if (warn_missing) {
    cols_not_in_md <- setdiff(names(df), md$field_name)
    if (length(cols_not_in_md) > 0) {
      .rc_debug("Colonnes sans metadata: %s", paste(cols_not_in_md, collapse = ", "))
    }
  }

  # Parcourir metadata
  for (i in seq_len(nrow(md))) {
    nm <- md$field_name[i]
    if (!nm %in% names(df)) next

    t_r <- md$field_type_r[i] %||% "character"
    vtype <- md$validation_type[i] %||% NA_character_
    ft_redcap <- md$field_type_redcap[i] %||% md$field_type[i] %||% ""

    # Skip types spéciaux
    if (t_r %in% c("descriptive", "file")) next

    # Coercions de base
    if (identical(t_r, "integer")) {
      df[[nm]] <- suppressWarnings(as.integer(df[[nm]]))
      n_converted <- n_converted + 1L
      next
    }

    if (identical(t_r, "numeric")) {
      df[[nm]] <- suppressWarnings(as.numeric(df[[nm]]))
      n_converted <- n_converted + 1L
      next
    }

    if (identical(t_r, "Date")) {
      df[[nm]] <- .coerce_date(df[[nm]], vtype)
      n_converted <- n_converted + 1L
      next
    }

    if (identical(t_r, "POSIXct")) {
      df[[nm]] <- .coerce_posix(df[[nm]], vtype)
      n_converted <- n_converted + 1L
      next
    }

    if (identical(t_r, "logical")) {
      # REDCap encode les checkboxes non cochées comme colonnes vides/NA.
      # Pour l'analyse, une option absente signifie donc explicitement FALSE.
      df[[nm]] <- .to_logical(
        df[[nm]],
        na_as_false = identical(ft_redcap, "checkbox")
      )
      n_converted <- n_converted + 1L
      next
    }

    # Champs à modalités
    if (ft_redcap %in% c("radio", "dropdown", "yesno", "truefalse")) {
      x <- trimws(as.character(df[[nm]]))
      x[x == ""] <- NA_character_

      # Récupérer choices
      cm <- choices_map[[nm]]

      # yesno/truefalse sans choices explicites
      if (is.null(cm) && ft_redcap %in% c("yesno", "truefalse")) {
        cm <- data.frame(
          code = c("0", "1"),
          label = c("Non", "Oui"),
          stringsAsFactors = FALSE
        )
      }

      if (identical(mode, "raw") || is.null(cm) || nrow(cm) == 0) {
        df[[nm]] <- x
        next
      }

      if (identical(mode, "factor")) {
        df[[nm]] <- factor(x, levels = cm$code, labels = cm$label)
        n_converted <- n_converted + 1L
        next
      }

      if (identical(mode, "labelled")) {
        labs <- stats::setNames(cm$code, cm$label)
        df[[nm]] <- haven::labelled(x, labels = labs)
        n_converted <- n_converted + 1L
        next
      }
    }
  }

  .rc_info("Types appliqués: %d colonnes converties", n_converted)

  df
}
