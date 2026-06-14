# ==============================================================================
# R/47_dm_prepare_dataset.R — Assemblage du dataset d'analyse
# ==============================================================================
#
# Appelée par la cible `dt_analyse` dans _targets.R.
# Fusionne automatiquement tous les formulaires (sortie de
# `import_redcap_project()`) sur `record_id`, puis applique le filtre
# temporel défini dans `CONFIG$analysis$date_range`.
#
# Tout ce qui produit plusieurs lignes par `record_id` est passé en wide.
# Colonnes de variation issues de notre format:
#   - events                (`redcap_event_name`)      → suffixe `_ev_<event>`
#   - formulaires répétés   (`redcap_repeat_instance`) → suffixe `_i<N>`
#   - les deux combinés                                → suffixe `_ev_<event>_i<N>`
#
# Exemples : `poids_ev_baseline`, `poids_i2`, `poids_ev_baseline_i2`.
#
# Les marqueurs `_ev_` et `_i` sont des sentinelles syntaxiques : en aval
# (qmd/descriptif.qmd notamment), on parse les noms de colonnes par regex
# sans avoir besoin de consulter la metadata REDCap. Cela évite les faux
# positifs sur des variables dérivées (`pirads_max`, `taille_max`, etc.).
#
# Les labels REDCap sont conservés et complétés entre parenthèses.
# ==============================================================================

# Schéma de renommage centralisé. Modifier ici pour changer la convention.
.EVENT_SEP    <- "_"      # séparateur dcast (variable ↔ clé)
.EVENT_PREFIX <- "ev_"    # marqueur d'event (placé après le séparateur)
.INSTANCE_SEP <- "_i"     # séparateur event/variable ↔ numéro d'instance


#' Construire la clé de pivot et le label suffixé pour chaque ligne.
#'
#' @return `list(key, label_suffix_fn)` où `key` est un vecteur character
#'   (1 par ligne de `tbl`) et `label_suffix_fn(key)` retourne le suffixe
#'   lisible à ajouter au label REDCap.
#' @keywords internal
.build_pivot_key <- function(tbl, has_ev, has_inst) {
  ev_col   <- "redcap_event_name"
  inst_col <- "redcap_repeat_instance"

  ev   <- if (has_ev)   as.character(tbl[[ev_col]])     else NULL
  inst <- if (has_inst) tbl[[inst_col]]                 else NULL

  # Préfixer les events avec `ev_` pour qu'ils soient repérables par regex
  # dans les noms de colonnes finaux (concaténés `<var>_ev_<event>...`).
  ev_pref <- if (has_ev) paste0(.EVENT_PREFIX, ev) else NULL

  # Clé technique (utilisée dans le nom de colonne via dcast)
  key <- if (has_ev && has_inst) {
    ifelse(is.na(inst),
           ev_pref,
           paste0(ev_pref, .INSTANCE_SEP, inst))
  } else if (has_ev) {
    ev_pref
  } else {
    ifelse(is.na(inst), NA_character_, paste0("i", inst))
  }

  # Suffixe humain (pour le label) — décodé à partir de la même clé
  ev_pat <- paste0("^", .EVENT_PREFIX, "(.*)")  # capture le nom d'event brut
  label_suffix_fn <- function(k) {
    if (has_ev && has_inst) {
      m <- regmatches(k, regexec(
        paste0("^", .EVENT_PREFIX, "(.*)", .INSTANCE_SEP, "(\\d+)$"), k))[[1]]
      if (length(m) == 3L) return(sprintf(" (%s, instance %s)", m[2], m[3]))
      m <- regmatches(k, regexec(ev_pat, k))[[1]]
      if (length(m) == 2L) return(sprintf(" (%s)", m[2]))
      return(sprintf(" (%s)", k))
    }
    if (has_ev) {
      m <- regmatches(k, regexec(ev_pat, k))[[1]]
      if (length(m) == 2L) return(sprintf(" (%s)", m[2]))
      return(sprintf(" (%s)", k))
    }
    m <- regmatches(k, regexec("^i(\\d+)$", k))[[1]]
    if (length(m) == 2L) return(sprintf(" (instance %s)", m[2]))
    ""
  }

  list(key = key, label_suffix_fn = label_suffix_fn)
}


#' Pivoter un formulaire en format wide (1 ligne par `record_id`).
#'
#' Gère events répétés, formulaires répétés, ou la combinaison des deux.
#'
#' @keywords internal
pivot_redcap_wide <- function(tbl) {
  ev_col   <- "redcap_event_name"
  inst_col <- "redcap_repeat_instance"
  has_ev   <- ev_col   %in% names(tbl)
  has_inst <- inst_col %in% names(tbl)

  if (!has_ev && !has_inst) return(tbl)  # rien à pivoter

  # Cas trivial : une seule valeur d'event → pas de variation, retirer la col.
  if (has_ev && !has_inst &&
      data.table::uniqueN(tbl[[ev_col]], na.rm = TRUE) <= 1L) {
    tbl[, (ev_col) := NULL]
    return(tbl)
  }

  # Idem si form_instance est partout NA (form non répété malgré la colonne)
  if (has_inst && !has_ev && all(is.na(tbl[[inst_col]]))) {
    tbl[, (inst_col) := NULL]
    return(tbl)
  }

  # Mémoriser les labels avant reshape (perdus par dcast)
  labels <- lapply(tbl, function(x) attr(x, "label"))

  built <- .build_pivot_key(tbl, has_ev, has_inst)
  tbl[, .__key__ := built$key]

  # Drop les colonnes de contrôle d'origine (remplacées par .__key__)
  ctrl <- intersect(c(ev_col, inst_col), names(tbl))
  if (length(ctrl)) tbl[, (ctrl) := NULL]

  val_cols <- setdiff(names(tbl), c("record_id", ".__key__"))
  if (!length(val_cols)) return(unique(tbl[, .(record_id)]))

  # Lignes sans clé (ex. instance NA dans un form répété) : exclues du wide
  tbl <- tbl[!is.na(.__key__) & nzchar(.__key__)]

  wide <- data.table::dcast(
    tbl,
    record_id ~ .__key__,
    value.var = val_cols,
    sep = .EVENT_SEP
  )

  # Cas particulier : une seule value.var → dcast ne préfixe pas le nom
  if (length(val_cols) == 1L) {
    keys <- setdiff(names(wide), "record_id")
    data.table::setnames(
      wide, keys,
      paste0(val_cols, .EVENT_SEP, keys)
    )
  }

  # Restaurer les labels : itérer sur le produit (val_cols × clés uniques)
  # pour éviter toute ambiguïté de parsing du nom de colonne.
  unique_keys <- unique(tbl$.__key__)
  for (v in val_cols) {
    lbl <- labels[[v]]
    if (is.null(lbl) || is.na(lbl) || !nzchar(lbl)) next
    for (k in unique_keys) {
      nm <- paste0(v, .EVENT_SEP, k)
      if (nm %in% names(wide))
        attr(wide[[nm]], "label") <- paste0(lbl, built$label_suffix_fn(k))
    }
  }

  wide
}


#' Assembler le dataset d'analyse à plat (1 ligne par `record_id`)
#'
#' @param x Soit un `redcap_project`, soit une liste nommée de data.tables
#'   (ex. `project$data`), soit la structure historique
#'   `list(records = ..., metadata = ...)`.
#' @return `data.table` final, filtré par `CONFIG$analysis$date_range` si défini.
#' @export
prepare_analysis_dataset <- function(x) {

  records <- if (inherits(x, "redcap_project"))           x$data
             else if (is.list(x) && !is.null(x$records))  x$records
             else if (is.list(x) && !is.data.frame(x))    x
             else stop("Entrée invalide pour prepare_analysis_dataset()", call. = FALSE)

  dr <- CONFIG$analysis$date_range

  # ---- 1. Merge automatique de tous les formulaires sur record_id -----------
  dt <- NULL

  for (f in names(records)) {
    tbl <- data.table::copy(records[[f]])
    if (!"record_id" %in% names(tbl)) next

    # Tout ce qui varie au sein d'un record_id (event et/ou instance) → wide
    tbl <- pivot_redcap_wide(tbl)

    if (is.null(dt)) {
      dt <- tbl
    } else {
      # N'ajouter que les colonnes nouvelles (évite les doublons)
      new_cols <- setdiff(names(tbl), c("record_id", names(dt)))
      if (length(new_cols) > 0)
        dt <- merge(dt, tbl[, c("record_id", new_cols), with = FALSE],
                    by = "record_id", all.x = TRUE)
    }
  }

  # ---- 2. Logique métier spécifique (à compléter si besoin) ----------------
  # Ex. : recodages, dérivations à partir des colonnes _<event>_iN, etc.

  # ---- 3. Filtre temporel (config/analyses/main.yml → date_range) ----------
  if (!is.null(dr) && !is.null(dr$field) && dr$field %in% names(dt)) {
    fld <- dr$field
    if (!is.null(dr$from)) dt <- dt[get(fld) >= as.Date(dr$from)]
    if (!is.null(dr$to))   dt <- dt[get(fld) <  as.Date(dr$to)]
  }

  dt
}
