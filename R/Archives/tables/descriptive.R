# =============================================================================
# R/tables/descriptive.R — Tableau descriptif générique léger
# =============================================================================
# EXPORTE   : descriptive_table
# DÉPEND DE : data.table, base::stats
#
# Une fonction unique qui produit un tableau descriptif (1 ligne par variable)
# avec dispatch automatique selon le type R :
#   - numeric  : moyenne (sd) [min–max], n, missing
#   - logical  : TRUE: n (%)
#   - factor   : niveau1: n (%); niveau2: n (%); …
#   - Date     : min → max
#   - character: traité comme factor
#
# Sans dépendance à gtsummary. Utilisable en console pour audit rapide ou
# comme bloc d'un rapport (kable, flextable). Les labels REDCap (`attr(x,
# "label")`) sont conservés.
# =============================================================================


#' Tableau descriptif générique (1 ligne par variable)
#'
#' Dispatch automatique par type R. Optionnellement stratifié par une variable
#' de groupement (`by`).
#'
#' @param data data.frame ou data.table.
#' @param vars Vecteur de noms de colonnes à décrire. `NULL` = toutes sauf
#'   `id_col` et `by`.
#' @param by Nom d'une colonne de stratification. `NULL` = pas de stratif.
#' @param id_col Identifiant patient à exclure du tableau (défaut : 1ère col).
#' @param digits_num Nombre de décimales pour les statistiques numériques.
#' @param max_levels Nombre maximum de niveaux affichés pour les variables
#'   catégorielles (les plus fréquents). Au-delà : "... N autres niveaux".
#' @return data.table avec colonnes `variable`, `label`, `type`, `n`,
#'   `missing`, `summary` (+ une colonne par niveau de `by` si fourni).
#' @export
descriptive_table <- function(data, vars = NULL, by = NULL,
                              id_col = NULL, digits_num = 2,
                              max_levels = 8L) {

  # Nettoie chaînes pour kable: retire les newlines et les pipes qui cassent
  # la grille Markdown. Vectorisé.
  .clean <- function(x) {
    if (!length(x)) return(x)
    out <- gsub("[\r\n]+", " ", as.character(x))
    out <- gsub("\\|",     "/", out)
    trimws(out)
  }

  if (!is.data.frame(data)) {
    stop("`data` doit être un data.frame.", call. = FALSE)
  }
  dt <- data.table::as.data.table(data)

  if (is.null(id_col)) id_col <- names(dt)[1]
  if (is.null(vars))   vars   <- setdiff(names(dt), c(id_col, by))
  vars <- intersect(vars, names(dt))

  fmt_num <- function(x, n_total) {
    nm <- sum(is.na(x)); x <- x[!is.na(x)]
    if (!length(x)) return(list(n = n_total - nm, missing = nm, summary = "—"))
    list(
      n = length(x), missing = nm,
      summary = sprintf("%.*f (%.*f) [%.*f–%.*f]",
                        digits_num, mean(x),
                        digits_num, stats::sd(x),
                        digits_num, min(x),
                        digits_num, max(x))
    )
  }

  fmt_logical <- function(x, n_total) {
    nm <- sum(is.na(x)); x <- x[!is.na(x)]
    if (!length(x)) return(list(n = n_total - nm, missing = nm, summary = "—"))
    n_t <- sum(x)
    list(
      n = length(x), missing = nm,
      summary = sprintf("TRUE: %d (%.1f%%)", n_t, 100 * n_t / length(x))
    )
  }

  fmt_cat <- function(x, n_total) {
    nm <- sum(is.na(x))
    x  <- droplevels(as.factor(x[!is.na(x)]))
    if (!length(x)) return(list(n = n_total - nm, missing = nm, summary = "—"))
    tab <- sort(table(x), decreasing = TRUE)
    pct <- 100 * prop.table(tab)
    n_lvl <- length(tab)
    keep  <- min(n_lvl, max_levels)
    parts <- sprintf("%s: %d (%.1f%%)",
                     .clean(names(tab))[seq_len(keep)],
                     as.integer(tab)[seq_len(keep)],
                     pct[seq_len(keep)])
    if (n_lvl > max_levels) {
      parts <- c(parts, sprintf("… (+%d autres niveaux)", n_lvl - max_levels))
    }
    list(n = length(x), missing = nm,
         summary = paste(parts, collapse = "; "))
  }

  fmt_date <- function(x, n_total) {
    nm <- sum(is.na(x)); x <- x[!is.na(x)]
    if (!length(x)) return(list(n = n_total - nm, missing = nm, summary = "—"))
    list(
      n = length(x), missing = nm,
      summary = sprintf("%s → %s", min(x), max(x))
    )
  }

  describe_col <- function(x, n_total) {
    if      (is.logical(x))                     c(type = "logical",     fmt_logical(x, n_total))
    else if (inherits(x, c("Date", "POSIXct"))) c(type = "date",        fmt_date(x, n_total))
    else if (is.numeric(x))                     c(type = "numeric",     fmt_num(x, n_total))
    else                                        c(type = "categorical", fmt_cat(x, n_total))
  }

  build_rows <- function(sub_dt) {
    n_total <- nrow(sub_dt)
    data.table::rbindlist(lapply(vars, function(v) {
      x   <- sub_dt[[v]]
      lab <- attr(x, "label", exact = TRUE)
      d   <- describe_col(x, n_total)
      lbl <- if (is.null(lab) || is.na(lab) || !nzchar(lab))
               NA_character_ else .clean(as.character(lab))
      data.table::data.table(
        variable = v,
        label    = lbl,
        type     = d$type,
        n        = d$n,
        missing  = d$missing,
        summary  = .clean(d$summary)
      )
    }))
  }

  if (is.null(by) || !nzchar(by) || !by %in% names(dt)) {
    return(build_rows(dt))
  }

  # ---- Avec stratification ----
  total <- build_rows(dt)
  data.table::setnames(total, "summary", "Total")

  groups   <- as.character(unique(stats::na.omit(dt[[by]])))
  per_grp  <- lapply(groups, function(g) {
    rows <- build_rows(dt[as.character(get(by)) == g])
    rows[, .(variable, summary)]
  })
  names(per_grp) <- groups

  out <- total[, .(variable, label, type, n, missing, Total)]
  for (g in groups) {
    out <- merge(out, per_grp[[g]], by = "variable", all.x = TRUE, sort = FALSE)
    data.table::setnames(out, "summary", g)
  }
  out
}
