#' Exporter un data.table / data.frame en Word, PDF et HTML
#'
#' Fonction utilitaire pour exporter n'importe quel objet tabulaire
#' (data.table, data.frame, tibble) en fichier Word (.docx), PDF et/ou HTML
#' dans un dossier dédié, avec mise en forme automatique.
#'
#' @import data.table
#' @importFrom knitr kable is_latex_output
#' @import kableExtra
#'
#' @param dt Un `data.table`, `data.frame` ou `tibble` à exporter.
#' @param name Nom de base du fichier (sans extension).
#'   Si NULL, généré automatiquement depuis le nom de l'objet + date.
#' @param caption Titre du tableau (affiché dans le document). Défaut : NULL.
#' @param formats Formats d'export : sous-ensemble de `c("docx", "pdf", "html")`.
#'   Par défaut les trois.
#' @param dir Dossier de sortie. Défaut : `"outputs/tables"`.
#'   Créé automatiquement s'il n'existe pas.
#' @param digits Nombre de décimales pour les colonnes numériques (2 par défaut).
#' @param use_labels Utiliser les attributs `label` des colonnes comme noms
#'   d'en-tête (TRUE par défaut). Retombe sur les noms de colonnes si absent.
#' @param font_size Taille de police (9 par défaut).
#' @param font_name Police (défaut : "Calibri").
#' @param orientation Orientation de la page : `"portrait"` ou `"landscape"`.
#'   Défaut : auto (landscape si > 6 colonnes).
#' @param highlight_rules Liste nommée optionnelle de règles de surlignage.
#'   Chaque élément : `list(col = "nom_col", condition = function(x) x > 10,
#'   bg = "#FFCCCC", color = "#CC0000")`.
#' @param stripe Alterner les couleurs de lignes (TRUE par défaut).
#' @param max_rows Nombre max de lignes à exporter. NULL = toutes.
#'   Un warning est émis si le tableau est tronqué.
#' @param notes Texte de note de bas de page (character vector, optionnel).
#' @param verbose Afficher des messages d'étapes (FALSE par défaut).
#' @param open Ouvrir le(s) fichier(s) après export (FALSE par défaut).
#'
#' @return Invisible : vecteur nommé des chemins des fichiers créés.
#'
#' @examples
#' # Export simple
#' export_table(iris, name = "iris_summary")
#'
#' # Word uniquement, avec caption
#' export_table(dt, name = "resultats", formats = "docx",
#'              caption = "Résultats principaux")
#'
#' # Paysage, police plus grande
#' export_table(wide_dt, orientation = "landscape", font_size = 11)
#'
#' @export
output_table <- function(dt,
                         name       = NULL,
                         caption    = NULL,
                         formats    = c("docx", "pdf", "html"),
                         dir        = "outputs/tables",
                         digits     = 2,
                         use_labels = TRUE,
                         font_size  = 9,
                         font_name  = "Calibri",
                         orientation = c("auto", "portrait", "landscape"),
                         highlight_rules = NULL,
                         stripe     = TRUE,
                         max_rows   = NULL,
                         notes      = NULL,
                         verbose    = FALSE,
                         open       = FALSE) {

  # ============================================================================
  # 0. Utilitaires internes
  # ============================================================================

  .inform <- function(...) if (isTRUE(verbose)) message("[export_table] ", ...)

  # ============================================================================
  # 1. Validation
  # ============================================================================

  if (!is.data.frame(dt)) {
    stop("`dt` doit \u00eatre un data.frame, data.table ou tibble.", call. = FALSE)
  }
  if (nrow(dt) == 0) {
    stop("`dt` est vide (0 lignes).", call. = FALSE)
  }
  if (ncol(dt) == 0) {
    stop("`dt` n'a aucune colonne.", call. = FALSE)
  }

  formats <- match.arg(formats,
                       choices = c("docx", "pdf", "html"),
                       several.ok = TRUE)

  orientation <- match.arg(orientation)
  if (orientation == "auto") {
    orientation <- if (ncol(dt) > 6) "landscape" else "portrait"
    .inform(sprintf("Orientation auto : %s (%d colonnes)", orientation, ncol(dt)))
  }

  # ============================================================================
  # 2. Préparer le data.frame pour export
  # ============================================================================

  # Copie pour ne pas modifier l'original
  df <- as.data.frame(dt, stringsAsFactors = FALSE)

  # Troncature si demandé
  if (!is.null(max_rows) && is.numeric(max_rows) && nrow(df) > max_rows) {
    warning(sprintf(
      "Tableau tronqu\u00e9 : %d lignes affich\u00e9es sur %d.",
      max_rows, nrow(df)), call. = FALSE)
    df <- df[seq_len(max_rows), , drop = FALSE]
  }

  # Arrondir les colonnes numériques
  for (j in seq_along(df)) {
    if (is.numeric(df[[j]]) && !is.integer(df[[j]])) {
      df[[j]] <- round(df[[j]], digits)
    }
  }

  # Résoudre les labels de colonnes
  col_labels <- vapply(names(df), function(cn) {
    if (!isTRUE(use_labels)) return(cn)
    lbl <- attr(dt[[cn]], "label", exact = TRUE)
    if (!is.null(lbl) && nzchar(as.character(lbl))) {
      as.character(lbl)
    } else {
      cn
    }
  }, character(1), USE.NAMES = FALSE)

  # Reset row names
  rownames(df) <- NULL

  # Nom de fichier
  if (is.null(name) || !nzchar(name)) {
    obj_name <- deparse(substitute(dt))
    obj_name <- gsub("[^[:alnum:]_]", "_", obj_name)
    obj_name <- gsub("_+", "_", obj_name)
    obj_name <- gsub("^_|_$", "", obj_name)
    if (nchar(obj_name) > 50) obj_name <- substr(obj_name, 1, 50)
    name <- paste0(obj_name, "_", format(Sys.time(), "%Y%m%d"))
  }

  # Créer le dossier
  if (!dir.exists(dir)) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    .inform(sprintf("Dossier cr\u00e9\u00e9 : %s", dir))
  }

  base_path <- file.path(dir, name)
  saved_files <- character(0)

  # ============================================================================
  # 3. Construire le flextable (utilisé pour DOCX, et optionnellement PDF)
  # ============================================================================

  .build_flextable <- function(df, col_labels) {

    if (!requireNamespace("flextable", quietly = TRUE) ||
        !requireNamespace("officer", quietly = TRUE)) {
      return(NULL)
    }

    ft <- flextable::flextable(df)

    # Appliquer les labels comme en-têtes
    header_map <- setNames(as.list(col_labels), names(df))
    ft <- do.call(flextable::set_header_labels, c(list(x = ft), header_map))

    # Style général
    ft <- flextable::set_table_properties(ft, layout = "autofit")
    ft <- flextable::fontsize(ft, size = font_size, part = "all")
    ft <- flextable::font(ft, fontname = font_name, part = "all")

    # En-tête
    ft <- flextable::bold(ft, part = "header")
    ft <- flextable::bg(ft, bg = "#4472C4", part = "header")
    ft <- flextable::color(ft, color = "white", part = "header")
    ft <- flextable::align(ft, align = "center", part = "header")

    # Bordures
    std_border <- officer::fp_border(color = "#D9D9D9", width = 0.5)
    ft <- flextable::border_outer(ft, border = std_border)
    ft <- flextable::border_inner(ft, border = std_border)

    # Zébrure
    if (isTRUE(stripe)) {
      even_rows <- seq(2, nrow(df), by = 2)
      if (length(even_rows) > 0) {
        ft <- flextable::bg(ft, i = even_rows, bg = "#F2F2F2", part = "body")
      }
    }

    # Alignement : numériques à droite, texte à gauche
    for (j in seq_along(df)) {
      cn <- names(df)[j]
      if (is.numeric(df[[j]])) {
        ft <- flextable::align(ft, j = cn, align = "right", part = "body")
      } else {
        ft <- flextable::align(ft, j = cn, align = "left", part = "body")
      }
    }

    # Règles de surlignage
    if (!is.null(highlight_rules) && is.list(highlight_rules)) {
      for (rule in highlight_rules) {
        col_nm <- rule$col
        cond   <- rule$condition
        bg_col <- rule$bg %||% "#FFCCCC"
        fg_col <- rule$color %||% NULL

        if (!is.null(col_nm) && col_nm %in% names(df) && is.function(cond)) {
          rows_match <- which(tryCatch(
            cond(df[[col_nm]]),
            error = function(e) rep(FALSE, nrow(df))
          ))
          if (length(rows_match) > 0) {
            ft <- flextable::bg(ft, i = rows_match, j = col_nm,
                                bg = bg_col, part = "body")
            if (!is.null(fg_col)) {
              ft <- flextable::color(ft, i = rows_match, j = col_nm,
                                     color = fg_col, part = "body")
            }
          }
        }
      }
    }

    # Caption
    if (!is.null(caption) && nzchar(caption)) {
      ft <- flextable::set_caption(ft, caption = caption)
    }

    # Notes de bas de page
    if (!is.null(notes) && length(notes) > 0) {
      notes_clean <- gsub("<[^>]+>", "", notes, perl = TRUE)
      footer_text <- paste0(seq_along(notes_clean), ". ",
                            notes_clean, collapse = "\n")
      ft <- flextable::add_footer_lines(ft, values = footer_text)
      ft <- flextable::fontsize(ft, size = max(font_size - 2, 6), part = "footer")
      ft <- flextable::italic(ft, part = "footer")
    }

    ft
  }

  # ============================================================================
  # 4. Export DOCX
  # ============================================================================

  if ("docx" %in% formats) {
    .inform("Export DOCX\u2026")

    ft <- .build_flextable(df, col_labels)
    if (is.null(ft)) {
      warning(
        "Export DOCX impossible : installer `flextable` et `officer`.\n",
        "  install.packages(c('flextable', 'officer'))",
        call. = FALSE)
    } else {
      tryCatch({
        doc <- officer::read_docx()

        # Orientation paysage si demandé
        if (orientation == "landscape") {
          doc <- officer::body_end_section_landscape(doc)
        }

        # Titre
        if (!is.null(caption) && nzchar(caption)) {
          doc <- officer::body_add_par(doc, caption, style = "heading 2")
        }

        doc <- flextable::body_add_flextable(doc, ft)

        # Métadonnées
        doc <- officer::body_add_par(
          doc,
          sprintf("G\u00e9n\u00e9r\u00e9 le %s par export_table()",
                  format(Sys.time(), "%d/%m/%Y \u00e0 %H:%M")),
          style = "Normal"
        )

        out_docx <- paste0(base_path, ".docx")
        print(doc, target = out_docx)
        saved_files <- c(saved_files, docx = out_docx)
        .inform(sprintf("  \u2714 %s", out_docx))
      }, error = function(e) {
        warning(sprintf("Erreur export DOCX : %s", conditionMessage(e)),
                call. = FALSE)
      })
    }
  }

  # ============================================================================
  # 5. Export PDF
  # ============================================================================

  if ("pdf" %in% formats) {
    .inform("Export PDF\u2026")
    out_pdf <- paste0(base_path, ".pdf")

    # Stratégie 1 : rmarkdown + kableExtra (meilleure qualité)
    rmd_ok <- requireNamespace("rmarkdown", quietly = TRUE)
    has_latex <- nzchar(Sys.which("xelatex")) ||
      nzchar(Sys.which("pdflatex")) ||
      (requireNamespace("tinytex", quietly = TRUE) && tinytex::is_tinytex())

    if (rmd_ok && has_latex) {
      tryCatch({
        # Construire le kable LaTeX
        df_display <- df
        names(df_display) <- col_labels

        kbl_pdf <- knitr::kable(
          df_display,
          caption  = caption,
          format   = "latex",
          escape   = TRUE,
          booktabs = TRUE,
          digits   = digits
        )

        latex_opts <- c("hold_position", "scale_down")
        if (isTRUE(stripe)) latex_opts <- c("striped", latex_opts)

        kbl_pdf <- kableExtra::kable_styling(
          kbl_pdf,
          latex_options = latex_opts,
          font_size     = font_size
        )

        if (!is.null(notes) && length(notes) > 0) {
          notes_clean <- gsub("<[^>]+>", "", notes, perl = TRUE)
          kbl_pdf <- kableExtra::footnote(
            kbl_pdf,
            general           = paste0(seq_along(notes_clean), ". ",
                                       notes_clean, collapse = " "),
            general_title     = "",
            footnote_as_chunk = TRUE
          )
        }

        # Déterminer l'orientation LaTeX
        geom <- if (orientation == "landscape") {
          "geometry: \"landscape, margin=1.5cm\""
        } else {
          "geometry: margin=1.5cm"
        }

        rmd_content <- paste0(
          "---\n",
          "output:\n",
          "  pdf_document:\n",
          "    latex_engine: xelatex\n",
          "    keep_tex: false\n",
          geom, "\n",
          "header-includes:\n",
          "  - \\usepackage{booktabs}\n",
          "  - \\usepackage{longtable}\n",
          "  - \\usepackage{array}\n",
          "  - \\usepackage{multirow}\n",
          "  - \\usepackage[table]{xcolor}\n",
          "  - \\usepackage{float}\n",
          "---\n\n",
          "```{r echo=FALSE, results='asis'}\n",
          "cat(knitr::knit_print(kbl_pdf))\n",
          "```\n"
        )

        tmp_rmd <- tempfile(fileext = ".Rmd")
        writeLines(rmd_content, tmp_rmd)

        rmarkdown::render(
          input       = tmp_rmd,
          output_file = basename(out_pdf),
          output_dir  = dirname(out_pdf),
          envir       = new.env(parent = environment()),
          quiet       = !verbose
        )

        unlink(tmp_rmd)
        if (file.exists(out_pdf)) {
          saved_files <- c(saved_files, pdf = out_pdf)
          .inform(sprintf("  \u2714 %s", out_pdf))
        }
      }, error = function(e) {
        warning(sprintf("Erreur export PDF (rmarkdown) : %s",
                        conditionMessage(e)), call. = FALSE)
      })

    } else {
      # Stratégie 2 : save_kable (nécessite webshot2/chromote)
      tryCatch({
        df_display <- df
        names(df_display) <- col_labels

        kbl_html <- knitr::kable(df_display, caption = caption,
                                 format = "html", escape = TRUE)
        kbl_html <- kableExtra::kable_styling(
          kbl_html, bootstrap_options = c("striped", "hover", "condensed"))

        kableExtra::save_kable(kbl_html, file = out_pdf)
        if (file.exists(out_pdf)) {
          saved_files <- c(saved_files, pdf = out_pdf)
          .inform(sprintf("  \u2714 %s (via save_kable)", out_pdf))
        }
      }, error = function(e) {
        warning(sprintf(
          "Export PDF impossible : %s\n  Installer rmarkdown + tinytex, ou webshot2.",
          conditionMessage(e)), call. = FALSE)
      })
    }
  }

  # ============================================================================
  # 6. Export HTML
  # ============================================================================

  if ("html" %in% formats) {
    .inform("Export HTML\u2026")
    out_html <- paste0(base_path, ".html")

    tryCatch({
      df_display <- df
      names(df_display) <- col_labels

      kbl_html <- knitr::kable(df_display, caption = caption,
                               format = "html", escape = TRUE, digits = digits)
      kbl_html <- kableExtra::kable_styling(
        kbl_html,
        bootstrap_options = c("striped", "hover", "condensed", "responsive"),
        full_width        = FALSE,
        font_size         = font_size + 2  # HTML affiche un peu plus petit
      )

      # Notes de bas de page
      if (!is.null(notes) && length(notes) > 0) {
        notes_clean <- gsub("<[^>]+>", "", notes, perl = TRUE)
        kbl_html <- kableExtra::footnote(
          kbl_html,
          general           = paste0(seq_along(notes_clean), ". ",
                                     notes_clean, collapse = "\n"),
          general_title     = "",
          footnote_as_chunk = TRUE
        )
      }

      # Envelopper dans un HTML complet avec style
      html_header <- paste0(
        "<!DOCTYPE html>\n",
        "<html lang='fr'>\n<head>\n",
        "<meta charset='utf-8'>\n",
        "<meta name='viewport' content='width=device-width, initial-scale=1'>\n",
        if (!is.null(caption)) paste0("<title>", caption, "</title>\n") else "",
        "<style>\n",
        "  body { font-family: ", font_name, ", sans-serif; ",
        "padding: 20px; max-width: 1200px; margin: auto; }\n",
        "  table { border-collapse: collapse; width: 100%; }\n",
        "  th { background-color: #4472C4; color: white; ",
        "padding: 8px 12px; text-align: center; }\n",
        "  td { padding: 6px 12px; border-bottom: 1px solid #ddd; }\n",
        "  tr:nth-child(even) { background-color: #f9f9f9; }\n",
        "  tr:hover { background-color: #e9ecef; }\n",
        "  caption { font-size: 1.2em; font-weight: bold; ",
        "margin-bottom: 10px; text-align: left; }\n",
        "  .footer { font-size: 0.8em; color: #666; ",
        "margin-top: 10px; font-style: italic; }\n",
        "</style>\n",
        "</head>\n<body>\n"
      )

      html_footer <- paste0(
        "<div class='footer'>",
        sprintf("G\u00e9n\u00e9r\u00e9 le %s par export_table()",
                format(Sys.time(), "%d/%m/%Y \u00e0 %H:%M")),
        "</div>\n",
        "</body>\n</html>\n"
      )

      writeLines(
        paste0(html_header, as.character(kbl_html), "\n", html_footer),
        out_html
      )

      saved_files <- c(saved_files, html = out_html)
      .inform(sprintf("  \u2714 %s", out_html))

    }, error = function(e) {
      warning(sprintf("Erreur export HTML : %s", conditionMessage(e)),
              call. = FALSE)
    })
  }

  # ============================================================================
  # 7. Résumé et ouverture
  # ============================================================================

  if (length(saved_files)) {
    message(sprintf("[export_table] %d fichier(s) sauvegard\u00e9(s) dans '%s/' :",
                    length(saved_files), dir))
    for (f in saved_files) message("  \u2714 ", f)

    if (isTRUE(open)) {
      for (f in saved_files) {
        tryCatch(
          system2("open", shQuote(f), wait = FALSE),
          error = function(e) NULL
        )
      }
    }
  } else {
    warning("Aucun fichier n'a \u00e9t\u00e9 sauvegard\u00e9.", call. = FALSE)
  }

  invisible(saved_files)
}


# ==============================================================================
# Opérateur %||% (si non disponible dans l'environnement)
# ==============================================================================
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(a, b) if (!is.null(a)) a else b
}

#' Sauvegarder un objet `gtsummary` en DOCX / HTML / PDF
#'
#' Convertit l'objet via `gtsummary::as_flex_table()` (DOCX) ou
#' `gtsummary::as_gt()` (HTML/PDF) puis écrit le fichier dans `save_dir`.
#' Crée le dossier si nécessaire. Utile en complément de `tbl_one()` pour
#' les sorties manuscrites/présentations.
#'
#' @param x Un objet de classe `gtsummary`.
#' @param save_dir Dossier de sortie (créé si absent). Défaut : `"outputs/tables"`.
#' @param save_name Nom de base du fichier (sans extension).
#' @param save_formats Sous-ensemble de `c("docx", "pdf", "html")`.
#' @param docx_title Titre affiché en haut du DOCX (défaut : `save_name`).
#' @param verbose Afficher la progression via `message()`.
#' @return (Invisible) vecteur des chemins de fichiers écrits.
#' @export
save_tbl_gtsummary <- function(x,
                               save_dir = "outputs/tables",
                               save_name = "tbl_gtsummary",
                               save_formats = c("docx", "pdf", "html"),
                               docx_title = NULL,
                               verbose = TRUE) {
  if (!inherits(x, "gtsummary")) {
    stop("`x` doit être un objet gtsummary.", call. = FALSE)
  }

  save_formats <- match.arg(save_formats,
                            choices = c("docx", "pdf", "html"),
                            several.ok = TRUE)

  if (!dir.exists(save_dir)) {
    dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)
  }

  # Nettoyage du nom de fichier : alphanum + _ et -, collapse les multi-_
  save_name <- gsub("[^[:alnum:]_\\-]+", "_", save_name)
  save_name <- gsub("_+", "_", save_name)

  saved_files <- character(0)
  .info <- function(...) if (isTRUE(verbose)) message("[save_tbl_gtsummary] ", ...)

  # ---- DOCX (via flextable) ------------------------------------------------
  if ("docx" %in% save_formats) {
    if (!.is_installed("flextable")) {
      warning("Installer `flextable` pour l'export DOCX.", call. = FALSE)
    } else {
      out_docx <- file.path(save_dir, paste0(save_name, ".docx"))
      ft <- gtsummary::as_flex_table(x)

      title <- if (is.null(docx_title) || !nzchar(docx_title)) save_name else docx_title

      flextable::save_as_docx(
        values = stats::setNames(list(ft), title),
        path   = out_docx
      )
      saved_files <- c(saved_files, out_docx)
      .info("DOCX : ", out_docx)
    }
  }

  # ---- HTML / PDF (via gt) -------------------------------------------------
  if (any(c("html", "pdf") %in% save_formats)) {
    if (!.is_installed("gt")) {
      warning("Installer `gt` pour l'export HTML/PDF.", call. = FALSE)
    } else {
      gt_tbl <- gtsummary::as_gt(x)

      if ("html" %in% save_formats) {
        out_html <- file.path(save_dir, paste0(save_name, ".html"))
        gt::gtsave(gt_tbl, filename = out_html)
        saved_files <- c(saved_files, out_html)
        .info("HTML : ", out_html)
      }

      if ("pdf" %in% save_formats) {
        # gt::gtsave() s'appuie sur webshot2 / chromote pour le PDF
        out_pdf <- file.path(save_dir, paste0(save_name, ".pdf"))
        gt::gtsave(gt_tbl, filename = out_pdf)
        saved_files <- c(saved_files, out_pdf)
        .info("PDF : ", out_pdf)
      }
    }
  }

  invisible(saved_files)
}
