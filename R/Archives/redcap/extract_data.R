extract_data <- function(
    x,
    export_path = "data/export",
    zip_name = "export_redcap",
    data_name = "export_data",
    dictionary_name = "export_dictionary",
    values_name = "export_values",
    overwrite = TRUE,
    date_prefix = TRUE,
    keep_xlsx = FALSE
) {
  if (!requireNamespace("data.table", quietly = TRUE)) {
    stop("Le package 'data.table' est requis.")
  }

  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    stop("Le package 'openxlsx' est requis.")
  }

  `%||%` <- function(a, b) {
    if (is.null(a)) b else a
  }

  add_date_prefix <- function(name) {
    if (isTRUE(date_prefix)) {
      paste0(format(Sys.Date(), "%Y%m%d"), "_", name)
    } else {
      name
    }
  }

  check_overwrite <- function(file) {
    if (file.exists(file) && !isTRUE(overwrite)) {
      stop("Le fichier existe déjà : ", file)
    }
  }

  clean_sheet_names <- function(nms) {
    nms <- as.character(nms)
    nms[is.na(nms)] <- ""
    nms <- trimws(nms)

    empty <- !nzchar(nms)
    nms[empty] <- paste0("table_", which(empty))

    nms <- gsub("[\\[\\]\\*\\?/\\\\:]", "_", nms)
    nms <- trimws(nms)

    empty <- !nzchar(nms)
    nms[empty] <- paste0("table_", which(empty))

    nms <- substr(nms, 1, 31)

    out <- character(length(nms))

    for (i in seq_along(nms)) {
      base <- nms[i]
      candidate <- base
      k <- 1L

      while (candidate %in% out[seq_len(i - 1L)]) {
        suffix <- paste0("_", k)
        candidate <- paste0(substr(base, 1, 31 - nchar(suffix)), suffix)
        k <- k + 1L
      }

      out[i] <- candidate
    }

    out
  }

  normalise_dt_list <- function(x) {
    if (data.table::is.data.table(x) || is.data.frame(x)) {
      x <- list(dataset = x)
    }

    if (!is.list(x)) {
      stop("'x' doit être une liste de data.table ou de data.frame.")
    }

    nm <- names(x)

    if (is.null(nm)) {
      nm <- rep("", length(x))
    }

    nm <- as.character(nm)
    nm[is.na(nm)] <- ""
    nm <- trimws(nm)

    empty <- !nzchar(nm)
    nm[empty] <- paste0("table_", which(empty))

    nm <- make.unique(nm, sep = "_")

    out <- vector("list", length(x))

    for (i in seq_along(x)) {
      obj <- x[[i]]

      if (is.null(obj)) {
        stop("L'élément '", nm[i], "' est NULL.")
      }

      if (!data.table::is.data.table(obj) && !is.data.frame(obj)) {
        stop(
          "L'élément '", nm[i],
          "' n'est ni un data.table ni un data.frame."
        )
      }

      if (data.table::is.data.table(obj)) {
        out[[i]] <- data.table::copy(obj)
      } else {
        out[[i]] <- data.table::as.data.table(obj)
      }
    }

    names(out) <- nm

    out
  }

  get_variable_label <- function(v) {
    label <- attr(v, "label", exact = TRUE)

    if (is.null(label) || length(label) == 0) {
      NA_character_
    } else {
      as.character(label[[1]])
    }
  }

  get_variable_type <- function(v) {
    if (!is.null(attr(v, "labels", exact = TRUE))) {
      return("labelled")
    }

    if (is.ordered(v)) {
      return("ordered_factor")
    }

    if (is.factor(v)) {
      return("factor")
    }

    if (inherits(v, "Date")) {
      return("date")
    }

    if (inherits(v, "POSIXct") || inherits(v, "POSIXlt")) {
      return("datetime")
    }

    if (is.integer(v)) {
      return("integer")
    }

    if (is.numeric(v)) {
      return("numeric")
    }

    if (is.character(v)) {
      return("character")
    }

    if (is.logical(v)) {
      return("logical")
    }

    paste(class(v), collapse = ", ")
  }

  get_value_labels <- function(v, formulaire, nom) {
    labels <- attr(v, "labels", exact = TRUE)

    if (!is.null(labels) && length(labels) > 0) {
      label_names <- names(labels) %||% rep(NA_character_, length(labels))

      return(data.table::data.table(
        formulaire = formulaire,
        nom = nom,
        valeur = as.character(unname(labels)),
        label_valeur = as.character(label_names),
        source = "labelled"
      ))
    }

    if (is.factor(v)) {
      return(data.table::data.table(
        formulaire = formulaire,
        nom = nom,
        valeur = levels(v),
        label_valeur = levels(v),
        source = if (is.ordered(v)) "ordered_factor" else "factor"
      ))
    }

    data.table::data.table(
      formulaire = character(),
      nom = character(),
      valeur = character(),
      label_valeur = character(),
      source = character()
    )
  }

  write_xlsx_workbook <- function(dt_list, file) {
    check_overwrite(file)

    wb <- openxlsx::createWorkbook()

    sheet_names <- clean_sheet_names(names(dt_list))

    for (i in seq_along(dt_list)) {
      openxlsx::addWorksheet(
        wb = wb,
        sheetName = sheet_names[i]
      )

      openxlsx::writeDataTable(
        wb = wb,
        sheet = sheet_names[i],
        x = dt_list[[i]],
        withFilter = TRUE
      )

      openxlsx::freezePane(
        wb = wb,
        sheet = sheet_names[i],
        firstRow = TRUE
      )
    }

    openxlsx::saveWorkbook(
      wb = wb,
      file = file,
      overwrite = TRUE
    )

    file
  }

  make_zip <- function(files, zip_file) {
    check_overwrite(zip_file)

    old_wd <- getwd()
    staging_dir <- dirname(files[1])

    on.exit(setwd(old_wd), add = TRUE)

    setwd(staging_dir)

    if (file.exists(zip_file)) {
      unlink(zip_file, force = TRUE)
    }

    zip_status <- utils::zip(
      zipfile = zip_file,
      files = basename(files)
    )

    if (!file.exists(zip_file)) {
      stop("La création du fichier ZIP a échoué.")
    }

    invisible(zip_file)
  }

  x <- normalise_dt_list(x)

  dir.create(
    export_path,
    recursive = TRUE,
    showWarnings = FALSE
  )

  export_path <- normalizePath(export_path, mustWork = TRUE)

  prefix_date <- if (isTRUE(date_prefix)) format(Sys.Date(), "%Y%m%d") else NULL

  staging_dir <- tempfile(pattern = "export_redcap_")
  dir.create(staging_dir, recursive = TRUE, showWarnings = FALSE)

  if (!isTRUE(keep_xlsx)) {
    on.exit(unlink(staging_dir, recursive = TRUE, force = TRUE), add = TRUE)
  }

  dictionary <- data.table::rbindlist(
    lapply(names(x), function(formulaire) {
      dt <- x[[formulaire]]

      data.table::rbindlist(
        lapply(names(dt), function(nom) {
          v <- dt[[nom]]

          data.table::data.table(
            formulaire = formulaire,
            nom = nom,
            label = get_variable_label(v),
            type = get_variable_type(v)
          )
        }),
        fill = TRUE
      )
    }),
    fill = TRUE
  )

  values <- data.table::rbindlist(
    lapply(names(x), function(formulaire) {
      dt <- x[[formulaire]]

      data.table::rbindlist(
        lapply(names(dt), function(nom) {
          get_value_labels(
            v = dt[[nom]],
            formulaire = formulaire,
            nom = nom
          )
        }),
        fill = TRUE
      )
    }),
    fill = TRUE
  )

  data_file <- file.path(
    staging_dir,
    paste0(add_date_prefix(data_name), ".xlsx")
  )

  dictionary_file <- file.path(
    staging_dir,
    paste0(add_date_prefix(dictionary_name), ".xlsx")
  )

  values_file <- file.path(
    staging_dir,
    paste0(add_date_prefix(values_name), ".xlsx")
  )

  zip_file <- file.path(
    export_path,
    paste0(add_date_prefix(zip_name), ".zip")
  )

  write_xlsx_workbook(
    dt_list = x,
    file = data_file
  )

  write_xlsx_workbook(
    dt_list = list(dictionary = dictionary),
    file = dictionary_file
  )

  write_xlsx_workbook(
    dt_list = list(values = values),
    file = values_file
  )

  make_zip(
    files = c(data_file, dictionary_file, values_file),
    zip_file = zip_file
  )

  if (isTRUE(keep_xlsx)) {
    file.copy(
      from = c(data_file, dictionary_file, values_file),
      to = export_path,
      overwrite = overwrite
    )
  }

  invisible(list(
    zip = zip_file,
    files = c(
      data = basename(data_file),
      dictionary = basename(dictionary_file),
      values = basename(values_file)
    ),
    dictionary = dictionary,
    values = values
  ))
}
