required_packages <- c("DBI", "RSQLite", "data.table", "jsonlite", "testthat")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  stop("Paquets de test manquants: ", paste(missing_packages, collapse = ", "), call. = FALSE)
}

source("R/bootstrap.R")
dashboard_source_files(include_app = FALSE)

testthat::test_dir("tests/testthat")
