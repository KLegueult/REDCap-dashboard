required_packages <- c("DBI", "RSQLite", "data.table", "jsonlite", "testthat")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  stop("Paquets de test manquants: ", paste(missing_packages, collapse = ", "), call. = FALSE)
}

source("R/constants.R")
source("R/utils.R")
source("R/db.R")
source("R/models.R")
source("R/imports.R")
source("R/queries.R")
source("R/secrets.R")
source("R/redcap_client.R")
source("R/redcap_api.R")
source("R/redcap_sync.R")
source("R/demo_data.R")

testthat::test_dir("tests/testthat")
