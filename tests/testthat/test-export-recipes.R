testthat::test_that("les recettes d'export sauvegardent les paramètres sans données REDCap", {
  conn <- test_conn()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  dossier_id <- create_dossier(conn, "Cohorte export", PROJECT_TYPES[[1]], generate_roadmap = FALSE)
  project_id <- attach_redcap_project(conn, dossier_id, "321", is_inclusion_source = TRUE)

  recipe_id <- upsert_export_recipe(
    conn,
    project_id,
    "Analyse principale",
    arms = c("1", ""),
    dags = "site_a",
    events = "baseline_arm_1",
    forms = "demographics",
    fields = c("record_id", "age"),
    filter_logic = "[age] >= 18"
  )

  recipes <- list_export_recipes(conn, dossier_id = dossier_id)
  testthat::expect_equal(nrow(recipes), 1)
  testthat::expect_equal(recipes$name[[1]], "Analyse principale")
  testthat::expect_equal(recipes$pid[[1]], "321")

  recipe <- get_export_recipe(conn, recipe_id)
  testthat::expect_equal(recipe$arms[[1]], "1")
  testthat::expect_equal(recipe$dags[[1]], "site_a")
  testthat::expect_equal(recipe$events[[1]], "baseline_arm_1")
  testthat::expect_equal(recipe$forms[[1]], "demographics")
  testthat::expect_equal(recipe$fields[[1]], c("record_id", "age"))
  testthat::expect_equal(recipe$filter_logic[[1]], "[age] >= 18")

  same_id <- upsert_export_recipe(
    conn,
    project_id,
    "Analyse principale",
    dags = "site_b",
    forms = "followup",
    fields = "visit_status"
  )
  testthat::expect_equal(same_id, recipe_id)
  updated <- get_export_recipe(conn, recipe_id)
  testthat::expect_equal(updated$dags[[1]], "site_b")
  testthat::expect_equal(updated$forms[[1]], "followup")
  testthat::expect_equal(updated$fields[[1]], "visit_status")

  deleted <- delete_export_recipe(conn, recipe_id)
  testthat::expect_equal(deleted$name[[1]], "Analyse principale")
  testthat::expect_equal(nrow(list_export_recipes(conn, dossier_id = dossier_id)), 0)
  testthat::expect_silent(local_registry_assert_persistence_contract(conn))
})
