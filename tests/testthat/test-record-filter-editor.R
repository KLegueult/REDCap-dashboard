testthat::test_that("les clauses de filtre REDCap sont générées pour les types courants", {
  testthat::expect_equal(
    record_export_filter_clause("date_inclusion", "lt", "2026-01-01"),
    "[date_inclusion] < '2026-01-01'"
  )
  testthat::expect_equal(
    record_export_filter_clause("age", "gte", 18, quote_value = FALSE),
    "[age] >= 18"
  )
  testthat::expect_equal(
    record_export_filter_clause("statut", "eq", "1"),
    "[statut] = '1'"
  )
  testthat::expect_equal(
    record_export_filter_clause("symptomes", "checked", choice_code = "fievre"),
    "[symptomes(fievre)] = '1'"
  )
})

testthat::test_that("les filtres vides et échappés restent sûrs", {
  testthat::expect_equal(record_export_filter_clause("date_inclusion", "blank"), "[date_inclusion] = ''")
  testthat::expect_equal(record_export_filter_clause("date_inclusion", "not_blank"), "[date_inclusion] <> ''")
  testthat::expect_equal(record_export_filter_clause("nom", "eq", "L'hôpital"), "[nom] = 'L\\'hôpital'")
  testthat::expect_equal(record_export_filter_clause("age", "gte", NA, quote_value = FALSE), "")
  testthat::expect_equal(record_export_filter_clause("", "eq", "1"), "")
  testthat::expect_equal(record_export_filter_clause("symptomes", "checked"), "")
})

testthat::test_that("l'editeur construit une logique groupee avec choix multiples", {
  dictionary <- data.table::data.table(
    formulaire = c("statut", "statut", "clinique"),
    variable = c("record_status", "age", "symptomes"),
    label = c("Statut", "Age", "Symptomes"),
    type_analyse = c("factor", "numeric", "logical"),
    type_redcap = c("radio", "text", "checkbox")
  )
  mapping <- data.table::data.table(
    variable = c("record_status", "record_status", "symptomes", "symptomes"),
    code = c("d", "e", "fievre", "douleur"),
    libelle = c("Deleted", "Excluded", "Fievre", "Douleur")
  )
  input <- list(
    record_filter_top_op = "AND",
    record_filter_group_op_1 = "AND",
    record_filter_field_1 = "record_status",
    record_filter_operator_1 = "not_in",
    record_filter_value_1_record_status = c("d", "e"),
    record_filter_field_2 = "age",
    record_filter_operator_2 = "gte",
    record_filter_value_2_age = 18,
    record_filter_group_op_2 = "OR",
    record_filter_field_3 = "symptomes",
    record_filter_operator_3 = "checked_any",
    record_filter_value_3_symptomes = c("fievre", "douleur")
  )
  structure <- list(
    list(gid = 1L, rules = c(1L, 2L)),
    list(gid = 2L, rules = 3L)
  )
  tree <- build_record_filter_tree(structure, input$record_filter_top_op, input, dictionary, mapping)

  testthat::expect_equal(
    RedcapPack::redcap_logic_render_node(tree),
    "((([record_status] <> 'd') and ([record_status] <> 'e')) and ([age] >= 18)) and ((([symptomes(fievre)] = '1') or ([symptomes(douleur)] = '1')))"
  )

  input$record_filter_group_join_2 <- "OR"
  tree <- build_record_filter_tree(structure, input$record_filter_top_op, input, dictionary, mapping)
  testthat::expect_equal(
    RedcapPack::redcap_logic_render_node(tree),
    "((([record_status] <> 'd') and ([record_status] <> 'e')) and ([age] >= 18)) or ((([symptomes(fievre)] = '1') or ([symptomes(douleur)] = '1')))"
  )
})
