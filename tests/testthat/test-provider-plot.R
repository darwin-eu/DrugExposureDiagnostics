test_that("provider plots can group counts by specialty", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("ggplot2")
  data <- data.frame(
    database_id = "db", ingredient_concept_id = 1L, ingredient = "drug",
    provider_id = 1:4, provider_name = c("A", "B", "C", "D"),
    specialty_concept_name = c("General", "General", "Cardiology", NA),
    n_records = c(2L, 3L, NA_integer_, 4L),
    proportion_records = c(0.2, 0.3, NA, 0.4)
  )
  panel <- dataPlotPanel$new(data = data, id = "drugProviders", title = "Providers",
                             description = "Providers", plotPercentage = TRUE,
                             byConcept = FALSE, downloadFilename = "providers.csv")
  create_chart <- panel$.__enclos_env__$private$createChart
  provider <- create_chart(panel$.__enclos_env__$private$.data, "provider", 20)
  expect_true("A (1)" %in% as.character(provider$data$variable))
  specialty <- create_chart(panel$.__enclos_env__$private$.data, "specialty", 20)
  expect_equal(specialty$data$count[as.character(specialty$data$variable) == "General"], 5L)
  expect_equal(specialty$data$count[as.character(specialty$data$variable) == "Unknown"], 4L)
  expect_false("Cardiology" %in% as.character(specialty$data$variable))
  provider_percentage <- create_chart(panel$.__enclos_env__$private$.data, "provider", 20, TRUE)
  expect_equal(provider_percentage$data$count[as.character(provider_percentage$data$variable) == "A (1)"], 20)
  specialty_percentage <- create_chart(panel$.__enclos_env__$private$.data, "specialty", 20, TRUE)
  expect_equal(specialty_percentage$data$count[as.character(specialty_percentage$data$variable) == "General"], 50)
  expect_equal(specialty_percentage$labels$x, "Percentage")
  expect_match(as.character(panel$uiBody()), "providerPlotPickerUI")
  expect_match(as.character(panel$uiBody()), "Percentage")
})

test_that("provider percentage is selected by default in the app", {
  skip_if_not_installed("shiny")
  providers <- data.frame(
    database_id = "db", ingredient_concept_id = 1L, ingredient = "drug",
    provider_id = 1L, provider_name = "A", n_records = 2L,
    proportion_records = 0.4
  )
  app <- DrugExposureDiagnostics:::ShinyApp$new(list(drugProvidersOverall = providers))
  panel <- app$.__enclos_env__$private$.modules[[1]]
  expect_true("perc_records" %in% panel$.__enclos_env__$private$.selectedColumns)
  expect_equal(panel$.__enclos_env__$private$.data$perc_records, 40)
})
