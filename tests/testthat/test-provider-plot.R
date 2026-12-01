test_that("provider plots can group counts by specialty", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("ggplot2")
  data <- data.frame(
    database_id = "db", ingredient_concept_id = 1L, ingredient = "drug",
    provider_id = 1:4, provider_name = c("A", "B", "C", "D"),
    specialty_concept_name = c("General", "General", "Cardiology", NA),
    n_records = c(2L, 3L, NA_integer_, 4L)
  )
  panel <- dataPlotPanel$new(data = data, id = "drugProviders", title = "Providers",
                             description = "Providers", plotPercentage = FALSE,
                             byConcept = FALSE, downloadFilename = "providers.csv")
  create_chart <- panel$.__enclos_env__$private$createChart
  provider <- create_chart(panel$.__enclos_env__$private$.data, "provider", 20)
  expect_true("A (1)" %in% as.character(provider$data$variable))
  specialty <- create_chart(panel$.__enclos_env__$private$.data, "specialty", 20)
  expect_equal(specialty$data$count[as.character(specialty$data$variable) == "General"], 5L)
  expect_equal(specialty$data$count[as.character(specialty$data$variable) == "Unknown"], 4L)
  expect_false("Cardiology" %in% as.character(specialty$data$variable))
  expect_match(as.character(panel$uiBody()), "providerPlotPickerUI")
})
