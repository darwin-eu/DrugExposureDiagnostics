test_that("provider check counts matched, missing and unmatched providers", {
  records <- tibble::tibble(
    drug_concept_id = c(10L, 10L, 20L, 20L, 20L),
    drug = c("a", "a", "b", "b", "b"),
    ingredient_concept_id = 1L, ingredient = "ingredient",
    person_id = c(1L, 2L, 3L, 4L, 5L),
    provider_id = c(1L, 1L, 2L, 99L, NA_integer_)
  )
  provider <- data.frame(provider_id = c(1L, 2L), provider_name = c("First", "Second"),
                         specialty_concept_id = c(1125315L, 999999L))
  cdm <- mockDrugExposure(ingredient_drug_records = records, provider = provider)
  con <- attr(cdm, "dbcon")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))

  overall <- getDrugProviders(cdm, byConcept = FALSE, sampleSize = 5) %>%
    dplyr::collect() %>% dplyr::arrange(.data$provider_id)
  expect_equal(overall$provider_id, c(1L, 2L, 99L, NA_integer_))
  expect_equal(overall$provider_name, c("First", "Second", NA, NA))
  expect_equal(overall$specialty_concept_id, c(1125315L, 999999L, NA_integer_, NA_integer_))
  expect_equal(overall$specialty_concept_name, c("acetaminophen", NA, NA, NA))
  expect_equal(overall$n_records, c(2L, 1L, 1L, 1L))
  expect_equal(overall$proportion_records, c(0.4, 0.2, 0.2, 0.2))
  byConcept <- getDrugProviders(cdm, byConcept = TRUE, sampleSize = 5) %>% dplyr::collect()
  expect_equal(sum(byConcept$n_records), 5L)
  expect_true(all(c("drug_concept_id", "provider_id", "provider_name", "specialty_concept_id",
                    "specialty_concept_name") %in% names(byConcept)))
  expect_equal(byConcept$specialty_concept_name[byConcept$provider_id == 1L & !is.na(byConcept$provider_id)], "acetaminophen")
  obscured <- obscureCounts(overall, "drugProvidersOverall", minCellCount = 2)
  expect_false(obscured$result_obscured[1])
  expect_true(all(obscured$result_obscured[-1]))
  expect_true(all(is.na(obscured$proportion_records[-1])))
})

test_that("provider check is available through executeChecks", {
  cdm <- mockDrugExposure(provider = data.frame(provider_id = 7L, provider_name = "Provider",
                                                 specialty_concept_id = 1125315L))
  con <- attr(cdm, "dbcon")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  result <- executeChecks(cdm, checks = "provider", minCellCount = 0, sample = NULL)
  expect_true(all(c("drugProvidersOverall", "drugProvidersByConcept") %in% names(result)))
  expect_true("Provider" %in% result$drugProvidersOverall$provider_name)
  expect_true("acetaminophen" %in% result$drugProvidersOverall$specialty_concept_name)
  expect_equal(sum(result$drugProvidersOverall$proportion_records), 1)
})

test_that("default mock data produces provider specialty results", {
  cdm <- mockDrugExposure()
  on.exit(DBI::dbDisconnect(attr(cdm, "dbcon"), shutdown = TRUE))
  result <- executeChecks(cdm, checks = "provider", minCellCount = 0, sample = NULL)
  expect_true(all(c("Example general practice", "Example cardiology") %in%
                    result$drugProvidersOverall$specialty_concept_name))
})

test_that("provider proportions use a non-integer SQL denominator", {
  records <- tibble::tibble(
    drug_concept_id = 10L, drug = "a",
    ingredient_concept_id = 1L, ingredient = "ingredient",
    person_id = 1:5, provider_id = c(1L, 1L, 2L, 2L, 2L)
  )
  cdm <- mockDrugExposure(ingredient_drug_records = records)
  on.exit(DBI::dbDisconnect(attr(cdm, "dbcon"), shutdown = TRUE))

  original_pull <- dplyr::pull
  local_mocked_bindings(
    pull = function(...) as.integer(original_pull(...)),
    .package = "dplyr"
  )
  query <- getDrugProviders(cdm, byConcept = FALSE, sampleSize = 5)
  sql <- paste(capture.output(dplyr::show_query(query)), collapse = " ")
  expect_match(sql, "/ 5\\.0")
  result <- dplyr::collect(query) %>% dplyr::arrange(.data$provider_id)
  expect_equal(result$proportion_records, c(0.4, 0.6))
})
