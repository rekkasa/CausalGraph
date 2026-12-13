skip_if_not_installed("Eunomia")
skip_if_not_installed("CohortGenerator")
skip_if_not_installed("DatabaseConnector")
skip_on_cran()

test_that("executeCausalGraphPhenotypes returns summary with row counts", {
  cd <- Eunomia::getEunomiaConnectionDetails()

  # Celecoxib (1118084) -> GI bleed (192671) with age confounder
  celecoxib_json <- '{
    "ConceptSets": [{"id": 0, "name": "Celecoxib",
      "expression": {"items": [{"concept": {"CONCEPT_ID": 1118084}}]}}],
    "PrimaryCriteria": {"CriteriaList": [{"DrugExposure": {"CodesetId": 0}}],
      "ObservationWindow": {"PriorDays": 0, "PostDays": 0}},
    "QualifiedLimit": {"Type": "First"},
    "ExpressionLimit": {"Type": "First"},
    "InclusionRules": [], "EndStrategy": null,
    "CensoringCriteria": [], "CollapseSettings": {"CollapseType": "ERA", "EraPad": 0},
    "CensorWindow": {}, "cdmVersionRange": ">=5.0.0"
  }'

  gi_bleed_json <- '{
    "ConceptSets": [{"id": 0, "name": "GI bleed",
      "expression": {"items": [{"concept": {"CONCEPT_ID": 192671}}]}}],
    "PrimaryCriteria": {"CriteriaList": [{"ConditionOccurrence": {"CodesetId": 0}}],
      "ObservationWindow": {"PriorDays": 0, "PostDays": 0}},
    "QualifiedLimit": {"Type": "First"},
    "ExpressionLimit": {"Type": "First"},
    "InclusionRules": [], "EndStrategy": null,
    "CensoringCriteria": [], "CollapseSettings": {"CollapseType": "ERA", "EraPad": 0},
    "CensorWindow": {}, "cdmVersionRange": ">=5.0.0"
  }'

  diclofenac_json <- '{
    "ConceptSets": [{"id": 0, "name": "Diclofenac",
      "expression": {"items": [{"concept": {"CONCEPT_ID": 1124300}}]}}],
    "PrimaryCriteria": {"CriteriaList": [{"DrugExposure": {"CodesetId": 0}}],
      "ObservationWindow": {"PriorDays": 0, "PostDays": 0}},
    "QualifiedLimit": {"Type": "First"},
    "ExpressionLimit": {"Type": "First"},
    "InclusionRules": [], "EndStrategy": null,
    "CensoringCriteria": [], "CollapseSettings": {"CollapseType": "ERA", "EraPad": 0},
    "CensorWindow": {}, "cdmVersionRange": ">=5.0.0"
  }'

  causalGraph <- emptyCausalGraph("EunomiaTest")
  causalGraph <- addNode(causalGraph, "Confounder", 4216316L, "Condition")
  causalGraph <- addNode(causalGraph, "Exposure",   1118084L,  "Drug")
  causalGraph <- addNode(causalGraph, "Outcome",    192671L,   "Condition")
  causalGraph <- addCausal(causalGraph, "Confounder", c("Exposure", "Outcome"))
  causalGraph <- addCausal(causalGraph, "Exposure",  "Outcome")
  causalGraph <- setExposure(causalGraph, "Exposure")
  causalGraph <- setOutcome(causalGraph,  "Outcome")
  causalGraph <- bindPhenotype(causalGraph, "Exposure",   type = "atlasJson", definition = celecoxib_json)
  causalGraph <- bindPhenotype(causalGraph, "Outcome",    type = "atlasJson", definition = gi_bleed_json)
  causalGraph <- bindPhenotype(causalGraph, "Confounder", type = "atlasJson", definition = diclofenac_json)
  causalGraph <- setAdjustmentSet(causalGraph, "Exposure", "Outcome", index = 1L)

  result <- executeCausalGraphPhenotypes(
    causalGraph,
    connectionDetails = cd,
    cdmSchema         = "main",
    resultsSchema     = "main",
    cohortTable       = "cohort"
  )

  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 3L)
  expect_true(all(c("node", "cohortId", "binding_type", "row_count") %in% names(result)))
  expect_true(all(!is.na(result$row_count)))
})

test_that("executeCausalGraphPhenotypes hard-errors on unresolved PhenotypeLibrary binding", {
  causalGraph <- makeTestCausalGraph()
  causalGraph <- bindPhenotype(causalGraph, "Exposure", type = "PhenotypeLibrary",
                        definition = list(phenotypeId = 1L,
                                         commitHash = paste(rep("a", 40), collapse = "")))
  causalGraph <- bindPhenotype(causalGraph, "Outcome",    type = "atlasJson", definition = '{"x":1}')
  causalGraph <- bindPhenotype(causalGraph, "Confounder", type = "atlasJson", definition = '{"x":1}')
  causalGraph <- setAdjustmentSet(causalGraph, "Exposure", "Outcome", index = 1L)

  cd <- Eunomia::getEunomiaConnectionDetails()
  expect_error(
    executeCausalGraphPhenotypes(causalGraph, cd, "main", "main", "cohort"),
    "Unresolved bindings"
  )
})

test_that("executeCausalGraphPhenotypes hard-errors on unidentifiable DAG", {
  cd  <- Eunomia::getEunomiaConnectionDetails()
  causalGraph <- emptyCausalGraph("UnidentTest")
  causalGraph <- addNode(causalGraph, "U", 99L)
  causalGraph <- addNode(causalGraph, "Exposure", 1L, "Drug")
  causalGraph <- addNode(causalGraph, "Outcome",  2L, "Condition")
  causalGraph <- addCausal(causalGraph, "U", "Exposure")
  causalGraph <- addCausal(causalGraph, "U", "Outcome")
  causalGraph <- addCausal(causalGraph, "Exposure", "Outcome")
  causalGraph <- setExposure(causalGraph,   "Exposure")
  causalGraph <- setOutcome(causalGraph,    "Outcome")
  causalGraph <- setUnobserved(causalGraph, "U")
  causalGraph <- bindPhenotype(causalGraph, "Exposure", type = "atlasJson", definition = '{"x":1}')
  causalGraph <- bindPhenotype(causalGraph, "Outcome",  type = "atlasJson", definition = '{"x":1}')
  causalGraph <- setAdjustmentSet(causalGraph, "Exposure", "Outcome", index = 0L)

  expect_error(
    executeCausalGraphPhenotypes(causalGraph, cd, "main", "main", "cohort"),
    "unidentifiable|adjustment set"
  )

  expect_warning(
    executeCausalGraphPhenotypes(causalGraph, cd, "main", "main", "cohort", allowIncomplete = TRUE),
    "unidentifiable|bias"
  )
})
