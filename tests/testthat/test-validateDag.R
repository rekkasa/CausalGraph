test_that("validateCausalGraph passes for complete fixture with bindings and adjustment set", {
  causalGraph <- makeTestCausalGraph()
  json <- '{"ConceptSets":[]}'
  causalGraph <- bindPhenotype(causalGraph, "Exposure",   type = "atlasJson", definition = json)
  causalGraph <- bindPhenotype(causalGraph, "Outcome",    type = "atlasJson", definition = json)
  causalGraph <- bindPhenotype(causalGraph, "Confounder", type = "atlasJson", definition = json)
  causalGraph <- setAdjustmentSet(causalGraph, "Exposure", "Outcome", type = "optimal")
  result <- validateCausalGraph(causalGraph)
  expect_true(result$checks$has_exposure$pass)
  expect_true(result$checks$has_outcome$pass)
})

test_that("validateDag fails when no exposure", {
  causalGraph <- emptyCausalGraph("Test")
  causalGraph <- addNode(causalGraph, "Outcome", 1L)
  causalGraph <- setOutcome(causalGraph, "Outcome")
  result <- validateCausalGraph(causalGraph)
  expect_false(result$checks$has_exposure$pass)
  expect_false(result$overall)
})

test_that("validateCausalGraph fails when no outcome", {
  causalGraph <- emptyCausalGraph("Test")
  causalGraph <- addNode(causalGraph, "Exposure", 1L)
  causalGraph <- setExposure(causalGraph, "Exposure")
  result <- validateCausalGraph(causalGraph)
  expect_false(result$checks$has_outcome$pass)
  expect_false(result$overall)
})

test_that("validateCausalGraph fails when adjustment set not recorded", {
  causalGraph <- makeTestCausalGraph()
  result <- validateCausalGraph(causalGraph)
  expect_false(result$checks$adjustment_sets_recorded$pass)
})

test_that("validateCausalGraph flags an adjusted collider", {
  causalGraph <- emptyCausalGraph("ColliderTest")
  causalGraph <- addNode(causalGraph, "Exposure", 1L)
  causalGraph <- addNode(causalGraph, "Outcome",  2L)
  causalGraph <- addNode(causalGraph, "Collider", 3L)
  causalGraph <- addCausal(causalGraph, "Exposure", "Collider")
  causalGraph <- addCausal(causalGraph, "Outcome",  "Collider")
  causalGraph <- setExposure(causalGraph, "Exposure")
  causalGraph <- setOutcome(causalGraph,  "Outcome")
  causalGraph <- setAdjusted(causalGraph, "Collider")

  result <- validateCausalGraph(causalGraph)
  expect_false(result$checks$no_adjusted_collider$pass)
  expect_match(result$checks$no_adjusted_collider$message, "Collider")
})
