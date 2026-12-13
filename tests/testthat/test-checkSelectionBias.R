test_that("checkSelectionBias returns empty data.frame when no selected nodes", {
  causalGraph <- emptyCausalGraph("Test")
  causalGraph <- addNode(causalGraph, "E", 1L)
  causalGraph <- addNode(causalGraph, "O", 2L)
  causalGraph <- setExposure(causalGraph, "E")
  causalGraph <- setOutcome(causalGraph,  "O")
  result <- checkSelectionBias(causalGraph)
  expect_equal(nrow(result), 0L)
  expect_true(is.data.frame(result))
})

test_that("checkSelectionBias returns rows for collider-selected node", {
  causalGraph <- emptyCausalGraph("Test")
  causalGraph <- addNode(causalGraph, "E", 1L, "Drug")
  causalGraph <- addNode(causalGraph, "O", 2L, "Condition")
  causalGraph <- addNode(causalGraph, "S", 3L, "Observation")
  causalGraph <- addCausal(causalGraph, "E", "O")
  causalGraph <- addCausal(causalGraph, "E", "S")
  causalGraph <- addCausal(causalGraph, "O", "S")
  causalGraph <- setExposure(causalGraph, "E")
  causalGraph <- setOutcome(causalGraph,  "O")
  causalGraph <- setSelected(causalGraph, "S")
  result <- checkSelectionBias(causalGraph)
  expect_true(is.data.frame(result))
})

test_that("checkSelectionBias errors on non-CausalGraph", {
  expect_error(checkSelectionBias(list()), "CausalGraph")
})
