testthat::test_that("strategies return separate named results", {
  graph <- makeTestCausalGraph()
  sets <- getAdjustmentSets(causalGraph = graph)
  pair <- sets$Exposure__Outcome
  testthat::expect_identical(
    object = names(x = pair),
    expected = c("optimal", "parents", "backdoor")
  )
  for (strategy in names(x = pair)) {
    testthat::expect_identical(
      object = pair[[strategy]]$nodes,
      expected = "Confounder"
    )
    testthat::expect_null(object = pair[[strategy]]$reason)
  }
  testthat::expect_no_error(object = print(x = sets))
  testthat::expect_identical(
    object = names(x = getAdjustmentSets(
      causalGraph = graph,
      type = "parents"
    )$Exposure__Outcome),
    expected = "parents"
  )
  testthat::expect_error(
    object = getAdjustmentSets(causalGraph = graph, type = "wrong"),
    regexp = "type"
  )
})

testthat::test_that("empty and unavailable strategies remain distinct", {
  graph <- emptyCausalGraph(name = "empty")
  graph <- addNode(causalGraph = graph, name = "X")
  graph <- addNode(causalGraph = graph, name = "Y")
  graph <- addNode(causalGraph = graph, name = "U")
  graph <- setExposure(causalGraph = graph, node = "X")
  graph <- setOutcome(causalGraph = graph, node = "Y")
  result <- getAdjustmentSets(causalGraph = graph)$X__Y
  for (strategy in names(x = result)) {
    testthat::expect_identical(
      object = names(x = result[[strategy]]),
      expected = c("nodes", "reason")
    )
    testthat::expect_identical(
      object = result[[strategy]]$nodes,
      expected = character(0)
    )
    testthat::expect_null(object = result[[strategy]]$reason)
  }
  graph <- addCausal(causalGraph = graph, cause = "U", effect = c("X", "Y"))
  graph <- setUnobserved(causalGraph = graph, node = "U")
  result <- getAdjustmentSets(causalGraph = graph)$X__Y
  for (strategy in names(x = result)) {
    testthat::expect_null(object = result[[strategy]]$nodes)
    testthat::expect_true(
      object = nzchar(x = result[[strategy]]$reason)
    )
  }
  before <- graph$adjustmentSets()
  testthat::expect_error(
    object = setAdjustmentSet(
      causalGraph = graph,
      exposure = "X",
      outcome = "Y",
      type = "backdoor"
    ),
    regexp = "backdoor.*X -> Y"
  )
  testthat::expect_identical(object = graph$adjustmentSets(), expected = before)
})

testthat::test_that("backdoor can use an observed proxy for a latent cause", {
  graph <- emptyCausalGraph(name = "latent")
  for (node_name in c("X", "Y", "U", "A")) {
    graph <- addNode(causalGraph = graph, name = node_name)
  }
  graph <- addCausal(causalGraph = graph, cause = "U", effect = c("X", "A"))
  graph <- addCausal(causalGraph = graph, cause = "A", effect = "Y")
  graph <- addCausal(causalGraph = graph, cause = "X", effect = "Y")
  graph <- setExposure(causalGraph = graph, node = "X")
  graph <- setOutcome(causalGraph = graph, node = "Y")
  graph <- setUnobserved(causalGraph = graph, node = "U")
  result <- getAdjustmentSets(causalGraph = graph)$X__Y
  testthat::expect_null(object = result$parents$nodes)
  testthat::expect_identical(object = result$backdoor$nodes, expected = "A")
})

testthat::test_that("setter validates arguments without mutating", {
  graph <- makeTestCausalGraph()
  for (bad_index in list(-1L, NA_real_, Inf, 0.1, "0", c(0, 0))) {
    testthat::expect_error(
      object = setAdjustmentSet(
        causalGraph = graph,
        exposure = "Exposure",
        outcome = "Outcome",
        index = bad_index
      ),
      regexp = "index"
    )
  }
  testthat::expect_error(
    object = setAdjustmentSet(
      causalGraph = graph,
      exposure = "Exposure",
      outcome = "Outcome"
    ),
    regexp = "exactly one"
  )
  testthat::expect_error(
    object = setAdjustmentSet(
      causalGraph = graph,
      exposure = "Exposure",
      outcome = "Outcome",
      index = 0L,
      type = "backdoor"
    ),
    regexp = "exactly one"
  )
  testthat::expect_length(object = graph$adjustmentSets(), n = 0L)
})

testthat::test_that("strategy choices have fixed indices and are atomic", {
  graph <- makeTestCausalGraph()
  for (strategy in c("optimal", "parents", "backdoor")) {
    graph <- setAdjustmentSet(
      causalGraph = graph,
      exposure = "Exposure",
      outcome = "Outcome",
      type = strategy
    )
    expected <- match(
      x = strategy,
      table = c("optimal", "parents", "backdoor")
    )
    testthat::expect_identical(
      object = graph$adjustmentSets()$Exposure__Outcome$index,
      expected = expected
    )
  }
  before <- graph$adjustmentSets()
  testthat::expect_error(
    object = setAdjustmentSet(
      causalGraph = graph,
      exposure = "Exposure",
      outcome = "Outcome",
      index = 1L
    ),
    regexp = "type"
  )
  testthat::expect_identical(object = graph$adjustmentSets(), expected = before)
  graph <- setAdjustmentSet(
    causalGraph = graph,
    exposure = "Exposure",
    outcome = "Outcome",
    index = 0L
  )
  testthat::expect_identical(
    object = graph$adjustmentSets()$Exposure__Outcome$nodes,
    expected = character(0)
  )
})
