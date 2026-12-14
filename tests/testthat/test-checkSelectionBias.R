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

testthat::test_that("path order and limit agree with Dagitty", {
  testthat::skip_if_not_installed(pkg = "dagitty")
  graph <- emptyCausalGraph(name = "paths")
  node_names <- c("X", paste0("N", seq_len(length.out = 8L)), "Y")
  for (node_name in node_names) {
    graph <- addNode(causalGraph = graph, name = node_name)
  }
  for (i in seq_len(length.out = length(x = node_names) - 1L)) {
    for (j in seq.int(from = i + 1L, to = length(x = node_names))) {
      graph <- addCausal(
        causalGraph = graph,
        cause = node_names[i],
        effect = node_names[j]
      )
    }
  }
  expected <- dagitty::paths(
    x = graph$dagittyGraph(),
    from = "X",
    to = "Y",
    limit = 100L
  )$paths
  actual <- CausalGraph:::.selection_paths(
    edges_data = graph$edges(),
    exposure = "X",
    outcome = "Y"
  )
  testthat::expect_length(object = actual, n = 100L)
  testthat::expect_identical(object = actual, expected = expected)
})

testthat::test_that("path formatting quotes non-bare labels", {
  testthat::skip_if_not_installed(pkg = "dagitty")
  graph <- fromDagitty(
    dagittyGraph = 'dag { "with space" -> "test-2"; "test-2" -> Y }',
    name = "labels"
  )
  expected <- dagitty::paths(
    x = graph$dagittyGraph(),
    from = "with space",
    to = "Y"
  )$paths
  actual <- CausalGraph:::.selection_paths(
    edges_data = graph$edges(),
    exposure = "with space",
    outcome = "Y"
  )
  testthat::expect_identical(object = actual, expected = expected)
})

testthat::test_that("Unicode path ordering matches Dagitty's UTF-16 order", {
  testthat::skip_if_not_installed(pkg = "dagitty")
  graph <- emptyCausalGraph(name = "unicode")
  for (node_name in c("X", "Y", "\ue000", "\U00010000")) {
    graph <- addNode(causalGraph = graph, name = node_name)
  }
  for (node_name in c("\ue000", "\U00010000")) {
    graph <- addCausal(causalGraph = graph, cause = "X", effect = node_name)
    graph <- addCausal(causalGraph = graph, cause = node_name, effect = "Y")
  }
  testthat::expect_identical(
    object = CausalGraph:::.selection_paths(
      edges_data = graph$edges(),
      exposure = "X",
      outcome = "Y"
    ),
    expected = dagitty::paths(
      x = graph$dagittyGraph(),
      from = "X",
      to = "Y"
    )$paths
  )
})
