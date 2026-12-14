testthat::test_that("native graph preserves labels and builds fresh objects", {
  graph <- emptyCausalGraph(name = "native")
  graph <- addNode(causalGraph = graph, name = "A/B")
  graph <- addNode(causalGraph = graph, name = "A-B")
  graph <- addNode(causalGraph = graph, name = "isolated")
  graph <- addCausal(causalGraph = graph, cause = "A/B", effect = "A-B")

  native <- graph$caugiGraph()
  testthat::expect_identical(
    object = caugi::nodes(cg = native)$name,
    expected = c("A/B", "A-B", "isolated")
  )
  copied <- fromCaugi(caugiGraph = native, name = "copied")
  testthat::expect_identical(
    object = copied$edges()$cause,
    expected = "A/B"
  )
  testthat::expect_identical(
    object = copied$edges()$effect,
    expected = "A-B"
  )
  copied <- addNode(causalGraph = copied, name = "new")
  testthat::expect_equal(object = nrow(x = graph$constructs()), expected = 3L)
  testthat::expect_equal(
    object = nrow(x = caugi::nodes(cg = native)),
    expected = 3L
  )
})

testthat::test_that("native adapter validates stored state", {
  graph <- emptyCausalGraph(name = "invalid")
  graph$addNodeImpl(name = "X", conceptId = NA_integer_, domain = NA_character_)
  graph$addEdgeImpl(cause = "X", effect = "missing", evidence = NA_character_)
  testthat::expect_error(
    object = graph$caugiGraph(),
    regexp = "existing nodes"
  )
})

testthat::test_that("native import rejects non-directed graphs", {
  native <- caugi::caugi(
    from = "X",
    edge = "---",
    to = "Y",
    class = "UG"
  )
  testthat::expect_error(
    object = fromCaugi(caugiGraph = native, name = "invalid"),
    regexp = "DAG"
  )
})

testthat::test_that("native import rejects cycles regardless of graph class", {
  native <- caugi::caugi(
    from = c("X", "Y"),
    edge = c("-->", "-->"),
    to = c("Y", "X"),
    class = "UNKNOWN",
    simple = FALSE
  )
  testthat::expect_error(
    object = fromCaugi(caugiGraph = native, name = "cycle"),
    regexp = "DAG"
  )
})

testthat::test_that("native accessor detects duplicated and cyclic edges", {
  graph <- emptyCausalGraph(name = "invalid")
  graph <- addNode(causalGraph = graph, name = "X")
  graph <- addNode(causalGraph = graph, name = "Y")
  graph$addEdgeImpl(cause = "X", effect = "Y", evidence = NA_character_)
  graph$addEdgeImpl(cause = "X", effect = "Y", evidence = NA_character_)
  testthat::expect_error(
    object = graph$caugiGraph(),
    regexp = "unique"
  )
  cyclic <- emptyCausalGraph(name = "cycle")
  cyclic <- addNode(causalGraph = cyclic, name = "X")
  cyclic <- addNode(causalGraph = cyclic, name = "Y")
  cyclic$addEdgeImpl(cause = "X", effect = "Y", evidence = NA_character_)
  cyclic$addEdgeImpl(cause = "Y", effect = "X", evidence = NA_character_)
  testthat::expect_error(object = cyclic$caugiGraph())
})
