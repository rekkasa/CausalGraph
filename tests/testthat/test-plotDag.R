test_that("plotCausalGraph returns a ggplot object", {
  causalGraph <- makeTestCausalGraph()
  p <- plotCausalGraph(causalGraph)
  expect_s3_class(p, "ggplot")
})

test_that("plotCausalGraph does not error with custom nodeColors", {
  causalGraph <- makeTestCausalGraph()
  expect_no_error(plotCausalGraph(causalGraph, nodeColors = c(exposure = "#ff0000")))
})

test_that("plotCausalGraph result supports + extension", {
  causalGraph <- makeTestCausalGraph()
  p   <- plotCausalGraph(causalGraph) + ggplot2::ggtitle("Extended")
  expect_s3_class(p, "ggplot")
})

test_that("plotCausalGraph errors on non-CausalGraph", {
  expect_error(plotCausalGraph(list()), "CausalGraph")
})

test_that("plotCausalGraph large-graph path returns a ggplot object", {
  causalGraph <- makeLargeTestCausalGraph()
  p <- plotCausalGraph(causalGraph)
  expect_s3_class(p, "ggplot")
})

test_that("plotCausalGraph large-graph result supports + extension", {
  causalGraph <- makeLargeTestCausalGraph()
  p <- plotCausalGraph(causalGraph) + ggplot2::ggtitle("Large graph")
  expect_s3_class(p, "ggplot")
})
