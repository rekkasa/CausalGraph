test_that("plotOmopCausalGraph returns a ggplot object", {
  omopCausalGraph <- makeTestOmopCausalGraph()
  p <- plotOmopCausalGraph(omopCausalGraph)
  expect_s3_class(p, "ggplot")
})

test_that("plotOmopCausalGraph does not error with custom nodeColors", {
  omopCausalGraph <- makeTestOmopCausalGraph()
  expect_no_error(plotOmopCausalGraph(omopCausalGraph, nodeColors = c(exposure = "#ff0000")))
})

test_that("plotOmopCausalGraph result supports + extension", {
  omopCausalGraph <- makeTestOmopCausalGraph()
  p   <- plotOmopCausalGraph(omopCausalGraph) + ggplot2::ggtitle("Extended")
  expect_s3_class(p, "ggplot")
})

test_that("plotOmopCausalGraph errors on non-OmopCausalGraph", {
  expect_error(plotOmopCausalGraph(list()), "OmopCausalGraph")
})

test_that("plotOmopCausalGraph large-graph path returns a ggplot object", {
  omopCausalGraph <- makeLargeTestOmopCausalGraph()
  p <- plotOmopCausalGraph(omopCausalGraph)
  expect_s3_class(p, "ggplot")
})

test_that("plotOmopCausalGraph large-graph result supports + extension", {
  omopCausalGraph <- makeLargeTestOmopCausalGraph()
  p <- plotOmopCausalGraph(omopCausalGraph) + ggplot2::ggtitle("Large graph")
  expect_s3_class(p, "ggplot")
})
